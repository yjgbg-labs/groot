package groot.webhook

import cats.effect.{IO, Resource}
import cats.effect.std.{Mutex, Supervisor}
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Port}
import framework.model.JsonModel
import groot.core.graaljs.{GraalManager, InvalidGraalTask, JavaScript, TaskError}
import groot.core.kv.KvService
import io.circe.Json
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.UUID
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong, AtomicReference}
import org.graalvm.polyglot.Source
import org.http4s.{HttpApp, Request, Response, Status}
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.ci.CIString
import scala.util.control.NonFatal

final class WebhookService private (
    kv: KvService,
    graaljs: GraalManager,
    config: IO[WebhookConfig],
    mutex: Mutex[IO],
    supervisor: Supervisor[IO],
    listenAddress: Option[String]
):
  private final class WebhookRuntime(
      val stored: StoredWebhook,
      val source: Source,
      val inFlight: AtomicInteger = new AtomicInteger(0),
      val received: AtomicLong = new AtomicLong(0L),
      val succeeded: AtomicLong = new AtomicLong(0L),
      val failed: AtomicLong = new AtomicLong(0L),
      val lastError: AtomicReference[Option[TaskError]] = new AtomicReference(None),
      val lastEventAt: AtomicReference[Option[String]] = new AtomicReference(None)
  ):
    def toSummary: WebhookSummary = WebhookSummary(
      name = stored.name,
      domains = stored.domains,
      path = stored.path,
      methods = stored.methods,
      secretHeader = stored.secretHeader,
      hasSecret = stored.secretValue.exists(_.nonEmpty),
      maxBodyBytes = stored.maxBodyBytes,
      cpu = stored.cpu,
      timeout = stored.timeout,
      resource = stored.resource,
      enabled = stored.enabled,
      description = stored.description,
      listenAddress = listenAddress,
      inFlight = inFlight.get(),
      received = received.get(),
      succeeded = succeeded.get(),
      failed = failed.get(),
      lastError = lastError.get(),
      lastEventAt = lastEventAt.get(),
      createdAt = stored.createdAt,
      updatedAt = stored.updatedAt
    )

    def toInfo: WebhookInfo = WebhookInfo(
      name = stored.name,
      domains = stored.domains,
      path = stored.path,
      methods = stored.methods,
      secretHeader = stored.secretHeader,
      hasSecret = stored.secretValue.exists(_.nonEmpty),
      maxBodyBytes = stored.maxBodyBytes,
      code = stored.code,
      cpu = stored.cpu,
      timeout = stored.timeout,
      resource = stored.resource,
      enabled = stored.enabled,
      description = stored.description,
      listenAddress = listenAddress,
      inFlight = inFlight.get(),
      received = received.get(),
      succeeded = succeeded.get(),
      failed = failed.get(),
      lastError = lastError.get(),
      lastEventAt = lastEventAt.get(),
      createdAt = stored.createdAt,
      updatedAt = stored.updatedAt
    )

  private var webhooks = Map.empty[String, WebhookRuntime]
  @volatile private var webhooksByDomain = Map.empty[String, WebhookRuntime]

  private def serial[A](op: => IO[A]): IO[A] =
    mutex.lock.surround(IO.uncancelable(_ => IO.defer(op)))

  private def rebuildDomainIndex(): Unit =
    webhooksByDomain = webhooks.values.flatMap(rt => rt.stored.domains.map(_ -> rt)).toMap

  private def loadFromKv: IO[Unit] = serial {
    kv.list(WebhookService.kvPrefix).flatMap { rawEntries =>
      val parsed = rawEntries.values.toList.flatMap { raw =>
        parse(raw).flatMap(JsonModel[StoredWebhook].decoder.decodeJson).toOption
      }
      parsed.traverse_ { stored =>
        IO(WebhookService.compileSource(stored.name, stored.code)).map { src =>
          webhooks += stored.name -> new WebhookRuntime(stored, src)
        }
      } *> IO(rebuildDomainIndex())
    }
  }

  def add(
      name: String,
      enabled: Boolean,
      description: Option[String],
      req: WebhookAddRequest
  ): IO[WebhookInfo] =
    for
      cleanName <- IO(WebhookService.validateName(name))
      domains <- IO.fromEither(WebhookService.normalizeDomains(req.domains).left.map(WebhookFailure("invalid_domain", _)))
      cfg <- config
      cleanPath = WebhookService.normalizePath(req.path.getOrElse("/"))
      cleanMethods = req.methods.getOrElse(List("POST")).map(_.trim.toUpperCase(java.util.Locale.ROOT)).filter(_.nonEmpty).distinct
      _ <- IO.raiseWhen(cleanMethods.isEmpty)(WebhookFailure("invalid_webhook", "methods must contain at least one HTTP method"))
      cleanSecretHeader = req.secretHeader.map(_.trim.toLowerCase(java.util.Locale.ROOT)).filter(_.nonEmpty)
      cleanSecretValue = req.secretValue.map(_.trim).filter(_.nonEmpty)
      _ <- IO.raiseWhen(cleanSecretHeader.isDefined != cleanSecretValue.isDefined)(
        WebhookFailure("invalid_webhook", "secretHeader and secretValue must either both be set or both be omitted")
      )
      maxBodyBytes = req.maxBodyBytes.getOrElse(cfg.maxBodyBytes)
      cpu = req.cpu.getOrElse(cfg.defaultCpu)
      timeout = req.timeout.getOrElse(cfg.defaultTimeout)
      resource = req.resource.getOrElse(Map.empty)
      _ <- graaljs.validateResources(resource, Some(s"webhook:$cleanName")).adaptError {
        case e: InvalidGraalTask => WebhookFailure("invalid_webhook", e.getMessage)
      }
      _ <- IO.raiseWhen(req.code.getBytes(UTF_8).length > JavaScript.maxSourceBytes)(
        WebhookFailure("webhook_limit", "Webhook JavaScript source exceeds 1 MiB")
      )
      src <- IO(WebhookService.compileSource(cleanName, req.code))
      info <- serial {
        val conflicting = domains.flatMap { d =>
          webhooksByDomain.get(d).filter(_.stored.name != cleanName).map(rt => s"'$d' (bound to '${rt.stored.name}')")
        }
        if conflicting.nonEmpty then
          IO.raiseError(WebhookFailure("domain_conflict", s"Domain(s) already bound: ${conflicting.mkString(", ")}"))
        else
          val existing = webhooks.get(cleanName)
          for
            now <- IO.realTimeInstant.map(_.toString)
            stored = StoredWebhook(
              name = cleanName,
              domains = domains,
              path = cleanPath,
              methods = cleanMethods,
              secretHeader = cleanSecretHeader,
              secretValue = cleanSecretValue,
              maxBodyBytes = maxBodyBytes,
              code = req.code,
              cpu = cpu,
              timeout = timeout,
              resource = resource,
              enabled = enabled,
              description = description.map(_.trim).filter(_.nonEmpty),
              createdAt = existing.map(_.stored.createdAt).getOrElse(now),
              updatedAt = now
            )
            _ <- kv.putJson(WebhookService.kvKey(cleanName), stored)
            rt = new WebhookRuntime(stored, src)
            _ <- IO {
              webhooks += cleanName -> rt
              rebuildDomainIndex()
            }
          yield rt.toInfo
      }
    yield info

  def list: IO[List[WebhookSummary]] = serial {
    IO(webhooks.values.toList.map(_.toSummary).sortBy(_.name))
  }

  def get(name: String): IO[WebhookInfo] = serial {
    webhooks.get(name.trim) match
      case Some(rt) => IO.pure(rt.toInfo)
      case None     => IO.raiseError(WebhookFailure("webhook_not_found", s"No webhook named '${name.trim}'"))
  }

  def remove(name: String): IO[Unit] = serial {
    val clean = name.trim
    webhooks.get(clean) match
      case None => IO.raiseError(WebhookFailure("webhook_not_found", s"No webhook named '$clean'"))
      case Some(_) =>
        kv.clear(WebhookService.kvKey(clean)).void *> IO {
          webhooks -= clean
          rebuildDomainIndex()
        }
  }

  private[webhook] def httpApp: HttpApp[IO] = HttpApp[IO] { req =>
    val rawHost = req.headers.get(CIString("Host")).map(_.head.value).getOrElse("")
    val domain = rawHost.trim.toLowerCase(java.util.Locale.ROOT).takeWhile(_ != ':').stripSuffix(".")
    webhooksByDomain.get(domain) match
      case None =>
        IO.pure(Response[IO](Status.NotFound).withEntity(s"No webhook bound for host '$domain'"))
      case Some(rt) =>
        handleInbound(req, domain, rt)
  }

  private def handleInbound(req: Request[IO], domain: String, rt: WebhookRuntime): IO[Response[IO]] =
    val wh = rt.stored
    val reqMethod = req.method.name.toUpperCase(java.util.Locale.ROOT)
    val reqPath = req.uri.path.renderString
    if !wh.enabled then
      IO.pure(Response[IO](Status.ServiceUnavailable).withEntity(s"Webhook '${wh.name}' is disabled"))
    else if !wh.methods.contains(reqMethod) then
      IO.pure(Response[IO](Status.MethodNotAllowed).withEntity(s"Method $reqMethod not allowed"))
    else if !WebhookService.pathMatches(wh.path, reqPath) then
      IO.pure(Response[IO](Status.NotFound).withEntity("Path not found"))
    else
      val secretOk = (wh.secretHeader, wh.secretValue) match
        case (Some(hdr), Some(expected)) =>
          val provided = req.headers.get(CIString(hdr)).map(_.head.value).getOrElse("")
          MessageDigest.isEqual(provided.getBytes(UTF_8), expected.getBytes(UTF_8))
        case _ => true
      if !secretOk then
        IO.pure(Response[IO](Status.Forbidden).withEntity("Forbidden"))
      else
        readLimitedBody(req, wh.maxBodyBytes).flatMap {
          case None =>
            IO.pure(Response[IO](Status.PayloadTooLarge).withEntity(s"Request body exceeds ${wh.maxBodyBytes} bytes"))
          case Some(bodyBytes) =>
            for
              now <- IO.realTimeInstant
              eventId = WebhookService.eventId()
              headersMap = req.headers.headers.groupMapReduce(_.name.toString.toLowerCase(java.util.Locale.ROOT))(_.value)((a, b) => s"$a, $b")
              queryMap = req.uri.query.pairs.collect { case (k, v) => k -> v.getOrElse("") }.toMap
              bodyText = new String(bodyBytes, UTF_8)
              parsedJson = if bodyText.trim.nonEmpty then parse(bodyText).toOption else None
              fields = List(
                "id" -> Json.fromString(eventId),
                "webhook" -> Json.fromString(wh.name),
                "ts" -> Json.fromLong(now.toEpochMilli),
                "domain" -> Json.fromString(domain),
                "method" -> Json.fromString(reqMethod),
                "path" -> Json.fromString(reqPath),
                "query" -> Json.obj(queryMap.map { case (k, v) => k -> Json.fromString(v) }.toSeq*),
                "headers" -> Json.obj(headersMap.map { case (k, v) => k -> Json.fromString(v) }.toSeq*),
                "body" -> Json.fromString(bodyText)
              ) ++ parsedJson.map("json" -> _)
              eventJson = Json.obj(fields*)
              _ <- IO {
                rt.inFlight.incrementAndGet()
                rt.received.incrementAndGet()
                rt.lastEventAt.set(Some(now.toString))
              }
              _ <- supervisor.supervise(
                executeHandler(rt, eventId, eventJson)
                  .guarantee(IO(rt.inFlight.decrementAndGet()).void)
              ).onError(_ => IO(rt.inFlight.decrementAndGet()).void)
            yield Response[IO](Status.Ok).withEntity("ok")
        }

  private def executeHandler(rt: WebhookRuntime, eventId: String, eventJson: Json): IO[Unit] =
    val run = for
      task <- graaljs.submit(
        source = rt.source,
        cpu = rt.stored.cpu,
        timeout = rt.stored.timeout,
        resource = rt.stored.resource,
        args = List(eventJson)
      )
      res <- graaljs.result(task.id, wait = true)
      _ <- IO {
        if res.state == "succeeded" then rt.succeeded.incrementAndGet()
        else
          rt.failed.incrementAndGet()
          val err = res.error.getOrElse(TaskError("webhook_error", s"Task ${task.id} ended in state '${res.state}'"))
          rt.lastError.set(Some(err))
          scribe.warn(s"Webhook '${rt.stored.name}' failed for $eventId: ${err.code}: ${err.message}")
      }
    yield ()

    run.handleErrorWith { case NonFatal(err) =>
      IO {
        rt.failed.incrementAndGet()
        val taskErr = TaskError("webhook_error", Option(err.getMessage).getOrElse(err.toString).take(4096))
        rt.lastError.set(Some(taskErr))
        scribe.error(s"Webhook '${rt.stored.name}' crashed for $eventId", err)
      }
    }

  private def readLimitedBody(req: Request[IO], maxBytes: Int): IO[Option[Array[Byte]]] =
    req.body.chunks.compile.fold(Option(new java.io.ByteArrayOutputStream())) {
      case (None, _) => None
      case (Some(acc), chunk) =>
        if acc.size() + chunk.size > maxBytes then None
        else
          acc.write(chunk.toArray)
          Some(acc)
    }.map(_.map(_.toByteArray))

object WebhookService:
  private val kvPrefix = "webhook:def:"
  private val namePattern = "^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$".r
  private val labelPattern = "^[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?$".r

  private def kvKey(name: String): String = s"$kvPrefix$name"
  private def eventId(): String = "whk_" + UUID.randomUUID().toString.replace("-", "")

  def normalizeDomains(domains: List[String]): Either[String, List[String]] =
    if domains.isEmpty then Left("domains must contain at least one domain")
    else
      val normalized = domains.map(_.trim.toLowerCase(java.util.Locale.ROOT).stripSuffix(".")).distinct
      val invalid = normalized.find(d => !isValidHostname(d))
      invalid match
        case Some(bad) => Left(s"Invalid hostname '$bad'")
        case None      => Right(normalized)

  private def isValidHostname(host: String): Boolean =
    host.nonEmpty && host.length <= 253 && host.contains('.') &&
      host.split("\\.", -1).forall(labelPattern.matches)

  private def validateName(raw: String): String =
    val clean = raw.trim
    if !namePattern.matches(clean) then
      throw WebhookFailure("invalid_webhook", s"Invalid webhook name '$raw': must match ${namePattern.regex}")
    clean

  private def normalizePath(raw: String): String =
    val trimmed = raw.trim
    if trimmed.isEmpty || trimmed == "/" then "/"
    else if trimmed.startsWith("/") then trimmed
    else s"/$trimmed"

  private def pathMatches(configured: String, incoming: String): Boolean =
    if configured == "/" then true
    else incoming == configured || incoming.startsWith(configured.stripSuffix("/") + "/")

  private def compileSource(name: String, code: String): Source =
    val digest = MessageDigest.getInstance("SHA-256")
      .digest(code.getBytes(UTF_8))
      .take(8)
      .map("%02x".format(_))
      .mkString
    JavaScript.functionSource(
      text = code,
      params = List("event"),
      name = s"webhook-$name-$digest.graal.js",
      cached = true
    )

  def resource(
      kv: KvService,
      graaljs: GraalManager,
      config: IO[WebhookConfig] = IO.pure(WebhookConfig())
  ): Resource[IO, WebhookService] =
    for
      cfg <- Resource.eval(config)
      mutex <- Resource.eval(Mutex[IO])
      supervisor <- Supervisor[IO](await = true)
      serviceRef <- Resource.eval(IO.ref[Option[WebhookService]](None))
      boundAddr <-
        if !cfg.enabled then Resource.pure[IO, Option[String]](None)
        else
          val host = Host.fromString(cfg.host.trim).getOrElse(
            throw WebhookFailure("invalid_config", s"Invalid webhook.host '${cfg.host}'")
          )
          val port = Port.fromInt(cfg.port).getOrElse(
            throw WebhookFailure("invalid_config", s"Invalid webhook.port '${cfg.port}'")
          )
          EmberServerBuilder
            .default[IO]
            .withHost(host)
            .withPort(port)
            .withHttpApp(HttpApp[IO] { req =>
              serviceRef.get.flatMap {
                case Some(svc) => svc.httpApp(req)
                case None      => IO.pure(Response[IO](Status.ServiceUnavailable))
              }
            })
            .build
            .map(srv => Some(s"${srv.address.getHostString}:${srv.address.getPort}"))
      svc = new WebhookService(kv, graaljs, config, mutex, supervisor, boundAddr)
      _ <- Resource.eval(svc.loadFromKv)
      _ <- Resource.eval(serviceRef.set(Some(svc)))
    yield svc
