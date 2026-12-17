package groot.httpserver

import cats.effect.{Deferred, IO, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Port}
import framework.model.JsonModel
import framework.validation.Contracts
import fs2.Chunk
import groot.core.graaljs.GraalCommandSdk
import groot.core.kv.KvService
import io.circe.Json
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.util.{Base64, UUID}
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong}
import org.http4s.{Header, Headers, HttpApp, Request, Response, Status}
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.headers.`Content-Type`
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.util.Try
import scala.util.control.NonFatal

final class HttpServerService private (
    kv: KvService,
    sdkIO: IO[GraalCommandSdk],
    config: IO[HttpServerConfig],
    mutex: Mutex[IO],
    listenAddress: Option[String]
):
  private final case class HttpReply(
      status: Int,
      headers: Map[String, String],
      bodyBytes: Array[Byte]
  )

  private final class BindingRuntime(
      var stored: StoredBinding,
      val inFlight: AtomicInteger = new AtomicInteger(0),
      val requests: AtomicLong = new AtomicLong(0L),
      val responded: AtomicLong = new AtomicLong(0L),
      val timedOut: AtomicLong = new AtomicLong(0L)
  ):
    def toInfo: HttpBindingInfo = HttpBindingInfo(
      stream = stored.stream,
      domains = stored.domains,
      timeout = stored.timeout,
      maxBodyBytes = stored.maxBodyBytes,
      listenAddress = listenAddress,
      inFlight = inFlight.get(),
      requests = requests.get(),
      responded = responded.get(),
      timedOut = timedOut.get(),
      createdAt = stored.createdAt,
      updatedAt = stored.updatedAt
    )

  private var bindingsByStream = Map.empty[String, BindingRuntime]
  @volatile private var bindingsByDomain = Map.empty[String, BindingRuntime]
  private val pending = new ConcurrentHashMap[String, Deferred[IO, HttpReply]]()

  private def serial[A](op: => IO[A]): IO[A] =
    mutex.lock.surround(IO.uncancelable(_ => IO.defer(op)))

  private def rebuildDomainIndex(): Unit =
    bindingsByDomain = bindingsByStream.values.flatMap(rt => rt.stored.domains.map(_ -> rt)).toMap

  private def loadFromKv: IO[Unit] = serial {
    kv.list(HttpServerService.bindingPrefix).flatMap { rawEntries =>
      IO {
        rawEntries.values.foreach { raw =>
          parse(raw).flatMap(JsonModel[StoredBinding].decoder.decodeJson).foreach { b =>
            bindingsByStream += b.stream -> new BindingRuntime(b)
          }
        }
        rebuildDomainIndex()
      }
    }
  }

  def bind(streamName: String, req: HttpBindRequest): IO[HttpBindingInfo] =
    for
      cleanStream <- IO(streamName.trim)
      _ <- IO.raiseWhen(cleanStream.isEmpty)(HttpServerFailure("invalid_binding", "Stream name must not be blank"))
      domains <- IO.fromEither(DomainBinder.normalizeAndValidate(req.domains).left.map(HttpServerFailure("invalid_domain", _)))
      cfg <- config
      sdk <- sdkIO
      timeout = req.timeout.getOrElse(cfg.defaultTimeout)
      maxBodyBytes = req.maxBodyBytes.getOrElse(cfg.maxBodyBytes)
      autoCreate = req.autoCreateStream.getOrElse(true)
      _ <- ensureStreamExists(sdk, cleanStream, autoCreate)
      info <- serial {
        val conflicting = domains.flatMap { d =>
          bindingsByDomain.get(d).filter(_.stored.stream != cleanStream).map(rt => s"'$d' (bound to '${rt.stored.stream}')")
        }
        if conflicting.nonEmpty then
          IO.raiseError(HttpServerFailure("domain_conflict", s"Domain(s) already bound: ${conflicting.mkString(", ")}"))
        else
          val existing = bindingsByStream.get(cleanStream)
          val prevDomains = existing.map(_.stored.domains).getOrElse(Nil)
          val removedDomains = prevDomains.filterNot(domains.contains)
          for
            _ <- DomainBinder.bindDomains(sdk, cfg, domains)
            _ <- DomainBinder.unbindDomains(sdk, cfg, removedDomains)
            now <- IO.realTimeInstant.map(_.toString)
            stored = StoredBinding(
              stream = cleanStream,
              domains = domains,
              timeout = timeout,
              maxBodyBytes = maxBodyBytes,
              createdAt = existing.map(_.stored.createdAt).getOrElse(now),
              updatedAt = now
            )
            _ <- kv.putJson(HttpServerService.bindingKey(cleanStream), stored)
            rt = existing match
              case Some(cur) =>
                cur.stored = stored
                cur
              case None =>
                val fresh = new BindingRuntime(stored)
                bindingsByStream += cleanStream -> fresh
                fresh
            _ <- IO(rebuildDomainIndex())
          yield rt.toInfo
      }
    yield info

  def unbind(streamName: String): IO[Unit] =
    for
      cfg <- config
      sdk <- sdkIO
      _ <- serial {
        val clean = streamName.trim
        bindingsByStream.get(clean) match
          case None => IO.raiseError(HttpServerFailure("binding_not_found", s"No HTTP binding for stream '$clean'"))
          case Some(rt) =>
            for
              _ <- DomainBinder.unbindDomains(sdk, cfg, rt.stored.domains)
              _ <- kv.clear(HttpServerService.bindingKey(clean)).void
              _ <- IO {
                bindingsByStream -= clean
                rebuildDomainIndex()
              }
            yield ()
      }
    yield ()

  def list: IO[List[HttpBindingInfo]] = serial {
    IO(bindingsByStream.values.toList.map(_.toInfo).sortBy(_.stream))
  }

  def respond(req: HttpServerResponseRequest): IO[HttpServerResponseReceipt] =
    for
      bytes <- IO {
        req.body match
          case None => Array.emptyByteArray
          case Some(text) =>
            req.bodyEncoding.trim.toLowerCase(java.util.Locale.ROOT) match
              case "utf8" | "" => text.getBytes(UTF_8)
              case "base64" =>
                Try(Base64.getDecoder.decode(text)).getOrElse(
                  throw HttpServerFailure("invalid_response", "Invalid base64 body")
                )
              case other =>
                throw HttpServerFailure("invalid_response", s"Unsupported bodyEncoding '$other': expected utf8 or base64")
      }
      delivered <- IO {
        Option(pending.remove(req.reqId.trim))
      }.flatMap {
        case None => IO.pure(false)
        case Some(slot) => slot.complete(HttpReply(req.status, req.headers, bytes)).as(true)
      }
    yield HttpServerResponseReceipt(reqId = req.reqId.trim, delivered = delivered)

  private def ensureStreamExists(sdk: GraalCommandSdk, streamName: String, autoCreate: Boolean): IO[Unit] =
    sdk.call("stream.get", Some(Json.obj("name" -> Json.fromString(streamName)))).flatMap { res =>
      val status = res.hcursor.get[Int]("status").getOrElse(500)
      if status >= 200 && status < 300 then IO.unit
      else if !autoCreate then
        IO.raiseError(HttpServerFailure("stream_not_found", s"Stream '$streamName' does not exist (set autoCreateStream=true or create it first)"))
      else
        DomainBinder.callOk(
          sdk,
          "stream.add",
          Some(Json.obj(
            "name" -> Json.fromString(streamName),
            "body" -> Json.obj(
              "description" -> Json.fromString("HTTP ingress stream bound by httpServer"),
              "schema" -> HttpServerService.httpRequestSchema
            )
          )),
          "stream_error",
          s"Failed to auto-create stream '$streamName'"
        ).void
    }

  private[httpserver] def httpApp: HttpApp[IO] = HttpApp[IO] { req =>
    val rawHost = req.headers.get(CIString("Host")).map(_.head.value).getOrElse("")
    val domain = rawHost.trim.toLowerCase(java.util.Locale.ROOT).takeWhile(_ != ':').stripSuffix(".")
    bindingsByDomain.get(domain) match
      case None =>
        IO.pure(Response[IO](Status.NotFound).withEntity(s"No httpServer binding for host '$domain'"))
      case Some(rt) =>
        handleInbound(req, domain, rt)
  }

  private def handleInbound(req: Request[IO], domain: String, rt: BindingRuntime): IO[Response[IO]] =
    val maxBytes = rt.stored.maxBodyBytes
    val timeoutDur = Contracts.parseDuration(rt.stored.timeout)
    val reqId = HttpServerService.reqId()

    readLimitedBody(req, maxBytes).flatMap {
      case None =>
        IO.pure(Response[IO](Status.PayloadTooLarge).withEntity(s"Request body exceeds $maxBytes bytes"))
      case Some(bodyBytes) =>
        val headersMap = req.headers.headers.groupMapReduce(_.name.toString.toLowerCase(java.util.Locale.ROOT))(_.value)((a, b) => s"$a, $b")
        val queryMap = req.uri.query.pairs.collect { case (k, v) => k -> v.getOrElse("") }.toMap
        val bodyText = new String(bodyBytes, UTF_8)
        val eventJson = Json.obj(
          "reqId" -> Json.fromString(reqId),
          "domain" -> Json.fromString(domain),
          "method" -> Json.fromString(req.method.name),
          "path" -> Json.fromString(req.uri.path.renderString),
          "query" -> Json.obj(queryMap.map { case (k, v) => k -> Json.fromString(v) }.toSeq*),
          "headers" -> Json.obj(headersMap.map { case (k, v) => k -> Json.fromString(v) }.toSeq*),
          "body" -> Json.fromString(bodyText)
        )

        val run = for
          sdk <- sdkIO
          slot <- Deferred[IO, HttpReply]
          _ <- IO {
            rt.requests.incrementAndGet()
            rt.inFlight.incrementAndGet()
            pending.put(reqId, slot)
          }
          resp <- (
            for
              start <- IO.monotonic
              pubRes <- DomainBinder.callOk(
                sdk,
                "stream.publish",
                Some(Json.obj(
                  "stream" -> Json.fromString(rt.stored.stream),
                  "body" -> eventJson
                )),
                "stream_error",
                s"Failed to publish HTTP request to stream '${rt.stored.stream}'"
              ).timeoutTo(timeoutDur, IO.raiseError(HttpServerFailure("timeout", "Timed out waiting for stream backpressure")))
              dispatched = pubRes.hcursor.downField("body").get[Int]("dispatched").getOrElse(0)
              out <-
                if dispatched == 0 then
                  IO.pure(Response[IO](Status.ServiceUnavailable).withEntity(s"No active listener on stream '${rt.stored.stream}'"))
                else
                  for
                    now <- IO.monotonic
                    remaining = (timeoutDur - (now - start)).max(1.milli)
                    replyOpt <- slot.get.map(Some(_)).timeoutTo(remaining, IO.pure(None))
                    httpResp <- replyOpt match
                      case Some(reply) =>
                        IO { rt.responded.incrementAndGet() }.as(buildResponse(reply))
                      case None =>
                        IO { rt.timedOut.incrementAndGet() }.as(
                          Response[IO](Status.GatewayTimeout).withEntity(s"Timed out after ${rt.stored.timeout} waiting for response to $reqId")
                        )
                  yield httpResp
            yield out
          ).guarantee(IO {
            pending.remove(reqId)
            rt.inFlight.decrementAndGet()
            ()
          })
        yield resp

        run.handleErrorWith {
          case e: HttpServerFailure if e.code == "timeout" =>
            IO { rt.timedOut.incrementAndGet() }.as(Response[IO](Status.GatewayTimeout).withEntity(e.getMessage))
          case NonFatal(err) =>
            IO(scribe.warn(s"httpServer inbound error for $domain (${rt.stored.stream}): ${err.getMessage}")).as(
              Response[IO](Status.BadGateway).withEntity(s"Upstream stream error: ${Option(err.getMessage).getOrElse(err.toString)}")
            )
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

  private def buildResponse(reply: HttpReply): Response[IO] =
    val st = Status.fromInt(reply.status).getOrElse(Status.Ok)
    val rawHeaders = reply.headers.toList.map { case (k, v) => Header.Raw(CIString(k), v) }
    val base = Response[IO](status = st, headers = Headers(rawHeaders))
    if reply.bodyBytes.isEmpty then base
    else base.withBodyStream(fs2.Stream.chunk(Chunk.array(reply.bodyBytes)))

object HttpServerService:
  private val bindingPrefix = "httpServer:bind:"
  private def bindingKey(stream: String): String = s"$bindingPrefix$stream"
  private def reqId(): String = "req_" + UUID.randomUUID().toString.replace("-", "")

  val httpRequestSchema: Json = Json.obj(
    "type" -> Json.fromString("object"),
    "required" -> Json.arr(
      Json.fromString("reqId"),
      Json.fromString("domain"),
      Json.fromString("method"),
      Json.fromString("path")
    ),
    "properties" -> Json.obj(
      "reqId" -> Json.obj("type" -> Json.fromString("string"), "minLength" -> Json.fromInt(1)),
      "domain" -> Json.obj("type" -> Json.fromString("string"), "minLength" -> Json.fromInt(1)),
      "method" -> Json.obj("type" -> Json.fromString("string"), "minLength" -> Json.fromInt(1)),
      "path" -> Json.obj("type" -> Json.fromString("string")),
      "query" -> Json.obj("type" -> Json.fromString("object")),
      "headers" -> Json.obj("type" -> Json.fromString("object")),
      "body" -> Json.obj("type" -> Json.fromString("string"))
    )
  )

  def resource(
      kv: KvService,
      sdk: IO[GraalCommandSdk],
      config: IO[HttpServerConfig] = IO.pure(HttpServerConfig())
  ): Resource[IO, HttpServerService] =
    for
      cfg <- Resource.eval(config)
      mutex <- Resource.eval(Mutex[IO])
      serviceRef <- Resource.eval(IO.ref[Option[HttpServerService]](None))
      boundAddr <-
        if !cfg.enabled then Resource.pure[IO, Option[String]](None)
        else
          val host = Host.fromString(cfg.host.trim).getOrElse(
            throw HttpServerFailure("invalid_config", s"Invalid httpServer.host '${cfg.host}'")
          )
          val port = Port.fromInt(cfg.port).getOrElse(
            throw HttpServerFailure("invalid_config", s"Invalid httpServer.port '${cfg.port}'")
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
      svc = new HttpServerService(kv, sdk, config, mutex, boundAddr)
      _ <- Resource.eval(svc.loadFromKv)
      _ <- Resource.eval(serviceRef.set(Some(svc)))
    yield svc
