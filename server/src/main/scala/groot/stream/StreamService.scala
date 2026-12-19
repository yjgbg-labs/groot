package groot.stream

import cats.effect.{IO, Resource}
import cats.effect.std.{Mutex, Semaphore, Supervisor}
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Port}
import framework.model.JsonModel
import groot.core.graaljs.{GraalCommandSdk, GraalManager, InvalidGraalTask, JavaScript, TaskError}
import groot.core.kv.KvService
import io.circe.Json
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.UUID
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong, AtomicReference}
import org.graalvm.polyglot.Source
import org.http4s.{HttpApp, Request, Response, Status}
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.ci.CIString
import scala.util.control.NonFatal

final class StreamService private (
    kv: KvService,
    graaljs: GraalManager,
    sdkIO: IO[GraalCommandSdk],
    config: IO[StreamConfig],
    mutex: Mutex[IO],
    supervisor: Supervisor[IO],
    listenAddress: Option[String],
    deliverSession: Option[(String, String) => IO[Unit]]
):
  private final class EventsRuntime(
      var stored: StoredEvents,
      val publishedCount: AtomicLong = new AtomicLong(0L)
  )

  private final class FlatMapRuntime(
      val stored: StoredFlatMap,
      val source: Source,
      val semaphore: Semaphore[IO],
      val inFlight: AtomicInteger = new AtomicInteger(0),
      val received: AtomicLong = new AtomicLong(0L),
      val emitted: AtomicLong = new AtomicLong(0L),
      val succeeded: AtomicLong = new AtomicLong(0L),
      val failed: AtomicLong = new AtomicLong(0L),
      val lastError: AtomicReference[Option[TaskError]] = new AtomicReference(None),
      val lastEventAt: AtomicReference[Option[String]] = new AtomicReference(None)
  ):
    def toInfo: FlatMapInfo = FlatMapInfo(
      from = stored.from,
      name = stored.name,
      to = stored.to,
      code = stored.code,
      concurrency = stored.concurrency,
      cpu = stored.cpu,
      timeout = stored.timeout,
      resource = stored.resource,
      enabled = stored.enabled,
      inFlight = inFlight.get(),
      received = received.get(),
      emitted = emitted.get(),
      succeeded = succeeded.get(),
      failed = failed.get(),
      lastError = lastError.get(),
      lastEventAt = lastEventAt.get(),
      createdAt = stored.createdAt,
      updatedAt = stored.updatedAt
    )

  private var streams = Map.empty[String, EventsRuntime]
  @volatile private var webhooksByDomain = Map.empty[String, EventsRuntime]
  private var flatMaps = Map.empty[(String, String), FlatMapRuntime]

  private def serial[A](op: => IO[A]): IO[A] =
    mutex.lock.surround(IO.uncancelable(_ => IO.defer(op)))

  private def rebuildWebhookIndex(): Unit =
    webhooksByDomain = streams.values.flatMap { rt =>
      rt.stored.webhook.toList.flatMap(_.domains.map(_ -> rt))
    }.toMap

  private def loadFromKv: IO[Unit] = serial {
    for
      rawStreams <- kv.list(StreamService.eventsPrefix)
      _ <- IO {
        rawStreams.values.foreach { raw =>
          parse(raw).flatMap(JsonModel[StoredEvents].decoder.decodeJson).foreach { s =>
            streams += s.name -> new EventsRuntime(s)
          }
        }
        rebuildWebhookIndex()
      }
      rawFlatMaps <- kv.list(StreamService.flatMapPrefix)
      parsedFlatMaps = rawFlatMaps.values.toList.flatMap { raw =>
        parse(raw).flatMap(JsonModel[StoredFlatMap].decoder.decodeJson).toOption
      }
      _ <- parsedFlatMaps.traverse_ { fm =>
        if streams.contains(fm.from) then
          for
            src <- IO(StreamService.compileFlatMapSource(fm.from, fm.name, fm.code))
            sem <- Semaphore[IO](math.max(1, fm.concurrency).toLong)
            _ <- IO { flatMaps += (fm.from, fm.name) -> new FlatMapRuntime(fm, src, sem) }
          yield ()
        else IO.unit
      }
    yield ()
  }

  private def toStreamSummary(rt: EventsRuntime): EventStreamSummary =
    val subCount = flatMaps.keys.count(_._1 == rt.stored.name)
    EventStreamSummary(
      name = rt.stored.name,
      kind = rt.stored.kind,
      description = rt.stored.description,
      webhook = rt.stored.webhook.map { w =>
        WebhookInfo(
          domains = w.domains,
          path = w.path,
          methods = w.methods,
          secretHeader = w.secretHeader,
          hasSecret = w.secretValue.exists(_.nonEmpty),
          maxBodyBytes = w.maxBodyBytes,
          listenAddress = listenAddress
        )
      },
      subscriberCount = subCount,
      publishedCount = rt.publishedCount.get(),
      createdAt = rt.stored.createdAt,
      updatedAt = rt.stored.updatedAt
    )

  private def toStreamInfo(rt: EventsRuntime): EventStreamInfo =
    val subCount = flatMaps.keys.count(_._1 == rt.stored.name)
    EventStreamInfo(
      name = rt.stored.name,
      kind = rt.stored.kind,
      schema = rt.stored.schema,
      description = rt.stored.description,
      webhook = rt.stored.webhook.map { w =>
        WebhookInfo(
          domains = w.domains,
          path = w.path,
          methods = w.methods,
          secretHeader = w.secretHeader,
          hasSecret = w.secretValue.exists(_.nonEmpty),
          maxBodyBytes = w.maxBodyBytes,
          listenAddress = listenAddress
        )
      },
      subscriberCount = subCount,
      publishedCount = rt.publishedCount.get(),
      createdAt = rt.stored.createdAt,
      updatedAt = rt.stored.updatedAt
    )

  def addEvents(name: String, req: EventsAddRequest): IO[EventStreamInfo] =
    for
      cleanName <- IO(StreamService.validateName("events", name))
      _ <- IO.fromEither(
        JsonSchemaValidator.validateSchema(req.schema).left.map(msg => StreamFailure("invalid_schema", msg))
      )
      info <- serial {
        streams.get(cleanName) match
          case Some(cur) if cur.stored.kind == "webhook" =>
            IO.raiseError(StreamFailure("stream_conflict", s"Events '$cleanName' is a webhook stream; update it via stream.events.webhook"))
          case existing =>
            for
              now <- IO.realTimeInstant.map(_.toString)
              stored = StoredEvents(
                name = cleanName,
                kind = "topic",
                schema = req.schema,
                description = req.description.map(_.trim).filter(_.nonEmpty),
                webhook = None,
                createdAt = existing.map(_.stored.createdAt).getOrElse(now),
                updatedAt = now
              )
              _ <- kv.putJson(StreamService.eventsKey(cleanName), stored)
              rt = existing match
                case Some(cur) =>
                  cur.stored = stored
                  cur
                case None =>
                  val fresh = new EventsRuntime(stored)
                  streams += cleanName -> fresh
                  fresh
            yield toStreamInfo(rt)
      }
    yield info

  def addWebhook(name: String, req: WebhookAddRequest): IO[EventStreamInfo] =
    for
      cleanName <- IO(StreamService.validateName("events", name))
      domains <- IO.fromEither(DomainBinder.normalizeAndValidate(req.domains).left.map(StreamFailure("invalid_domain", _)))
      cfg <- config
      sdk <- sdkIO
      cleanPath = StreamService.normalizePath(req.path.getOrElse("/"))
      cleanMethods = req.methods.getOrElse(List("POST")).map(_.trim.toUpperCase(java.util.Locale.ROOT)).filter(_.nonEmpty).distinct
      _ <- IO.raiseWhen(cleanMethods.isEmpty)(StreamFailure("invalid_stream", "methods must contain at least one HTTP method"))
      cleanSecretHeader = req.secretHeader.map(_.trim.toLowerCase(java.util.Locale.ROOT)).filter(_.nonEmpty)
      cleanSecretValue = req.secretValue.map(_.trim).filter(_.nonEmpty)
      _ <- IO.raiseWhen(cleanSecretHeader.isDefined != cleanSecretValue.isDefined)(
        StreamFailure("invalid_stream", "secretHeader and secretValue must either both be set or both be omitted")
      )
      maxBodyBytes = req.maxBodyBytes.getOrElse(cfg.maxEventBytes)
      info <- serial {
        val conflicting = domains.flatMap { d =>
          webhooksByDomain.get(d).filter(_.stored.name != cleanName).map(rt => s"'$d' (bound to '${rt.stored.name}')")
        }
        if conflicting.nonEmpty then
          IO.raiseError(StreamFailure("domain_conflict", s"Domain(s) already bound: ${conflicting.mkString(", ")}"))
        else
          val existing = streams.get(cleanName)
          val prevDomains = existing.flatMap(_.stored.webhook).map(_.domains).getOrElse(Nil)
          val removedDomains = prevDomains.filterNot(domains.contains)
          for
            _ <- DomainBinder.bindDomains(sdk, cfg, domains)
            _ <- DomainBinder.unbindDomains(sdk, cfg, removedDomains)
            now <- IO.realTimeInstant.map(_.toString)
            storedWebhook = StoredWebhook(
              domains = domains,
              path = cleanPath,
              methods = cleanMethods,
              secretHeader = cleanSecretHeader,
              secretValue = cleanSecretValue,
              maxBodyBytes = maxBodyBytes
            )
            stored = StoredEvents(
              name = cleanName,
              kind = "webhook",
              schema = StreamService.webhookEventSchema,
              description = req.description.map(_.trim).filter(_.nonEmpty),
              webhook = Some(storedWebhook),
              createdAt = existing.map(_.stored.createdAt).getOrElse(now),
              updatedAt = now
            )
            _ <- kv.putJson(StreamService.eventsKey(cleanName), stored)
            rt = existing match
              case Some(cur) =>
                cur.stored = stored
                cur
              case None =>
                val fresh = new EventsRuntime(stored)
                streams += cleanName -> fresh
                fresh
            _ <- IO(rebuildWebhookIndex())
          yield toStreamInfo(rt)
      }
    yield info

  def listEvents: IO[List[EventStreamSummary]] = serial {
    IO(streams.values.toList.map(toStreamSummary).sortBy(_.name))
  }

  def getEvents(name: String): IO[EventStreamInfo] = serial {
    streams.get(name.trim) match
      case Some(rt) => IO.pure(toStreamInfo(rt))
      case None     => IO.raiseError(StreamFailure("stream_not_found", s"No events stream named '${name.trim}'"))
  }

  def removeEvents(name: String, force: Boolean = false): IO[Unit] =
    for
      cfg <- config
      sdk <- sdkIO
      _ <- serial {
        val clean = name.trim
        streams.get(clean) match
          case None => IO.raiseError(StreamFailure("stream_not_found", s"No events stream named '$clean'"))
          case Some(rt) =>
            val attached = flatMaps.keys.filter(_._1 == clean).toList
            if attached.nonEmpty && !force then
              IO.raiseError(StreamFailure("stream_has_subscribers", s"Events '$clean' still has ${attached.size} flatMap subscriber(s); remove them first or pass force=true"))
            else
              val domainsToUnbind = rt.stored.webhook.map(_.domains).getOrElse(Nil)
              for
                _ <- DomainBinder.unbindDomains(sdk, cfg, domainsToUnbind)
                _ <- attached.traverse_ { case (f, n) => kv.clear(StreamService.flatMapKey(f, n)).void }
                _ <- kv.clear(StreamService.eventsKey(clean)).void
                _ <- IO {
                  attached.foreach(flatMaps -= _)
                  streams -= clean
                  rebuildWebhookIndex()
                }
              yield ()
      }
    yield ()

  def addFlatMap(from: String, name: String, req: FlatMapAddRequest): IO[FlatMapInfo] =
    for
      cleanFrom <- IO(StreamService.validateName("events", from))
      cleanName <- IO(StreamService.validateName("flatMap", name))
      cleanTo = req.to.map(_.trim).filter(_.nonEmpty)
      _ <- cleanTo.traverse_ { target =>
        if StreamService.isSessionTarget(target) then
          val sid = target.stripPrefix(StreamService.sessionPrefix)
          IO.raiseWhen(sid.isEmpty)(StreamFailure("invalid_stream", "session: target must include a non-empty session ID"))
        else IO(StreamService.validateName("target events", target)).void
      }
      cfg <- config
      concurrency = req.concurrency.getOrElse(cfg.defaultConcurrency)
      _ <- IO.raiseWhen(concurrency < 1 || concurrency > cfg.maxConcurrency)(
        StreamFailure("invalid_stream", s"flatMap concurrency must be between 1 and ${cfg.maxConcurrency}")
      )
      cpu = req.cpu.getOrElse(cfg.defaultCpu)
      timeout = req.timeout.getOrElse(cfg.defaultTimeout)
      resource = req.resource.getOrElse(Map.empty)
      _ <- graaljs.validateResources(resource, Some(s"stream:$cleanFrom/$cleanName")).adaptError {
        case e: InvalidGraalTask => StreamFailure("invalid_stream", e.getMessage)
      }
      _ <- IO.raiseWhen(req.code.getBytes(UTF_8).length > JavaScript.maxSourceBytes)(
        StreamFailure("stream_limit", "flatMap JavaScript source exceeds 1 MiB")
      )
      info <- serial {
        if !streams.contains(cleanFrom) then
          IO.raiseError(StreamFailure("stream_not_found", s"No source events named '$cleanFrom'"))
        else if cleanTo.exists(t => !StreamService.isSessionTarget(t) && !streams.contains(t)) then
          IO.raiseError(StreamFailure("stream_not_found", s"No target events named '${cleanTo.get}'"))
        else
          val key = (cleanFrom, cleanName)
          val existing = flatMaps.get(key)
          if existing.isDefined && !req.overwrite.getOrElse(false) then
            IO.raiseError(StreamFailure("flatmap_exists", s"flatMap '$cleanName' already exists on events '$cleanFrom'"))
          else
            for
              now <- IO.realTimeInstant.map(_.toString)
              stored = StoredFlatMap(
                from = cleanFrom,
                name = cleanName,
                to = cleanTo,
                code = req.code,
                concurrency = concurrency,
                cpu = cpu,
                timeout = timeout,
                resource = resource,
                enabled = req.enabled.getOrElse(true),
                createdAt = existing.map(_.stored.createdAt).getOrElse(now),
                updatedAt = now
              )
              sem <- Semaphore[IO](concurrency.toLong)
              src <- IO(StreamService.compileFlatMapSource(cleanFrom, cleanName, req.code))
              _ <- kv.putJson(StreamService.flatMapKey(cleanFrom, cleanName), stored)
              rt = new FlatMapRuntime(stored, src, sem)
              _ <- IO { flatMaps += key -> rt }
            yield rt.toInfo
      }
    yield info

  def removeFlatMap(from: String, name: String): IO[Unit] = serial {
    val cleanFrom = from.trim
    val cleanName = name.trim
    val key = (cleanFrom, cleanName)
    flatMaps.get(key) match
      case None =>
        if !streams.contains(cleanFrom) then
          IO.raiseError(StreamFailure("stream_not_found", s"No events stream named '$cleanFrom'"))
        else
          IO.raiseError(StreamFailure("flatmap_not_found", s"No flatMap named '$cleanName' on events '$cleanFrom'"))
      case Some(_) =>
        kv.clear(StreamService.flatMapKey(cleanFrom, cleanName)).void *> IO { flatMaps -= key }
  }

  def listFlatMaps(from: Option[String] = None): IO[List[FlatMapInfo]] = serial {
    from.map(_.trim).filter(_.nonEmpty) match
      case Some(s) if !streams.contains(s) =>
        IO.raiseError(StreamFailure("stream_not_found", s"No events stream named '$s'"))
      case filter =>
        IO {
          flatMaps.values.toList
            .filter(rt => filter.forall(_ == rt.stored.from))
            .map(_.toInfo)
            .sortBy(i => (i.from, i.name))
        }
  }

  /** Publish a JSON event to a named events stream or virtual `session:<id>` sink.
    * Blocks automatically when any flatMap subscriber is at full concurrency.
    */
  def publish(target: String, event: Json): IO[PublishReceipt] =
    val cleanTarget = target.trim
    if StreamService.isSessionTarget(cleanTarget) then
      publishToSession(cleanTarget, event)
    else
      publishToStream(cleanTarget, event)

  private def publishToSession(target: String, event: Json): IO[PublishReceipt] =
    val sessionId = target.stripPrefix(StreamService.sessionPrefix).trim
    if sessionId.isEmpty then
      IO.raiseError(StreamFailure("invalid_stream", "session: target must include a non-empty session ID"))
    else
      val messageOpt = event.asString.orElse(event.hcursor.get[String]("message").toOption).filter(_.nonEmpty)
      messageOpt match
        case None =>
          IO.raiseError(StreamFailure("stream_schema_violation", s"Event for '$target' must be a non-empty string or object with non-empty 'message' field"))
        case Some(msg) =>
          for
            now <- IO.realTimeInstant
            _ <- deliverSession match
              case Some(deliver) => deliver(sessionId, msg)
              case None =>
                sdkIO.flatMap { sdk =>
                  DomainBinder.callOk(
                    sdk,
                    "autobot.send",
                    Some(Json.obj("id" -> Json.fromString(sessionId), "message" -> Json.fromString(msg))),
                    "delivery_error",
                    s"Failed to deliver message to session '$sessionId'"
                  ).void
                }
          yield PublishReceipt(eventId = StreamService.eventId(), stream = target, ts = now.toEpochMilli, dispatched = 1)

  private def publishToStream(streamName: String, event: Json): IO[PublishReceipt] =
    for
      cfg <- config
      eventJsonText = event.noSpaces
      _ <- IO.raiseWhen(eventJsonText.getBytes(UTF_8).length > cfg.maxEventBytes)(
        StreamFailure("stream_limit", s"Event payload exceeds ${cfg.maxEventBytes} bytes")
      )
      snapshot <- serial {
        streams.get(streamName) match
          case None => IO.raiseError(StreamFailure("stream_not_found", s"No events stream named '$streamName'"))
          case Some(rt) =>
            val active = flatMaps.values.toList.filter(fm => fm.stored.from == streamName && fm.stored.enabled)
            IO.pure((rt, active))
      }
      (streamRt, activeSubs) = snapshot
      violations = JsonSchemaValidator.validate(streamRt.stored.schema, event)
      _ <- IO.raiseWhen(violations.nonEmpty)(
        StreamFailure("stream_schema_violation", s"Event does not match events '${streamRt.stored.name}' schema: ${violations.take(5).mkString("; ")}")
      )
      now <- IO.realTimeInstant
      ts = now.toEpochMilli
      nowIso = now.toString
      eventId = StreamService.eventId()
      metaJson = Json.obj(
        "id" -> Json.fromString(eventId),
        "stream" -> Json.fromString(streamRt.stored.name),
        "ts" -> Json.fromLong(ts)
      )
      args = List(event, metaJson)
      _ <- IO(streamRt.publishedCount.incrementAndGet())
      _ <- activeSubs.parTraverse_(fm => dispatchFlatMap(fm, eventId, nowIso, args))
    yield PublishReceipt(eventId = eventId, stream = streamRt.stored.name, ts = ts, dispatched = activeSubs.size)

  private def dispatchFlatMap(rt: FlatMapRuntime, eventId: String, nowIso: String, args: List[Json]): IO[Unit] =
    IO.uncancelable { poll =>
      poll(rt.semaphore.acquire) *>
        IO {
          rt.inFlight.incrementAndGet()
          rt.received.incrementAndGet()
          rt.lastEventAt.set(Some(nowIso))
        } *>
        supervisor.supervise(
          executeFlatMap(rt, eventId, args)
            .guarantee(IO(rt.inFlight.decrementAndGet()).void *> rt.semaphore.release)
        ).onError { _ =>
          IO(rt.inFlight.decrementAndGet()).void *> rt.semaphore.release
        }.void
    }

  private def executeFlatMap(rt: FlatMapRuntime, eventId: String, args: List[Json]): IO[Unit] =
    val run = for
      task <- graaljs.submit(
        source = rt.source,
        cpu = rt.stored.cpu,
        timeout = rt.stored.timeout,
        resource = rt.stored.resource,
        args = args
      )
      res <- graaljs.result(task.id, wait = true)
      _ <-
        if res.state == "succeeded" then
          forwardOutputs(rt, res.result) *> IO(rt.succeeded.incrementAndGet()).void
        else
          IO {
            rt.failed.incrementAndGet()
            val err = res.error.getOrElse(TaskError("flatmap_error", s"Task ${task.id} ended in state '${res.state}'"))
            rt.lastError.set(Some(err))
            scribe.warn(s"Stream flatMap ${rt.stored.from}/${rt.stored.name} failed for $eventId: ${err.code}: ${err.message}")
          }
    yield ()

    run.handleErrorWith { case NonFatal(err) =>
      IO {
        rt.failed.incrementAndGet()
        val taskErr = TaskError("flatmap_error", Option(err.getMessage).getOrElse(err.toString).take(4096))
        rt.lastError.set(Some(taskErr))
        scribe.error(s"Stream flatMap ${rt.stored.from}/${rt.stored.name} failed for $eventId", err)
      }
    }

  private def forwardOutputs(rt: FlatMapRuntime, output: Option[Json]): IO[Unit] =
    output match
      case None => IO.unit
      case Some(json) if json.isNull => IO.unit
      case Some(json) =>
        val items = json.asArray.getOrElse(Vector(json))
        rt.stored.to match
          case Some(fixedTarget) =>
            items.traverse_ { item =>
              publish(fixedTarget, item) *> IO(rt.emitted.incrementAndGet()).void
            }
          case None =>
            items.traverse_ { item =>
              val c = item.hcursor
              (c.get[String]("to").toOption, c.downField("event").focus) match
                case (Some(dynTarget), Some(ev)) if dynTarget.trim.nonEmpty =>
                  publish(dynTarget, ev) *> IO(rt.emitted.incrementAndGet()).void
                case _ =>
                  IO.raiseError(StreamFailure("invalid_flatmap_output", s"Dynamic flatMap '${rt.stored.name}' (without fixed 'to') must return objects shaped { to, event }"))
            }

  private[stream] def webhookHttpApp: HttpApp[IO] = HttpApp[IO] { req =>
    val rawHost = req.headers.get(CIString("Host")).map(_.head.value).getOrElse("")
    val domain = rawHost.trim.toLowerCase(java.util.Locale.ROOT).takeWhile(_ != ':').stripSuffix(".")
    webhooksByDomain.get(domain) match
      case None =>
        IO.pure(Response[IO](Status.NotFound).withEntity(s"No webhook events bound for host '$domain'"))
      case Some(rt) =>
        rt.stored.webhook match
          case None     => IO.pure(Response[IO](Status.NotFound))
          case Some(wh) => handleWebhookRequest(req, domain, rt, wh)
  }

  private def handleWebhookRequest(req: Request[IO], domain: String, rt: EventsRuntime, wh: StoredWebhook): IO[Response[IO]] =
    val reqMethod = req.method.name.toUpperCase(java.util.Locale.ROOT)
    val reqPath = req.uri.path.renderString
    if !wh.methods.contains(reqMethod) then
      IO.pure(Response[IO](Status.MethodNotAllowed).withEntity(s"Method $reqMethod not allowed"))
    else if !StreamService.pathMatches(wh.path, reqPath) then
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
            val headersMap = req.headers.headers.groupMapReduce(_.name.toString.toLowerCase(java.util.Locale.ROOT))(_.value)((a, b) => s"$a, $b")
            val queryMap = req.uri.query.pairs.collect { case (k, v) => k -> v.getOrElse("") }.toMap
            val bodyText = new String(bodyBytes, UTF_8)
            val parsedJson = if bodyText.trim.nonEmpty then parse(bodyText).toOption else None
            val fields = List(
              "domain" -> Json.fromString(domain),
              "method" -> Json.fromString(reqMethod),
              "path" -> Json.fromString(reqPath),
              "query" -> Json.obj(queryMap.map { case (k, v) => k -> Json.fromString(v) }.toSeq*),
              "headers" -> Json.obj(headersMap.map { case (k, v) => k -> Json.fromString(v) }.toSeq*),
              "body" -> Json.fromString(bodyText)
            ) ++ parsedJson.map("json" -> _)
            val eventJson = Json.obj(fields*)
            // Immediately ack 200 OK to webhook caller and dispatch into the events stream in background
            supervisor.supervise(
              publish(rt.stored.name, eventJson).void.handleErrorWith { err =>
                IO(scribe.error(s"Webhook publish failed for '${rt.stored.name}' ($domain$reqPath)", err))
              }
            ).as(Response[IO](Status.Ok).withEntity("ok"))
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

object StreamService:
  private val eventsPrefix = "stream:events:"
  private val flatMapPrefix = "stream:flatmap:"
  private[stream] val sessionPrefix = "session:"
  private val namePattern = "^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$".r

  private def eventsKey(name: String): String = s"$eventsPrefix$name"
  private def flatMapKey(from: String, name: String): String = s"$flatMapPrefix$from:$name"
  private def eventId(): String = "evt_" + UUID.randomUUID().toString.replace("-", "")
  private[stream] def isSessionTarget(target: String): Boolean = target.startsWith(sessionPrefix)

  private def validateName(kind: String, raw: String): String =
    val clean = raw.trim
    if !namePattern.matches(clean) then
      throw StreamFailure("invalid_stream", s"Invalid $kind name '$raw': must match ${namePattern.regex}")
    clean

  private def normalizePath(raw: String): String =
    val trimmed = raw.trim
    if trimmed.isEmpty || trimmed == "/" then "/"
    else if trimmed.startsWith("/") then trimmed
    else s"/$trimmed"

  private def pathMatches(configured: String, incoming: String): Boolean =
    if configured == "/" then true
    else incoming == configured || incoming.startsWith(configured.stripSuffix("/") + "/")

  private def compileFlatMapSource(from: String, name: String, code: String): Source =
    val digest = MessageDigest.getInstance("SHA-256")
      .digest(code.getBytes(UTF_8))
      .take(8)
      .map("%02x".format(_))
      .mkString
    JavaScript.functionSource(
      text = code,
      params = List("event", "meta"),
      name = s"stream-$from-$name-$digest.graal.js",
      cached = true
    )

  val webhookEventSchema: Json = Json.obj(
    "type" -> Json.fromString("object"),
    "required" -> Json.arr(
      Json.fromString("domain"),
      Json.fromString("method"),
      Json.fromString("path"),
      Json.fromString("body")
    ),
    "properties" -> Json.obj(
      "domain" -> Json.obj("type" -> Json.fromString("string"), "minLength" -> Json.fromInt(1)),
      "method" -> Json.obj("type" -> Json.fromString("string"), "minLength" -> Json.fromInt(1)),
      "path" -> Json.obj("type" -> Json.fromString("string")),
      "query" -> Json.obj("type" -> Json.fromString("object")),
      "headers" -> Json.obj("type" -> Json.fromString("object")),
      "body" -> Json.obj("type" -> Json.fromString("string")),
      "json" -> Json.obj()
    )
  )

  def resource(
      kv: KvService,
      graaljs: GraalManager,
      sdk: IO[GraalCommandSdk],
      config: IO[StreamConfig] = IO.pure(StreamConfig()),
      deliverSession: Option[(String, String) => IO[Unit]] = None
  ): Resource[IO, StreamService] =
    for
      cfg <- Resource.eval(config)
      mutex <- Resource.eval(Mutex[IO])
      supervisor <- Supervisor[IO](await = true)
      serviceRef <- Resource.eval(IO.ref[Option[StreamService]](None))
      boundAddr <-
        if !cfg.webhookEnabled then Resource.pure[IO, Option[String]](None)
        else
          val host = Host.fromString(cfg.webhookHost.trim).getOrElse(
            throw StreamFailure("invalid_config", s"Invalid stream.webhookHost '${cfg.webhookHost}'")
          )
          val port = Port.fromInt(cfg.webhookPort).getOrElse(
            throw StreamFailure("invalid_config", s"Invalid stream.webhookPort '${cfg.webhookPort}'")
          )
          EmberServerBuilder
            .default[IO]
            .withHost(host)
            .withPort(port)
            .withHttpApp(HttpApp[IO] { req =>
              serviceRef.get.flatMap {
                case Some(svc) => svc.webhookHttpApp(req)
                case None      => IO.pure(Response[IO](Status.ServiceUnavailable))
              }
            })
            .build
            .map(srv => Some(s"${srv.address.getHostString}:${srv.address.getPort}"))
      service = new StreamService(kv, graaljs, sdk, config, mutex, supervisor, boundAddr, deliverSession)
      _ <- Resource.eval(service.loadFromKv)
      _ <- Resource.eval(serviceRef.set(Some(service)))
    yield service
