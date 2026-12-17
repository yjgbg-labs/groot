package groot.stream

import cats.effect.{IO, Resource}
import cats.effect.std.{Mutex, Semaphore, Supervisor}
import cats.syntax.all.*
import framework.model.JsonModel
import groot.core.graaljs.{GraalManager, InvalidGraalTask, JavaScript, TaskError}
import groot.core.kv.KvService
import io.circe.Json
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.time.Instant
import java.util.UUID
import java.util.concurrent.atomic.{AtomicInteger, AtomicLong, AtomicReference}
import org.graalvm.polyglot.Source
import scala.util.control.NonFatal

final class StreamService private (
    kv: KvService,
    graaljs: GraalManager,
    config: IO[StreamConfig],
    mutex: Mutex[IO],
    supervisor: Supervisor[IO]
):
  private final class StreamRuntime(
      var stored: StoredStream,
      val publishedCount: AtomicLong = new AtomicLong(0L)
  )

  private final class ListenerRuntime(
      val stored: StoredListener,
      val source: Source,
      val semaphore: Semaphore[IO],
      val inFlight: AtomicInteger = new AtomicInteger(0),
      val received: AtomicLong = new AtomicLong(0L),
      val succeeded: AtomicLong = new AtomicLong(0L),
      val failed: AtomicLong = new AtomicLong(0L),
      val lastError: AtomicReference[Option[TaskError]] = new AtomicReference(None),
      val lastEventAt: AtomicReference[Option[String]] = new AtomicReference(None)
  ):
    def toInfo: ListenerInfo = ListenerInfo(
      stream = stored.stream,
      name = stored.name,
      code = stored.code,
      concurrency = stored.concurrency,
      cpu = stored.cpu,
      timeout = stored.timeout,
      resource = stored.resource,
      enabled = stored.enabled,
      inFlight = inFlight.get(),
      received = received.get(),
      succeeded = succeeded.get(),
      failed = failed.get(),
      lastError = lastError.get(),
      lastEventAt = lastEventAt.get(),
      createdAt = stored.createdAt,
      updatedAt = stored.updatedAt
    )

  private var streams = Map.empty[String, StreamRuntime]
  private var listeners = Map.empty[(String, String), ListenerRuntime]

  private def serial[A](op: => IO[A]): IO[A] =
    mutex.lock.surround(IO.uncancelable(_ => IO.defer(op)))

  private def loadFromKv: IO[Unit] = serial {
    for
      rawStreams <- kv.list(StreamService.streamPrefix)
      _ <- IO {
        rawStreams.foreach { (_, raw) =>
          parse(raw).flatMap(JsonModel[StoredStream].decoder.decodeJson).foreach { s =>
            streams += s.name -> new StreamRuntime(s)
          }
        }
      }
      rawListeners <- kv.list(StreamService.listenerPrefix)
      parsedListeners = rawListeners.values.toList.flatMap { raw =>
        parse(raw).flatMap(JsonModel[StoredListener].decoder.decodeJson).toOption
      }
      _ <- parsedListeners.traverse_ { l =>
        if streams.contains(l.stream) then
          for
            src <- IO(StreamService.compileListenerSource(l.stream, l.name, l.code))
            sem <- Semaphore[IO](math.max(1, l.concurrency).toLong)
            _ <- IO { listeners += (l.stream, l.name) -> new ListenerRuntime(l, src, sem) }
          yield ()
        else IO.unit
      }
    yield ()
  }

  private def streamInfo(rt: StreamRuntime): StreamInfo =
    val count = listeners.keys.count(_._1 == rt.stored.name)
    StreamInfo(
      name = rt.stored.name,
      schema = rt.stored.schema,
      description = rt.stored.description,
      listenerCount = count,
      publishedCount = rt.publishedCount.get(),
      createdAt = rt.stored.createdAt,
      updatedAt = rt.stored.updatedAt
    )

  def add(name: String, req: StreamDefineRequest): IO[StreamInfo] =
    for
      cleanName <- IO(StreamService.validateName("stream", name))
      _ <- IO.fromEither(
        JsonSchemaValidator.validateSchema(req.schema).left.map(msg => StreamFailure("invalid_schema", msg))
      )
      info <- serial {
        for
          now <- IO.realTimeInstant.map(_.toString)
          existing = streams.get(cleanName)
          stored = StoredStream(
            name = cleanName,
            schema = req.schema,
            description = req.description.map(_.trim).filter(_.nonEmpty),
            createdAt = existing.map(_.stored.createdAt).getOrElse(now),
            updatedAt = now
          )
          _ <- kv.putJson(StreamService.streamKey(cleanName), stored)
          rt = existing match
            case Some(current) =>
              current.stored = stored
              current
            case None =>
              val fresh = new StreamRuntime(stored)
              streams += cleanName -> fresh
              fresh
        yield streamInfo(rt)
      }
    yield info

  def list: IO[List[StreamInfo]] = serial {
    IO(streams.values.toList.map(streamInfo).sortBy(_.name))
  }

  def get(name: String): IO[StreamInfo] = serial {
    streams.get(name.trim) match
      case Some(rt) => IO.pure(streamInfo(rt))
      case None     => IO.raiseError(StreamFailure("stream_not_found", s"No stream named '${name.trim}'"))
  }

  def remove(name: String, force: Boolean = false): IO[Unit] = serial {
    val clean = name.trim
    streams.get(clean) match
      case None => IO.raiseError(StreamFailure("stream_not_found", s"No stream named '$clean'"))
      case Some(_) =>
        val attached = listeners.keys.filter(_._1 == clean).toList
        if attached.nonEmpty && !force then
          IO.raiseError(StreamFailure("stream_has_listeners", s"Stream '$clean' still has ${attached.size} listener(s); remove them first or pass force=true"))
        else
          for
            _ <- attached.traverse_ { case (s, l) => kv.clear(StreamService.listenerKey(s, l)).void }
            _ <- kv.clear(StreamService.streamKey(clean)).void
            _ <- IO {
              attached.foreach(listeners -= _)
              streams -= clean
            }
          yield ()
  }

  def addListener(streamName: String, name: String, req: ListenerAddRequest): IO[ListenerInfo] =
    for
      cleanStream <- IO(StreamService.validateName("stream", streamName))
      cleanName <- IO(StreamService.validateName("listener", name))
      cfg <- config
      concurrency = req.concurrency.getOrElse(cfg.defaultConcurrency)
      _ <- IO.raiseWhen(concurrency < 1 || concurrency > cfg.maxConcurrency)(
        StreamFailure("invalid_stream", s"Listener concurrency must be between 1 and ${cfg.maxConcurrency}")
      )
      cpu = req.cpu.getOrElse(cfg.defaultCpu)
      timeout = req.timeout.getOrElse(cfg.defaultTimeout)
      resource = req.resource.getOrElse(Map.empty)
      _ <- graaljs.validateResources(resource, Some(s"stream:$cleanStream/$cleanName")).adaptError {
        case e: InvalidGraalTask => StreamFailure("invalid_stream", e.getMessage)
      }
      _ <- IO.raiseWhen(req.code.getBytes(UTF_8).length > JavaScript.maxSourceBytes)(
        StreamFailure("stream_limit", "Listener JavaScript source exceeds 1 MiB")
      )
      info <- serial {
        streams.get(cleanStream) match
          case None => IO.raiseError(StreamFailure("stream_not_found", s"No stream named '$cleanStream'"))
          case Some(_) =>
            val key = (cleanStream, cleanName)
            val existing = listeners.get(key)
            if existing.isDefined && !req.overwrite.getOrElse(false) then
              IO.raiseError(StreamFailure("listener_exists", s"Listener '$cleanName' already exists on stream '$cleanStream'"))
            else
              for
                now <- IO.realTimeInstant.map(_.toString)
                stored = StoredListener(
                  stream = cleanStream,
                  name = cleanName,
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
                src <- IO(StreamService.compileListenerSource(cleanStream, cleanName, req.code))
                _ <- kv.putJson(StreamService.listenerKey(cleanStream, cleanName), stored)
                rt = new ListenerRuntime(stored, src, sem)
                _ <- IO { listeners += key -> rt }
              yield rt.toInfo
      }
    yield info

  def removeListener(streamName: String, name: String): IO[Unit] = serial {
    val cleanStream = streamName.trim
    val cleanName = name.trim
    val key = (cleanStream, cleanName)
    listeners.get(key) match
      case None =>
        if !streams.contains(cleanStream) then
          IO.raiseError(StreamFailure("stream_not_found", s"No stream named '$cleanStream'"))
        else
          IO.raiseError(StreamFailure("listener_not_found", s"No listener named '$cleanName' on stream '$cleanStream'"))
      case Some(_) =>
        kv.clear(StreamService.listenerKey(cleanStream, cleanName)).void *> IO { listeners -= key }
  }

  def listListeners(streamName: Option[String] = None): IO[List[ListenerInfo]] = serial {
    streamName.map(_.trim).filter(_.nonEmpty) match
      case Some(s) if !streams.contains(s) =>
        IO.raiseError(StreamFailure("stream_not_found", s"No stream named '$s'"))
      case filter =>
        IO {
          listeners.values.toList
            .filter(rt => filter.forall(_ == rt.stored.stream))
            .map(_.toInfo)
            .sortBy(i => (i.stream, i.name))
        }
  }

  /** Push an event to all enabled listeners on `streamName`.
    * Automatically blocks when any listener's in-flight executions reach its configured `concurrency`.
    */
  def publish(streamName: String, event: Json): IO[PublishReceipt] =
    for
      cfg <- config
      eventJsonText = event.noSpaces
      _ <- IO.raiseWhen(eventJsonText.getBytes(UTF_8).length > cfg.maxEventBytes)(
        StreamFailure("stream_limit", s"Event payload exceeds ${cfg.maxEventBytes} bytes")
      )
      snapshot <- serial {
        val clean = streamName.trim
        streams.get(clean) match
          case None => IO.raiseError(StreamFailure("stream_not_found", s"No stream named '$clean'"))
          case Some(rt) =>
            val active = listeners.values.toList.filter(l => l.stored.stream == clean && l.stored.enabled)
            IO.pure((rt, active))
      }
      (streamRt, activeListeners) = snapshot
      violations = JsonSchemaValidator.validate(streamRt.stored.schema, event)
      _ <- IO.raiseWhen(violations.nonEmpty)(
        StreamFailure("stream_schema_violation", s"Event does not match stream '${streamRt.stored.name}' schema: ${violations.take(5).mkString("; ")}")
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
      _ <- activeListeners.parTraverse_ { l =>
        dispatchToListener(l, eventId, nowIso, args)
      }
    yield PublishReceipt(eventId = eventId, stream = streamRt.stored.name, ts = ts, dispatched = activeListeners.size)

  private def dispatchToListener(rt: ListenerRuntime, eventId: String, nowIso: String, args: List[Json]): IO[Unit] =
    IO.uncancelable { poll =>
      poll(rt.semaphore.acquire) *>
        IO {
          rt.inFlight.incrementAndGet()
          rt.received.incrementAndGet()
          rt.lastEventAt.set(Some(nowIso))
        } *>
        supervisor.supervise(
          executeListener(rt, eventId, args)
            .guarantee(IO(rt.inFlight.decrementAndGet()).void *> rt.semaphore.release)
        ).onError { _ =>
          IO(rt.inFlight.decrementAndGet()).void *> rt.semaphore.release
        }.void
    }

  private def executeListener(rt: ListenerRuntime, eventId: String, args: List[Json]): IO[Unit] =
    val run = for
      task <- graaljs.submit(
        source = rt.source,
        cpu = rt.stored.cpu,
        timeout = rt.stored.timeout,
        resource = rt.stored.resource,
        args = args
      )
      res <- graaljs.result(task.id, wait = true)
      _ <- IO {
        if res.state == "succeeded" then
          rt.succeeded.incrementAndGet()
        else
          rt.failed.incrementAndGet()
          val err = res.error.getOrElse(TaskError("listener_error", s"Task ${task.id} ended in state '${res.state}'"))
          rt.lastError.set(Some(err))
          scribe.warn(s"Stream listener ${rt.stored.stream}/${rt.stored.name} failed for $eventId: ${err.code}: ${err.message}")
      }
    yield ()

    run.handleErrorWith { case NonFatal(err) =>
      IO {
        rt.failed.incrementAndGet()
        val taskErr = TaskError("listener_error", Option(err.getMessage).getOrElse(err.toString).take(4096))
        rt.lastError.set(Some(taskErr))
        scribe.error(s"Stream listener ${rt.stored.stream}/${rt.stored.name} crashed for $eventId", err)
      }
    }

object StreamService:
  private val streamPrefix = "stream:def:"
  private val listenerPrefix = "stream:listener:"
  private val namePattern = "^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$".r

  private def streamKey(name: String): String = s"$streamPrefix$name"
  private def listenerKey(stream: String, name: String): String = s"$listenerPrefix$stream:$name"
  private def eventId(): String = "evt_" + UUID.randomUUID().toString.replace("-", "")

  private def compileListenerSource(stream: String, name: String, code: String): Source =
    val digest = MessageDigest.getInstance("SHA-256")
      .digest(code.getBytes(UTF_8))
      .take(8)
      .map("%02x".format(_))
      .mkString
    JavaScript.functionSource(
      text = code,
      params = List("event", "meta"),
      name = s"stream-$stream-$name-$digest.graal.js",
      cached = true
    )

  private def validateName(kind: String, raw: String): String =
    val clean = raw.trim
    if !namePattern.matches(clean) then
      throw StreamFailure("invalid_stream", s"Invalid $kind name '$raw': must match ${namePattern.regex}")
    clean

  def resource(
      kv: KvService,
      graaljs: GraalManager,
      config: IO[StreamConfig] = IO.pure(StreamConfig())
  ): Resource[IO, StreamService] =
    for
      mutex <- Resource.eval(Mutex[IO])
      supervisor <- Supervisor[IO](await = true)
      service = new StreamService(kv, graaljs, config, mutex, supervisor)
      _ <- Resource.eval(service.loadFromKv)
    yield service
