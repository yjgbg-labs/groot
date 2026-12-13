package groot.notify

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import framework.model.JsonModel
import groot.core.graaljs.{GraalManager, GraalTask, JavaScript, TaskError, Validation => GraalValidation}
import groot.core.kv.{KvLimit, KvService}
import groot.schedule.{JobState, RetryPolicy, ScheduleBackend, ScheduledItem, Scheduler, Validation => ScheduleValidation}
import io.circe.Json
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.security.MessageDigest
import java.time.{Duration => JDuration, Instant, OffsetDateTime, ZonedDateTime}
import java.util.{HexFormat, UUID}
import org.graalvm.polyglot.Source

/** Session trigger manager backed directly by `KvService` (`notify:trigger:<id>`) and a dedicated `Scheduler`. */
final class NotifyTriggerManager private (
    store: NotifyTriggerManager.TriggerStore,
    notifyService: NotifyService,
    graaljs: GraalManager,
    val scheduler: Scheduler,
    config: IO[NotifyConfig]
):
  def loop: IO[Unit] = scheduler.loop

  def when(sessionId: String, cwd: Option[String], request: NotifyWhenRequest): IO[NotifyTrigger] =
    for
      cfg <- config
      now <- IO.realTimeInstant
      cleanSession = sessionId.trim
      cleanCwd = cwd.map(_.trim).filter(_.nonEmpty)
      everyText = request.every.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.defaultEvery)
      delayText = request.delay.map(_.trim).filter(_.nonEmpty).getOrElse(NotifyTriggerManager.defaultDelay)
      cpuText = request.cpu.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.defaultCpu)
      scriptTimeoutText = request.scriptTimeout.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.defaultScriptTimeout)
      timeoutText = request.timeout.map(_.trim).filter(_.nonEmpty)
      once = request.once.getOrElse(true)
      resMap = request.resource.getOrElse(Map.empty)
      delayMs <- IO {
        notifyService.validateTargetSession(cleanSession)
        if request.code.trim.isEmpty then throw NotifyFailure("invalid_notify", "code must not be blank")
        if request.code.getBytes(UTF_8).length > NotifyTriggerManager.maxCodeBytes then
          throw NotifyFailure("notify_limit", "code exceeds 1 MiB")
        parsePositiveDurationMs("every", everyText)
        parsePositiveDurationMs("cpu", cpuText)
        parsePositiveDurationMs("scriptTimeout", scriptTimeoutText)
        timeoutText.foreach(parsePositiveDurationMs("timeout", _))
        NotifyTriggerManager.parseNonNegativeDurationMs("delay", delayText)
      }
      _ <- graaljs.validateResources(resMap, Some("Notify trigger")).adaptError {
        case e: groot.core.graaljs.InvalidGraalTask => NotifyFailure("invalid_notify", e.getMessage)
      }
      firstRunAt = Option.when(delayMs > 0L)(now.plusMillis(delayMs).toString)
      expiresAt = timeoutText.map(t => now.plusMillis(parsePositiveDurationMs("timeout", t)).toString)
      draft = StoredTrigger(
        id = NotifyTriggerManager.triggerId(),
        sessionId = cleanSession,
        cwd = cleanCwd,
        code = request.code,
        every = everyText,
        delay = delayText,
        once = once,
        cpu = cpuText,
        scriptTimeout = scriptTimeoutText,
        resource = resMap,
        createdAt = now.toString,
        firstRunAt = firstRunAt,
        expiresAt = expiresAt,
        status = "active"
      )
      stored <- scheduler.mutate() {
        for
          latestCfg <- config
          active <- store.active
          _ <- IO.raiseWhen(active.size >= latestCfg.maxActiveTriggers)(
            NotifyFailure("notify_busy", s"Too many active notify triggers (limit ${latestCfg.maxActiveTriggers})")
          )
          saved <- store.insert(draft)
        yield saved
      }
    yield NotifyTriggerManager.toPublic(stored, running = false, now = now)

  /** Thin wrapper over notify.when: sleeps `delay` until target time, then returns `message` once. */
  def at(sessionId: String, request: NotifyAtRequest): IO[NotifyTrigger] =
    for
      now <- IO.realTimeInstant
      targetInstant <- IO(NotifyTriggerManager.parseAtTime(request.at, now))
      _ <- IO {
        if request.message.trim.isEmpty then throw NotifyFailure("invalid_notify", "message must not be blank")
        if request.message.getBytes(UTF_8).length > 65536 then
          throw NotifyFailure("notify_limit", "message is limited to 64 KiB UTF-8")
      }
      delayMs = math.max(0L, JDuration.between(now, targetInstant).toMillis)
      trigger <- when(
        sessionId = sessionId,
        cwd = None,
        request = NotifyWhenRequest(
          code = s"return ${Json.fromString(request.message).noSpaces};",
          delay = Some(s"${delayMs}ms"),
          once = Some(true)
        )
      )
    yield trigger

  def list(activeOnly: Boolean = false): IO[List[NotifyTrigger]] =
    for
      now <- IO.realTimeInstant
      runningIds <- scheduler.runningIds
      entries <- if activeOnly then store.active else store.listAll()
    yield entries.map(t => NotifyTriggerManager.toPublic(t, running = runningIds.contains(t.id), now = now))

  def cancel(id: String): IO[NotifyTrigger] =
    for
      now <- IO.realTimeInstant
      updated <- scheduler.mutate(List(id)) {
        store.get(id).flatMap {
          case None => IO.raiseError(NotifyFailure("notify_not_found", s"No notify trigger named $id"))
          case Some(existing) if existing.status != "active" => IO.pure(existing)
          case Some(_) =>
            store.update(id)(_.copy(status = "cancelled")).flatMap(IO.fromOption(_)(NotifyFailure("notify_not_found", s"No notify trigger named $id")))
        }
      }
      refreshed <- store.get(id).map(_.getOrElse(updated))
    yield NotifyTriggerManager.toPublic(refreshed, running = false, now = now)

  private def parsePositiveDurationMs(name: String, text: String): Long =
    try GraalValidation.durationMs(name, text)
    catch case e: Exception => throw NotifyFailure("invalid_notify", e.getMessage)

object NotifyTriggerManager:
  val KeyPrefix = "notify:trigger:"
  val defaultEvery = "15s"
  val defaultDelay = "0ms"
  val defaultCpu = "2s"
  val defaultScriptTimeout = "30s"
  val defaultDeliveryRetry: RetryPolicy = RetryPolicy(maxRetries = 3, delay = "500ms", backoff = 2, maxDelay = "5s")
  val maxCodeBytes: Int = 1024 * 1024
  val maxActiveTriggers = 256
  private val maxTerminalHistory = 200

  private val nonNegativeDuration = "^(\\d+)(ms|s|m|h|d)$".r
  private val durationUnits = Map("ms" -> 1L, "s" -> 1000L, "m" -> 60000L, "h" -> 3600000L, "d" -> 86400000L)
  private val relativeDuration = "^\\+(\\d+)(ms|s|m|h|d)$".r

  def triggerId(): String = s"ntf_${UUID.randomUUID().toString.replace("-", "")}"

  private[notify] final class TriggerStore(kv: KvService, mutex: Mutex[IO], seqRef: Ref[IO, Long]):
    private val model = JsonModel[StoredTrigger]
    private def key(id: String): String = s"$KeyPrefix$id"
    private def decode(raw: String): StoredTrigger =
      parse(raw).flatMap(model.decoder.decodeJson).fold(throw _, identity)

    private def put(t: StoredTrigger): IO[Unit] =
      kv.putJson(key(t.id), t).adaptError {
        case e: KvLimit => NotifyFailure("notify_limit", e.getMessage)
      }

    private def allSorted: IO[Vector[StoredTrigger]] =
      kv.list(KeyPrefix).map { entries =>
        entries.valuesIterator.map(decode).toVector.sortBy(t => (t.seq, t.createdAt, t.id))
      }

    def insert(trigger: StoredTrigger): IO[StoredTrigger] = mutex.lock.surround {
      for
        seq <- seqRef.modify(s => (s + 1L, s + 1L))
        withSeq = trigger.copy(seq = seq)
        _ <- put(withSeq)
        all <- allSorted
        terminals = all.filter(_.status != "active")
        _ <- if terminals.size > maxTerminalHistory then
          terminals.take(terminals.size - maxTerminalHistory).traverse_(old => kv.clear(key(old.id)))
        else IO.unit
      yield withSeq
    }

    def update(id: String)(f: StoredTrigger => StoredTrigger): IO[Option[StoredTrigger]] = mutex.lock.surround {
      kv.decodeJson[StoredTrigger](key(id)).flatMap {
        case Some(Right(current)) =>
          val next = f(current)
          put(next).as(Some(next))
        case Some(Left(err)) =>
          IO.raiseError(NotifyFailure("invalid_notify", s"Corrupt trigger $id: $err"))
        case None =>
          IO.pure(None)
      }
    }

    def get(id: String): IO[Option[StoredTrigger]] =
      kv.decodeJson[StoredTrigger](key(id)).flatMap {
        case Some(Right(t))  => IO.pure(Some(t))
        case Some(Left(err)) => IO.raiseError(NotifyFailure("invalid_notify", s"Corrupt trigger $id: $err"))
        case None            => IO.pure(None)
      }

    def state(id: String): IO[JobState] = get(id).map(_.fold(JobState())(_.state))
    def writeState(id: String, state: JobState): IO[Unit] = update(id)(_.copy(state = state)).void
    def clearInFlightState(id: String): IO[Unit] =
      update(id)(t => t.copy(state = t.state.copy(inFlight = false, nextRetryAt = None))).void

    def active: IO[List[StoredTrigger]] =
      allSorted.map(_.filter(_.status == "active").toList)

    def listAll(limit: Int = 200): IO[List[StoredTrigger]] =
      allSorted.map(_.takeRight(limit).toList)

  private object TriggerStore:
    def create(kv: KvService): IO[TriggerStore] =
      for
        mutex <- Mutex[IO]
        existing <- kv.list(KeyPrefix)
        maxSeq <- IO {
          val model = JsonModel[StoredTrigger]
          existing.valuesIterator.zipWithIndex.foldLeft(0L) { case (acc, (raw, idx)) =>
            val s = parse(raw).flatMap(model.decoder.decodeJson).map(_.seq).getOrElse(0L)
            math.max(acc, math.max(s, idx.toLong + 1L))
          }
        }
        seqRef <- Ref.of[IO, Long](maxSeq)
      yield new TriggerStore(kv, mutex, seqRef)

  private def definitionHash(t: StoredTrigger): String =
    val resText = t.resource.toVector.sortBy(_._1).map((k, v) => s"$k=$v").mkString(",")
    val key = s"${t.id}|${t.sessionId}|${t.every}|${t.delay}|${t.once}|${t.cpu}|${t.scriptTimeout}|$resText|${t.code}"
    HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(key.getBytes(UTF_8)))

  private def toScheduledItem(t: StoredTrigger, retry: RetryPolicy = defaultDeliveryRetry): ScheduledItem =
    val ctx = Map("sessionId" -> t.sessionId) ++ t.cwd.map("cwd" -> _)
    ScheduledItem(
      everyMs = ScheduleValidation.durationMs(t.every),
      cpu = t.cpu,
      timeout = t.scriptTimeout,
      retry = retry,
      resource = t.resource,
      enabled = t.status == "active",
      firstRunAt = t.firstRunAt.map(Instant.parse),
      expiresAt = t.expiresAt.map(Instant.parse),
      context = ctx,
      definitionHash = definitionHash(t)
    )

  private def toPublic(t: StoredTrigger, running: Boolean, now: Instant): NotifyTrigger =
    val everyMs = ScheduleValidation.durationMs(t.every)
    val next =
      if t.status != "active" || running || t.state.inFlight then None
      else
        val computed = ScheduleValidation.nextRun(everyMs, t.firstRunAt.map(Instant.parse), t.state)
        Some(computed.getOrElse(now).toString)
    NotifyTrigger(
      id = t.id,
      sessionId = t.sessionId,
      cwd = t.cwd,
      code = t.code,
      every = t.every,
      delay = t.delay,
      once = t.once,
      cpu = t.cpu,
      scriptTimeout = t.scriptTimeout,
      resource = t.resource,
      createdAt = t.createdAt,
      expiresAt = t.expiresAt,
      nextRunAt = next,
      lastRunAt = t.state.lastRunAt,
      lastFinishedAt = t.state.lastFinishedAt,
      lastTriggeredAt = t.lastTriggeredAt,
      lastTaskId = t.state.lastTaskId,
      lastError = t.state.lastError,
      attempt = t.state.attempt,
      checkCount = t.checkCount,
      triggerCount = t.triggerCount,
      status = t.status
    )

  private final class NotifyBackend(
      store: TriggerStore,
      notifyService: NotifyService,
      config: IO[NotifyConfig]
  ) extends ScheduleBackend:
    def snapshot: IO[Map[String, ScheduledItem]] =
      (store.active, config).tupled.map { (list, cfg) =>
        list.map(t => t.id -> toScheduledItem(t, cfg.deliveryRetry)).toMap
      }

    def state(name: String): IO[JobState] = store.state(name)
    def writeState(name: String, state: JobState): IO[Unit] = store.writeState(name, state)
    def removeState(name: String): IO[Unit] = store.clearInFlightState(name)

    def loadSource(name: String, item: ScheduledItem): IO[Source] =
      store.get(name).flatMap {
        case None => IO.raiseError(NotifyFailure("notify_not_found", s"Trigger $name disappeared"))
        case Some(t) =>
          IO(JavaScript.source(t.code, name = s"$name.js", cached = false))
      }

    override def onSucceeded(name: String, item: ScheduledItem, task: GraalTask, result: Option[Json], finishedAt: Instant): IO[Option[TaskError]] =
      store.get(name).flatMap {
        case Some(current) if current.status == "active" =>
          result.flatMap(_.asString).filter(_.trim.nonEmpty) match
            case None =>
              store.update(name)(t => t.copy(checkCount = t.checkCount + 1)).as(None)
            case Some(message) =>
              notifyService.send(NotifyRequest(current.sessionId, message)).attempt.flatMap {
                case Right(_) =>
                  store.update(name) { t =>
                    t.copy(
                      status = if t.once then "triggered" else "active",
                      lastTriggeredAt = Some(finishedAt.toString),
                      checkCount = t.checkCount + 1,
                      triggerCount = t.triggerCount + 1
                    )
                  }.as(None)
                case Left(err: NotifyFailure) =>
                  store.update(name)(t => t.copy(checkCount = t.checkCount + 1))
                    .as(Some(TaskError(err.code, err.getMessage)))
                case Left(err) =>
                  store.update(name)(t => t.copy(checkCount = t.checkCount + 1))
                    .as(Some(TaskError("delivery_error", Option(err.getMessage).getOrElse(err.toString))))
              }
        case _ => IO.pure(None)
      }

    override def onExpired(name: String, now: Instant): IO[Unit] =
      store.update(name)(t => if t.status == "active" then t.copy(status = "expired") else t).void

  private[notify] def parseNonNegativeDurationMs(name: String, text: String): Long = text match
    case "0" => 0L
    case nonNegativeDuration(value, unit) =>
      val millis = BigInt(value) * durationUnits(unit)
      if millis < 0 || millis > Long.MaxValue / 1000000L then
        throw NotifyFailure("invalid_notify", s"$name must be non-negative and fit in a nanosecond duration")
      millis.toLong
    case _ => throw NotifyFailure("invalid_notify", s"$name must be 0 or an integer followed by ms, s, m, h or d")

  private[notify] def parseAtTime(raw: String, now: Instant): Instant =
    val text = raw.trim
    if text.isEmpty then throw NotifyFailure("invalid_notify", "at must not be blank")
    text match
      case relativeDuration(amount, unit) =>
        val ms = parseNonNegativeDurationMs("at", s"$amount$unit")
        now.plusMillis(ms)
      case _ =>
        scala.util.Try(Instant.parse(text))
          .orElse(scala.util.Try(OffsetDateTime.parse(text).toInstant))
          .orElse(scala.util.Try(ZonedDateTime.parse(text).toInstant))
          .getOrElse(throw NotifyFailure("invalid_notify", s"Invalid 'at' time '$raw': use ISO-8601 timestamp (e.g. 2026-11-22T20:00:00+08:00) or relative duration (e.g. +10m)"))

  def resource(
      notifyService: NotifyService,
      graaljs: GraalManager,
      home: Path = groot.core.config.ApplicationConfig.defaultHome,
      startLoop: Boolean = true,
      config: IO[NotifyConfig] = IO.pure(NotifyConfig()),
      kv: Option[KvService] = None
  ): Resource[IO, NotifyTriggerManager] =
    val kvStore = kv.getOrElse(KvService.forHome(home))
    for
      store <- Resource.eval(TriggerStore.create(kvStore))
      backend = new NotifyBackend(store, notifyService, config)
      scheduler <- Scheduler.withBackend(graaljs, backend, startLoop = startLoop)
    yield new NotifyTriggerManager(store, notifyService, graaljs, scheduler, config)
