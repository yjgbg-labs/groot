package groot.gamepad

import cats.effect.{IO, Resource}
import cats.effect.std.{Dispatcher, Mutex, Supervisor}
import cats.syntax.all.*
import framework.model.JsonModel
import framework.validation.Contracts
import groot.graaljs.{GraalManager, InvalidGraalTask, JavaScript, TaskError}
import groot.kv.KvService
import io.circe.Json
import io.circe.parser.parse
import java.io.InputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardOpenOption}
import java.security.MessageDigest
import java.util.{Locale, UUID}
import java.util.concurrent.{ConcurrentHashMap, Executors, ScheduledExecutorService, ScheduledFuture, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong, AtomicReference}
import org.graalvm.polyglot.Source
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

private[gamepad] trait EvdevStreamOpener:
  def openReadOnly(path: Path): InputStream

private[gamepad] object EvdevStreamOpener:
  /** Opens `/dev/input/eventX` strictly with `O_RDONLY` (never `EVIOCGRAB`), so games receive 100% of events untouched. */
  object System extends EvdevStreamOpener:
    override def openReadOnly(path: Path): InputStream =
      Files.newInputStream(path, StandardOpenOption.READ)

final class GamepadService private (
    kv: KvService,
    graaljs: GraalManager,
    config: IO[GamepadConfig],
    mutex: Mutex[IO],
    supervisor: Supervisor[IO],
    dispatcher: Dispatcher[IO],
    scheduler: ScheduledExecutorService,
    opener: EvdevStreamOpener
):
  import GamepadService.*

  private final class BindingRuntime(
      val stored: StoredGamepadBinding,
      val source: Source,
      val inFlight: AtomicInteger = new AtomicInteger(0),
      val triggered: AtomicLong = new AtomicLong(0L),
      val succeeded: AtomicLong = new AtomicLong(0L),
      val failed: AtomicLong = new AtomicLong(0L),
      val lastError: AtomicReference[Option[TaskError]] = new AtomicReference(None),
      val lastTriggeredAt: AtomicReference[Option[String]] = new AtomicReference(None)
  ):
    def toSummary: GamepadBindingSummary = GamepadBindingSummary(
      name = stored.name,
      trigger = stored.triggerDisplay,
      buttons = stored.buttons,
      lifecycle = stored.lifecycle,
      holdMs = stored.holdMs,
      cooldownMs = stored.cooldownMs,
      cpu = stored.cpu,
      timeout = stored.timeout,
      resource = stored.resource,
      enabled = stored.enabled,
      description = stored.description,
      inFlight = inFlight.get(),
      triggered = triggered.get(),
      succeeded = succeeded.get(),
      failed = failed.get(),
      lastError = lastError.get(),
      lastTriggeredAt = lastTriggeredAt.get(),
      createdAt = stored.createdAt,
      updatedAt = stored.updatedAt
    )

    def toInfo: GamepadBindingInfo = GamepadBindingInfo(
      name = stored.name,
      trigger = stored.triggerDisplay,
      buttons = stored.buttons,
      lifecycle = stored.lifecycle,
      holdMs = stored.holdMs,
      cooldownMs = stored.cooldownMs,
      code = stored.code,
      cpu = stored.cpu,
      timeout = stored.timeout,
      resource = stored.resource,
      enabled = stored.enabled,
      description = stored.description,
      inFlight = inFlight.get(),
      triggered = triggered.get(),
      succeeded = succeeded.get(),
      failed = failed.get(),
      lastError = lastError.get(),
      lastTriggeredAt = lastTriggeredAt.get(),
      createdAt = stored.createdAt,
      updatedAt = stored.updatedAt
    )

  private final class OpenDevice(
      val eventName: String,
      val path: Path,
      val name: String,
      val stream: InputStream,
      val closed: AtomicBoolean = new AtomicBoolean(false)
  ):
    @volatile var cancelPump: () => Unit = () => ()

    def close(): Unit =
      if closed.compareAndSet(false, true) then
        try stream.close() catch case _: Throwable => ()
        try cancelPump() catch case _: Throwable => ()

  private val closed = new AtomicBoolean(false)
  private val scanLock = new Object()
  private val openDevices = new ConcurrentHashMap[String, OpenDevice]()

  @volatile private var bindings = Map.empty[String, BindingRuntime]
  @volatile private var bindingsByTrigger = Map.empty[String, BindingRuntime]
  @volatile private var initialScanDone = false
  @volatile private var dockedIdle = false
  @volatile private var lastLifecycleAtMs = Map.empty[String, Long]
  @volatile private var pollFuture: Option[ScheduledFuture[?]] = None
  @volatile private var dockProbeFutures = Vector.empty[ScheduledFuture[?]]

  private val holdTimer = new HoldTimerScheduler:
    override def schedule(delayMs: Long)(task: => Unit): () => Unit =
      val fut = scheduler.schedule(
        new Runnable {
          override def run(): Unit =
            if !closed.get() then task
        },
        delayMs.max(1L),
        TimeUnit.MILLISECONDS
      )
      () => { val _ = fut.cancel(false) }

  private[gamepad] val chordEngine = new GamepadChordEngine(
    timer = holdTimer,
    onFire = (fired, devName, devPath) => dispatchChordTrigger(fired, devName, devPath)
  )

  private def serial[A](op: => IO[A]): IO[A] =
    mutex.lock.surround(IO.uncancelable(_ => IO.defer(op)))

  private def rebuildIndexes(): Unit =
    val enabledList = bindings.values.filter(_.stored.enabled).toVector
    bindingsByTrigger = enabledList.map(rt => rt.stored.triggerKey -> rt).toMap
    val chordSpecs = enabledList.flatMap { rt =>
      rt.stored.buttons.map { btns =>
        ChordSpec(
          name = rt.stored.name,
          buttons = btns.toSet,
          orderedButtons = btns,
          holdMs = rt.stored.holdMs,
          cooldownMs = rt.stored.cooldownMs
        )
      }
    }
    chordEngine.setBindings(chordSpecs)

  private def initialize: IO[Unit] =
    for
      _ <- loadFromKv
      cfg <- config
      _ <-
        if !cfg.enabled then IO.unit
        else
          IO.blocking {
            scanDevicesOnce(cfg)
            initialScanDone = true
            val pollMs = Contracts.parseDuration(cfg.pollInterval).toMillis.max(50L)
            val fut = scheduler.scheduleWithFixedDelay(
              new Runnable {
                override def run(): Unit =
                  if !closed.get() then
                    try
                      val latestCfg = dispatcher.unsafeRunSync(config)
                      if latestCfg.enabled then scanDevicesOnce(latestCfg)
                    catch case _: Throwable => ()
              },
              pollMs,
              pollMs,
              TimeUnit.MILLISECONDS
            )
            pollFuture = Some(fut)
          }
    yield ()

  private def shutdownAll: IO[Unit] =
    IO.blocking {
      closed.set(true)
      pollFuture.foreach(_.cancel(false))
      cancelDockProbes()
      openDevices.values().iterator().asScala.foreach(_.close())
      openDevices.clear()
      chordEngine.resetInputs()
    }

  private def loadFromKv: IO[Unit] = serial {
    kv.list(KvPrefix).flatMap { rawEntries =>
      val parsed = rawEntries.values.toList.flatMap { raw =>
        parse(raw).flatMap(JsonModel[StoredGamepadBinding].decoder.decodeJson).toOption
      }
      parsed.traverse_ { stored =>
        IO(compileSource(stored.name, stored.code)).map { src =>
          bindings += stored.name -> new BindingRuntime(stored, src)
        }
      } *> IO(rebuildIndexes())
    }
  }

  def status: IO[GamepadStatus] =
    config.map { cfg =>
      val devs = openDevices
        .values()
        .iterator()
        .asScala
        .toVector
        .sortBy(_.eventName)
        .map(d => GamepadDeviceInfo(d.eventName, d.path.toString, d.name))
      val allBindings = bindings.values.toVector
      val usbDocked = isDockedChargerIdlePresent(Path.of(cfg.sysUsbDir.trim))
      GamepadStatus(
        enabled = cfg.enabled,
        connected = devs.nonEmpty,
        dockedIdle = dockedIdle || usbDocked,
        devices = devs,
        pressedButtons = chordEngine.pressedSnapshot,
        activeBindings = allBindings.count(_.stored.enabled),
        totalBindings = allBindings.size
      )
    }

  def add(
      name: String,
      enabled: Boolean,
      description: Option[String],
      req: GamepadAddRequest
  ): IO[GamepadBindingInfo] =
    for
      cleanName <- IO(validateName(name))
      _ <- IO.raiseWhen(req.buttons.isDefined == req.lifecycle.isDefined)(
        GamepadFailure("invalid_gamepad", "Specify exactly one of 'buttons' (button/chord) or 'lifecycle' (connect/dock/disconnect)")
      )
      _ <- IO.raiseWhen(req.lifecycle.isDefined && req.holdMs > 0)(
        GamepadFailure("invalid_gamepad", "holdMs must be 0 when binding a lifecycle trigger")
      )
      _ <- IO.raiseWhen(req.holdMs > 0 && req.holdMs < 100)(
        GamepadFailure("invalid_gamepad", "holdMs must be 0 (short press) or 100..15000 milliseconds")
      )
      normalizedButtons <- req.buttons.traverse { raw =>
        IO.fromEither(GamepadButton.normalizeSet(raw).left.map(GamepadFailure("invalid_gamepad", _)))
      }
      cfg <- config
      cpu = req.cpu.getOrElse(cfg.defaultCpu)
      timeout = req.timeout.getOrElse(cfg.defaultTimeout)
      cooldownMs = req.cooldownMs.getOrElse(cfg.defaultCooldownMs)
      resource = req.resource.getOrElse(Map.empty)
      _ <- graaljs.validateResources(resource, Some(s"gamepad:$cleanName")).adaptError {
        case e: InvalidGraalTask => GamepadFailure("invalid_gamepad", e.getMessage)
      }
      _ <- IO.raiseWhen(req.code.getBytes(UTF_8).length > JavaScript.maxSourceBytes)(
        GamepadFailure("gamepad_limit", "Gamepad JavaScript source exceeds 1 MiB")
      )
      src <- IO(compileSource(cleanName, req.code))
      info <- serial {
        val candidateProbe = StoredGamepadBinding(
          name = cleanName,
          buttons = normalizedButtons,
          lifecycle = req.lifecycle,
          holdMs = req.holdMs,
          cooldownMs = cooldownMs,
          code = req.code,
          cpu = cpu,
          timeout = timeout,
          resource = resource,
          enabled = enabled,
          description = description.map(_.trim).filter(_.nonEmpty),
          createdAt = "",
          updatedAt = ""
        )
        val wantedKey = candidateProbe.triggerKey
        val conflictOpt = bindings.values.find(rt => rt.stored.name != cleanName && rt.stored.triggerKey == wantedKey)
        conflictOpt match
          case Some(other) =>
            IO.raiseError(
              GamepadFailure(
                "trigger_conflict",
                s"Trigger '${candidateProbe.triggerDisplay}' is already bound to '${other.stored.name}'"
              )
            )
          case None =>
            val existing = bindings.get(cleanName)
            for
              now <- IO.realTimeInstant.map(_.toString)
              stored = candidateProbe.copy(
                createdAt = existing.map(_.stored.createdAt).getOrElse(now),
                updatedAt = now
              )
              _ <- kv.putJson(kvKey(cleanName), stored)
              rt = new BindingRuntime(stored, src)
              _ <- IO {
                bindings += cleanName -> rt
                rebuildIndexes()
              }
            yield rt.toInfo
      }
    yield info

  def list: IO[Vector[GamepadBindingSummary]] = serial {
    IO(bindings.values.toVector.map(_.toSummary).sortBy(_.name))
  }

  def get(name: String): IO[GamepadBindingInfo] = serial {
    val clean = name.trim
    bindings.get(clean) match
      case Some(rt) => IO.pure(rt.toInfo)
      case None     => IO.raiseError(GamepadFailure("gamepad_not_found", s"No gamepad binding named '$clean'"))
  }

  def remove(name: String): IO[Unit] = serial {
    val clean = name.trim
    bindings.get(clean) match
      case None => IO.raiseError(GamepadFailure("gamepad_not_found", s"No gamepad binding named '$clean'"))
      case Some(_) =>
        kv.clear(kvKey(clean)).void *> IO {
          bindings -= clean
          rebuildIndexes()
        }
  }

  // ==================== Evdev Scanning & Non-Grabbing Pump ====================

  private def cancelDockProbes(): Unit =
    dockProbeFutures.foreach(_.cancel(false))
    dockProbeFutures = Vector.empty

  private[gamepad] def scanDevicesOnce(cfg: GamepadConfig): Unit = scanLock.synchronized {
    if closed.get() then return
    val inputRoot = Path.of(cfg.inputDir.trim)
    val sysClassRoot = Path.of(cfg.sysClassInputDir.trim)
    val sysUsbRoot = Path.of(cfg.sysUsbDir.trim)
    if !Files.isDirectory(inputRoot) then return

    val entries =
      try
        Using.resource(Files.list(inputRoot)) { s =>
          s.iterator()
            .asScala
            .map(_.getFileName.toString)
            .filter(_.matches("^event[0-9]+$"))
            .toVector
            .sorted
        }
      catch case _: Throwable => Vector.empty

    val presentSet = entries.toSet
    var removedLast: Option[(String, String)] = None

    openDevices.keys().asScala.toVector.foreach { evName =>
      if !presentSet.contains(evName) then
        val removed = openDevices.remove(evName)
        if removed != null then
          removed.close()
          removedLast = Some((removed.name, removed.path.toString))
    }

    var newlyAdded: Option[OpenDevice] = None
    entries.foreach { evName =>
      if !openDevices.containsKey(evName) then
        inspectJoystickEventNode(inputRoot, sysClassRoot, evName).foreach { (devPath, devName) =>
          try
            val stream = opener.openReadOnly(devPath)
            val openDev = new OpenDevice(evName, devPath, devName, stream)
            openDevices.put(evName, openDev)
            startDevicePump(openDev, sysUsbRoot)
            newlyAdded = Some(openDev)
          catch
            case _: Throwable =>
              // udev 0660 root:plugdev permissions may still be settling; next scan will pick it up
              ()
        }
    }

    newlyAdded match
      case Some(added) =>
        cancelDockProbes()
        dockedIdle = false
        if initialScanDone then
          dispatchLifecycleTrigger(GamepadLifecycleTrigger.connect, added.name, added.path.toString, docked = false)
      case None =>
        removedLast.foreach { (lastName, lastPath) =>
          if openDevices.isEmpty then
            handleAllDisconnected(lastName, lastPath, sysUsbRoot)
        }
  }

  private def startDevicePump(dev: OpenDevice, sysUsbRoot: Path): Unit =
    val (_, cancel) = dispatcher.unsafeToFutureCancelable(
      IO.interruptible {
        val buf = new Array[Byte](24 * 16)
        var pendingBytes = 0
        try
          var n = dev.stream.read(buf, pendingBytes, buf.length - pendingBytes)
          while n >= 0 && !dev.closed.get() && !closed.get() do
            val total = pendingBytes + n
            val fullFramesBytes = (total / 24) * 24
            if fullFramesBytes > 0 then
              chordEngine.feedEvdevBytes(buf, fullFramesBytes, System.currentTimeMillis(), dev.name, dev.path.toString)
            val rem = total - fullFramesBytes
            if rem > 0 then
              System.arraycopy(buf, fullFramesBytes, buf, 0, rem)
            pendingBytes = rem
            n = dev.stream.read(buf, pendingBytes, buf.length - pendingBytes)
        catch case _: Throwable => ()
        finally
          dev.close()
          val wasRemoved = openDevices.remove(dev.eventName, dev)
          if wasRemoved && !closed.get() && openDevices.isEmpty then
            scanLock.synchronized {
              if openDevices.isEmpty then
                handleAllDisconnected(dev.name, dev.path.toString, sysUsbRoot)
            }
      }
    )
    dev.cancelPump = () => { val _ = cancel() }

  private def handleAllDisconnected(lastName: String, lastPath: String, sysUsbRoot: Path): Unit =
    chordEngine.resetInputs()
    if initialScanDone && !closed.get() then
      cancelDockProbes()
      // Immediate check first (in case charging dock IDLE state is already visible in sysfs)
      if isDockedChargerIdlePresent(sysUsbRoot) then
        dockedIdle = true
        dispatchLifecycleTrigger(GamepadLifecycleTrigger.dock, lastName, lastPath, docked = true)
      else
        val fired = new AtomicBoolean(false)
        val delays = Vector(300L, 700L, 1200L)
        dockProbeFutures = delays.zipWithIndex.map { (delayMs, idx) =>
          scheduler.schedule(
            new Runnable {
              override def run(): Unit =
                if !closed.get() && !fired.get() && openDevices.isEmpty then
                  if isDockedChargerIdlePresent(sysUsbRoot) then
                    if fired.compareAndSet(false, true) then
                      dockedIdle = true
                      cancelDockProbes()
                      dispatchLifecycleTrigger(GamepadLifecycleTrigger.dock, lastName, lastPath, docked = true)
                  else if idx == delays.size - 1 then
                    if fired.compareAndSet(false, true) then
                      dispatchLifecycleTrigger(GamepadLifecycleTrigger.disconnect, lastName, lastPath, docked = false)
            },
            delayMs,
            TimeUnit.MILLISECONDS
          )
        }

  // ==================== GraalJS Dispatch ====================

  private def dispatchChordTrigger(fired: FiredChord, devName: String, devPath: String): Unit =
    bindings.get(fired.name).filter(_.stored.enabled).foreach { rt =>
      val eventJson = Json.obj(
        "id" -> Json.fromString(eventId()),
        "binding" -> Json.fromString(rt.stored.name),
        "ts" -> Json.fromLong(System.currentTimeMillis()),
        "trigger" -> Json.fromString(rt.stored.triggerDisplay),
        "buttons" -> Json.fromValues(fired.buttons.map(b => Json.fromString(b.toString))),
        "lifecycle" -> Json.Null,
        "holdMs" -> Json.fromInt(fired.holdMs),
        "deviceName" -> Json.fromString(devName),
        "devicePath" -> Json.fromString(devPath),
        "docked" -> Json.False
      )
      submitRuntime(rt, eventJson)
    }

  private def dispatchLifecycleTrigger(
      kind: GamepadLifecycleTrigger,
      devName: String,
      devPath: String,
      docked: Boolean
  ): Unit =
    val key = s"lifecycle:${kind.toString}"
    bindingsByTrigger.get(key).filter(_.stored.enabled).foreach { rt =>
      val nowMs = System.currentTimeMillis()
      val allowed = scanLock.synchronized {
        val ok = lastLifecycleAtMs.get(rt.stored.name).forall(prev => nowMs - prev >= rt.stored.cooldownMs.toLong)
        if ok then lastLifecycleAtMs = lastLifecycleAtMs.updated(rt.stored.name, nowMs)
        ok
      }
      if allowed then
        val eventJson = Json.obj(
          "id" -> Json.fromString(eventId()),
          "binding" -> Json.fromString(rt.stored.name),
          "ts" -> Json.fromLong(nowMs),
          "trigger" -> Json.fromString(rt.stored.triggerDisplay),
          "buttons" -> Json.arr(),
          "lifecycle" -> Json.fromString(kind.toString),
          "holdMs" -> Json.fromInt(0),
          "deviceName" -> Json.fromString(devName),
          "devicePath" -> Json.fromString(devPath),
          "docked" -> Json.fromBoolean(docked)
        )
        submitRuntime(rt, eventJson)
    }

  private def submitRuntime(rt: BindingRuntime, eventJson: Json): Unit =
    if !closed.get() then
      val evId = eventJson.hcursor.get[String]("id").getOrElse(eventId())
      dispatcher.unsafeRunAndForget(
        for
          now <- IO.realTimeInstant
          _ <- IO {
            rt.inFlight.incrementAndGet()
            rt.triggered.incrementAndGet()
            rt.lastTriggeredAt.set(Some(now.toString))
          }
          _ <- supervisor
            .supervise(
              executeHandler(rt, evId, eventJson)
                .guarantee(IO(rt.inFlight.decrementAndGet()).void)
            )
            .onError(_ => IO(rt.inFlight.decrementAndGet()).void)
        yield ()
      )

  private def executeHandler(rt: BindingRuntime, evId: String, eventJson: Json): IO[Unit] =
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
          val err = res.error.getOrElse(TaskError("gamepad_error", s"Task ${task.id} ended in state '${res.state}'"))
          rt.lastError.set(Some(err))
          scribe.warn(s"Gamepad binding '${rt.stored.name}' failed for $evId: ${err.code}: ${err.message}")
      }
    yield ()

    run.handleErrorWith { case NonFatal(err) =>
      IO {
        rt.failed.incrementAndGet()
        val taskErr = TaskError("gamepad_error", Option(err.getMessage).getOrElse(err.toString).take(4096))
        rt.lastError.set(Some(taskErr))
        scribe.error(s"Gamepad binding '${rt.stored.name}' crashed for $evId", err)
      }
    }

object GamepadService:
  private val KvPrefix = "gamepad:def:"
  private val NamePattern = "^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$".r

  private def kvKey(name: String): String = s"$KvPrefix$name"
  private def eventId(): String = "gpd_" + UUID.randomUUID().toString.replace("-", "")

  private def validateName(raw: String): String =
    val clean = Option(raw).map(_.trim).getOrElse("")
    if !NamePattern.matches(clean) then
      throw GamepadFailure("invalid_gamepad", s"Invalid gamepad binding name '$raw': must match ${NamePattern.regex}")
    clean

  private def compileSource(name: String, code: String): Source =
    val digest = MessageDigest
      .getInstance("SHA-256")
      .digest(code.getBytes(UTF_8))
      .take(8)
      .map("%02x".format(_))
      .mkString
    JavaScript.functionSource(
      text = code,
      params = List("event"),
      name = s"gamepad-$name-$digest.graal.js",
      cached = true
    )

  private[gamepad] def inspectJoystickEventNode(
      inputRoot: Path,
      sysClassInputRoot: Path,
      eventName: String
  ): Option[(Path, String)] =
    if !eventName.matches("^event[0-9]+$") then None
    else
      val devPath = inputRoot.resolve(eventName)
      val sysBase = sysClassInputRoot.resolve(eventName).resolve("device")
      if !Files.exists(devPath) || !Files.isDirectory(sysBase) then None
      else
        try
          val namePath = sysBase.resolve("name")
          val name = if Files.isReadable(namePath) then Files.readString(namePath, UTF_8).trim else eventName
          val lower = name.toLowerCase(Locale.ROOT)
          val excluded =
            lower.contains("idle") ||
              lower.contains("hd-audio") ||
              lower.contains("power button") ||
              lower.contains("sleep button") ||
              lower.contains("video bus") ||
              lower.contains("keyboard") ||
              lower.contains("mouse")
          if excluded then None
          else
            val hasJsSibling = Using.resource(Files.list(sysBase)) { s =>
              s.iterator().asScala.exists(_.getFileName.toString.matches("^js[0-9]+$"))
            }
            val isKnownPad =
              hasJsSibling ||
                lower.contains("8bitdo") ||
                lower.contains("controller") ||
                lower.contains("gamepad") ||
                lower.contains("joystick") ||
                lower.contains("xbox") ||
                lower.contains("dualsense") ||
                lower.contains("dualshock")
            Option.when(isKnownPad)((devPath, name))
        catch case _: Throwable => None

  /** Detects 8BitDo Ultimate charging dock receiver in docked IDLE state (`2dc8:3109` or `2dc8` + `product == "IDLE"`). */
  private[gamepad] def isDockedChargerIdlePresent(sysUsbRoot: Path): Boolean =
    if !Files.isDirectory(sysUsbRoot) then false
    else
      try
        Using.resource(Files.list(sysUsbRoot)) { s =>
          s.iterator().asScala.exists { dir =>
            val vPath = dir.resolve("idVendor")
            val pPath = dir.resolve("idProduct")
            if Files.isReadable(vPath) && Files.isReadable(pPath) then
              val vendor = Files.readString(vPath, UTF_8).trim.toLowerCase(Locale.ROOT)
              val product = Files.readString(pPath, UTF_8).trim.toLowerCase(Locale.ROOT)
              if vendor == "2dc8" && product == "3109" then true
              else if vendor == "2dc8" then
                val prodNamePath = dir.resolve("product")
                Files.isReadable(prodNamePath) && Files.readString(prodNamePath, UTF_8).trim.equalsIgnoreCase("IDLE")
              else false
            else false
          }
        }
      catch case _: Throwable => false

  def resource(
      kv: KvService,
      graaljs: GraalManager,
      config: IO[GamepadConfig] = IO.pure(GamepadConfig()),
      opener: EvdevStreamOpener = EvdevStreamOpener.System
  ): Resource[IO, GamepadService] =
    for
      mutex <- Resource.eval(Mutex[IO])
      supervisor <- Supervisor[IO](await = true)
      dispatcher <- Dispatcher.parallel[IO]
      scheduler <- Resource.make(
        IO.blocking(
          Executors.newSingleThreadScheduledExecutor(r => {
            val t = new Thread(r, "groot-gamepad-timer")
            t.setDaemon(true)
            t
          })
        )
      )(ex => IO.blocking { ex.shutdownNow(); () })
      svc <- Resource.make(
        IO(new GamepadService(kv, graaljs, config, mutex, supervisor, dispatcher, scheduler, opener)).flatTap(_.initialize)
      )(_.shutdownAll)
    yield svc
