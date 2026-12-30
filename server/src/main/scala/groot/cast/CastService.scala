package groot.cast

import cats.effect.{IO, Resource}
import cats.effect.std.Dispatcher
import cats.syntax.all.*
import framework.model.JsonModel
import framework.validation.Contracts
import groot.ServerContext
import groot.adb.{AdbService, ExecRequest, ScreenAction, ScreenRequest}
import groot.core.kv.KvService
import groot.gamescope.{GamescopeService, GamescopeSignalAction}
import groot.mpv.*
import groot.sway.{PresentMode, SwayModule, SwayService}
import io.circe.Json
import io.circe.parser.parse
import java.io.{ByteArrayOutputStream, InputStream, OutputStream}
import java.net.{InetAddress, InetSocketAddress, ServerSocket, Socket, StandardProtocolFamily, StandardSocketOptions, URI}
import java.nio.ByteBuffer
import java.nio.channels.DatagramChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{ZoneOffset, ZonedDateTime}
import java.time.format.DateTimeFormatter
import java.util.{Locale, UUID}
import java.util.concurrent.{ConcurrentHashMap, CopyOnWriteArrayList, Executors, ScheduledExecutorService, ScheduledFuture, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

private[cast] trait CastOrchestratorHooks:
  def wakeDisplay(cfg: CastConfig): IO[Unit]
  def freezeRunningGames(cfg: CastConfig): IO[Unit]
  def presentCastWindow(cfg: CastConfig, windowClass: String): IO[Unit]
  def dismissCastWindow(cfg: CastConfig, windowClass: String): IO[Unit]

private[cast] object CastOrchestratorHooks:
  def live(ctx: ServerContext, sway: SwayService): CastOrchestratorHooks = new CastOrchestratorHooks:
    override def wakeDisplay(cfg: CastConfig): IO[Unit] =
      val target = cfg.adbTarget.trim
      if target.isEmpty then IO.unit
      else
        AdbService.lookup(ctx.home) match
          case None => IO.unit
          case Some(adb) =>
            adb.screen(ScreenRequest(target, ScreenAction.on)).flatMap { res =>
              val cmd = cfg.adbHdmiCommand.trim
              if cmd.nonEmpty && res.previousState == "ON" then
                adb.exec(ExecRequest(target = target, command = cmd, timeout = Some("4s"))).attempt.void
              else IO.unit
            }.attempt.void

    override def freezeRunningGames(cfg: CastConfig): IO[Unit] =
      if !cfg.autoFreezeGamescope then IO.unit
      else
        GamescopeService.lookup(ctx.home) match
          case None => IO.unit
          case Some(gs) =>
            gs.list(includeExited = false)
              .flatMap { list =>
                list.filter(_.state == "running").traverse_ { inst =>
                  gs.signal(inst.name, GamescopeSignalAction.freeze).attempt.void
                }
              }
              .attempt
              .void

    override def presentCastWindow(cfg: CastConfig, windowClass: String): IO[Unit] =
      if !cfg.autoPresent then IO.unit
      else
        sway.present(
          target = windowClass,
          mode = PresentMode.fullscreen,
          replaceStage = true
        ).attempt.void

    override def dismissCastWindow(cfg: CastConfig, windowClass: String): IO[Unit] =
      if !cfg.autoPresent then IO.unit
      else sway.dismiss(target = Some(windowClass), close = false).attempt.void

final class CastService private (
    kv: KvService,
    mpv: MpvService,
    hooks: CastOrchestratorHooks,
    config: IO[CastConfig],
    dispatcher: Dispatcher[IO],
    scheduler: ScheduledExecutorService
):
  import CastProtocol.*
  import CastService.*

  private val stateLock = new Object()
  private val bootId: Long = System.currentTimeMillis() / 1000L
  private val sessionGen = new AtomicLong(0L)
  private val closed = new AtomicBoolean(false)

  private val subscriptions = new ConcurrentHashMap[String, GenaSubscription]()
  private val nvaListeners = new CopyOnWriteArrayList[(String, Json) => Unit]()

  @volatile private var overrideEnabled: Option[Boolean] = None
  @volatile private var overrideDeviceName: Option[String] = None

  @volatile private var httpServer: Option[ServerSocket] = None
  @volatile private var ssdpChannel: Option[DatagramChannel] = None
  @volatile private var ssdpFuture: Option[ScheduledFuture[?]] = None
  @volatile private var eofGraceFuture: Option[ScheduledFuture[?]] = None
  @volatile private var mpvUnsubscribe: IO[Unit] = IO.unit
  @volatile private var subscribedMpvName: String = ""

  @volatile private var boundIp: String = "127.0.0.1"
  @volatile private var boundPort: Int = 0
  @volatile private var ssdpBound: Boolean = false
  @volatile private var currentDeviceName: String = "Groot投屏"
  @volatile private var currentUuid: String = computeDeviceUuid("Groot投屏")

  @volatile private var active: Boolean = false
  @volatile private var phase: String = "idle"
  @volatile private var protocol: Option[String] = None
  @volatile private var sourceApp: Option[String] = None
  @volatile private var title: Option[String] = None
  @volatile private var currentUri: String = ""
  @volatile private var currentMetadata: String = ""
  @volatile private var nextUri: String = ""
  @volatile private var nextMetadata: String = ""
  @volatile private var loadingStartedAtMs: Long = 0L
  @volatile private var positionSec: Double = 0.0
  @volatile private var durationSec: Double = 0.0
  @volatile private var volume: Int = 85
  @volatile private var muted: Boolean = false
  @volatile private var speed: Double = 1.0
  @volatile private var lastError: Option[String] = None

  private def initialize: IO[Unit] =
    for
      rawOpt <- kv.get(KvKey)
      _ <- IO {
        rawOpt.flatMap(r => parse(r).flatMap(JsonModel[StoredCastReceiver].decoder.decodeJson).toOption).foreach { stored =>
          overrideEnabled = stored.enabled
          overrideDeviceName = stored.deviceName.map(_.trim).filter(_.nonEmpty)
        }
      }
      cfg <- config
      _ <- IO { volume = cfg.defaultVolume }
      _ <- ensureMpvSubscription(cfg.mpvInstance)
      _ <- applyReceiverState(cfg)
    yield ()

  private def ensureMpvSubscription(instanceName: String): IO[Unit] =
    if subscribedMpvName == instanceName then IO.unit
    else
      mpvUnsubscribe *>
        mpv.subscribe(instanceName, onMpvEvent).flatMap { unsub =>
          IO {
            mpvUnsubscribe = unsub
            subscribedMpvName = instanceName
          }
        }

  def status: IO[CastStatus] =
    config.map { cfg =>
      val effEnabled = overrideEnabled.getOrElse(cfg.enabled)
      val effName = overrideDeviceName.getOrElse(cfg.deviceName.trim)
      val mpvInst = cfg.mpvInstance.trim
      CastStatus(
        enabled = effEnabled,
        online = httpServer.exists(!_.isClosed) && boundPort > 0,
        ssdpOnline = ssdpBound && ssdpChannel.exists(_.isOpen),
        deviceName = effName,
        ip = boundIp,
        port = boundPort,
        uuid = currentUuid,
        active = active,
        phase = phase,
        protocol = protocol,
        sourceApp = Option.when(active || phase == "error")(sourceApp).flatten,
        title = Option.when(active || phase == "error")(title).flatten,
        url = Option.when((active || phase == "error") && currentUri.nonEmpty)(currentUri),
        hasNextUri = nextUri.nonEmpty,
        positionSec = positionSec,
        durationSec = durationSec,
        volume = volume,
        muted = muted,
        speed = speed,
        mpvInstance = mpvInst,
        windowClass = MpvValidation.windowClassFor(mpvInst),
        error = lastError
      )
    }

  def receiver(enabled: Option[Boolean], deviceName: Option[String]): IO[CastStatus] =
    val cleanNameOpt = deviceName.map(_.trim)
    if cleanNameOpt.exists(n => n.isEmpty || n.length > 64 || n.exists(_.isControl)) then
      IO.raiseError(CastFailure("invalid_cast", "deviceName must be 1..64 printable characters"))
    else if enabled.isEmpty && cleanNameOpt.isEmpty then
      IO.raiseError(CastFailure("invalid_cast", "Provide at least one of enabled or deviceName"))
    else
      for
        cfg <- config
        _ <- IO {
          enabled.foreach(e => overrideEnabled = Some(e))
          cleanNameOpt.foreach(n => overrideDeviceName = Some(n))
        }
        stored = StoredCastReceiver(overrideEnabled, overrideDeviceName)
        _ <- kv.set(KvKey, JsonModel[StoredCastReceiver].encoder(stored).noSpaces)
        _ <- ensureMpvSubscription(cfg.mpvInstance)
        _ <- applyReceiverState(cfg)
        st <- status
      yield st

  def control(opts: CastControlOptions): IO[CastStatus] =
    if opts.isEmpty then
      IO.raiseError(CastFailure("invalid_cast", "At least one control parameter (paused, muted, volume, speed, seek, playlistStep, osdText) must be provided"))
    else if opts.speed.exists(s => !s.isFinite || s < 0.25 || s > 4.0) then
      IO.raiseError(CastFailure("invalid_cast", "speed must be in 0.25..4.0"))
    else if opts.requiresActiveSession && !active then
      IO.raiseError(CastFailure("cast_inactive", "No active casting session to control"))
    else
      for
        seekOpt <- opts.seek.traverse(s => IO.fromEither(MpvValidation.parseSeek(s).left.map(CastFailure("invalid_cast", _))))
        volOpt <- opts.volume.traverse(v => IO.fromEither(MpvValidation.parseVolume(v, 100.0).left.map(CastFailure("invalid_cast", _))))
        cfg <- config
        mpvName = cfg.mpvInstance.trim
        _ <- volOpt.traverse_ { spec =>
          val nextVol = spec match
            case MpvValidation.VolumeSpec.Absolute(v) => math.round(v).toInt
            case MpvValidation.VolumeSpec.Relative(d) => math.max(0, math.min(100, math.round(volume + d).toInt))
          setVolumeInternal(mpvName, nextVol)
        }
        _ <- opts.muted.traverse_(m => setMuteInternal(mpvName, m))
        _ <- opts.paused.traverse_ { p =>
          if p then pauseInternal(mpvName) else resumeInternal(mpvName)
        }
        _ <- opts.speed.traverse_(s => setSpeedInternal(mpvName, s))
        _ <- opts.playlistStep.traverse_ {
          case MpvPlaylistStep.next =>
            if nextUri.nonEmpty then
              val u = nextUri
              val m = nextMetadata
              nextUri = ""
              nextMetadata = ""
              playUriInternal(u, m, 0.0, protocol.getOrElse("dlna"))
            else IO.unit
          case MpvPlaylistStep.previous =>
            seekToSecondsInternal(mpvName, 0.0)
        }
        _ <- seekOpt.traverse_ {
          case MpvValidation.SeekSpec.Absolute(sec)   => seekToSecondsInternal(mpvName, sec)
          case MpvValidation.SeekSpec.Relative(delta) => seekToSecondsInternal(mpvName, positionSec + delta)
        }
        _ <- opts.osdText.map(_.trim).filter(_.nonEmpty).traverse_ { txt =>
          if active then
            mpv.control(MpvControlOptions(name = mpvName, osdText = Some(txt), osdDurationMs = opts.osdDurationMs)).attempt.void
          else IO.unit
        }
        st <- status
      yield st

  def stop: IO[CastStatus] =
    stopCastingInternal *> status

  private def shutdownAll: IO[Unit] =
    IO { closed.set(true) } *>
      stopCastingInternal.attempt.void *>
      IO.blocking(stopNetworkListeners()) *>
      mpvUnsubscribe.attempt.void *>
      IO.blocking { scheduler.shutdownNow(); () }

  private def applyReceiverState(cfg: CastConfig): IO[Unit] =
    val wantEnabled = overrideEnabled.getOrElse(cfg.enabled)
    val wantName = overrideDeviceName.getOrElse(cfg.deviceName.trim)
    val nameChanged = wantName != currentDeviceName
    if !wantEnabled then
      stopCastingInternal.attempt.void *> IO.blocking(stopNetworkListeners())
    else
      IO.blocking {
        stateLock.synchronized {
          if nameChanged || httpServer.forall(_.isClosed) then
            stopNetworkListeners()
            currentDeviceName = wantName
            currentUuid = computeDeviceUuid(wantName)
            startNetworkListeners(cfg)
          else if !ssdpBound && cfg.ssdpPort > 0 then
            startSsdpListener(cfg)
        }
      }

  private def startNetworkListeners(cfg: CastConfig): Unit =
    val (detectedIp, ifaceOpt) = detectPrimaryLanIpv4(cfg.advertiseIp)
    boundIp = detectedIp
    val bindAddr = InetAddress.getByName(cfg.bindHost.trim)
    val candidatePorts =
      if cfg.httpPort == 0 then Vector(0)
      else Vector(cfg.httpPort, 9958, 0).distinct

    var srvOpt: Option[ServerSocket] = None
    val iter = candidatePorts.iterator
    while srvOpt.isEmpty && iter.hasNext do
      val p = iter.next()
      try
        val s = new ServerSocket()
        s.setReuseAddress(true)
        s.bind(new InetSocketAddress(bindAddr, p), 64)
        srvOpt = Some(s)
      catch case _: Throwable => ()

    srvOpt.foreach { srv =>
      httpServer = Some(srv)
      boundPort = srv.getLocalPort
      Thread.ofVirtual().name("groot-cast-http-accept").start(() => acceptHttpLoop(srv))
    }

    if cfg.ssdpPort > 0 && boundPort > 0 then
      startSsdpListener(cfg, ifaceOpt)

  private def startSsdpListener(cfg: CastConfig, predetectedIface: Option[java.net.NetworkInterface] = None): Unit =
    try
      val (_, ifaceOpt) =
        if predetectedIface.isDefined then (boundIp, predetectedIface)
        else detectPrimaryLanIpv4(cfg.advertiseIp)
      val ch = DatagramChannel.open(StandardProtocolFamily.INET)
      ch.setOption(StandardSocketOptions.SO_REUSEADDR, java.lang.Boolean.TRUE)
      ch.setOption(StandardSocketOptions.SO_BROADCAST, java.lang.Boolean.TRUE)
      ch.setOption(StandardSocketOptions.IP_MULTICAST_TTL, Integer.valueOf(2))
      ch.bind(new InetSocketAddress(cfg.bindHost.trim, cfg.ssdpPort))
      val group = InetAddress.getByName(SsdpMulticastAddr)
      ifaceOpt.foreach { ni =>
        try
          ch.setOption(StandardSocketOptions.IP_MULTICAST_IF, ni)
          ch.join(group, ni)
        catch case _: Throwable => ()
      }
      ssdpChannel = Some(ch)
      ssdpBound = true
      Thread.ofVirtual().name("groot-cast-ssdp-recv").start(() => ssdpReceiveLoop(ch))
      sendSsdpNotify("alive", cfg.ssdpPort, cfg.advertiseIp)
      val fut = scheduler.scheduleAtFixedRate(
        () => sendSsdpNotify("alive", cfg.ssdpPort, cfg.advertiseIp),
        5L,
        5L,
        TimeUnit.SECONDS
      )
      ssdpFuture = Some(fut)
    catch
      case _: Throwable =>
        ssdpBound = false

  private def stopNetworkListeners(): Unit = stateLock.synchronized {
    cancelEofGrace()
    ssdpFuture.foreach(_.cancel(false))
    ssdpFuture = None
    ssdpChannel.foreach { ch =>
      try sendSsdpNotify("byebye", ch.socket().getLocalPort, "") catch case _: Throwable => ()
      try ch.close() catch case _: Throwable => ()
    }
    ssdpChannel = None
    ssdpBound = false
    httpServer.foreach { srv =>
      try srv.close() catch case _: Throwable => ()
    }
    httpServer = None
    boundPort = 0
    subscriptions.clear()
  }

  private def cancelEofGrace(): Unit =
    eofGraceFuture.foreach(_.cancel(false))
    eofGraceFuture = None

  // ==================== Playback & Lifecycle State Machine ====================

  private def onMpvEvent(ev: MpvInstanceEvent): Unit = ev match
    case MpvInstanceEvent.PropertyChanged(_, prop, data) =>
      prop match
        case "time-pos" =>
          data.asNumber.map(_.toDouble).filter(_.isFinite).foreach { pos =>
            positionSec = math.max(0.0, pos)
            if active && phase == "loading" && pos > 0.0 then
              phase = "playing"
              notifyGenaSubscribers("AVTransport")
              emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(4)))
            if active then
              emitNvaEvent(
                "OnProgress",
                Json.obj(
                  "position" -> Json.fromDoubleOrNull(positionSec),
                  "duration" -> Json.fromDoubleOrNull(durationSec)
                )
              )
          }
        case "duration" =>
          data.asNumber.map(_.toDouble).filter(d => d.isFinite && d > 0.0).foreach(durationSec = _)
        case "pause" =>
          data.asBoolean.foreach { isPaused =>
            if active && phase != "loading" then
              val nextPhase = if isPaused then "paused" else "playing"
              if phase != nextPhase then
                phase = nextPhase
                notifyGenaSubscribers("AVTransport")
                emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(if isPaused then 5 else 4)))
          }
        case "volume" =>
          data.asNumber.map(_.toDouble).filter(_.isFinite).foreach { v =>
            volume = math.max(0, math.min(100, math.round(v).toInt))
          }
        case "mute" =>
          data.asBoolean.foreach(muted = _)
        case "speed" =>
          data.asNumber.map(_.toDouble).filter(s => s.isFinite && s > 0.0).foreach(speed = _)
        case _ => ()

    case MpvInstanceEvent.FileLoaded(_) =>
      if active then
        phase = "playing"
        notifyGenaSubscribers("AVTransport")
        emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(4)))

    case MpvInstanceEvent.EndFile(_, reason, _) =>
      if active then
        if reason == "eof" then
          if nextUri.nonEmpty then
            val nextU = nextUri
            val nextM = nextMetadata
            nextUri = ""
            nextMetadata = ""
            runAsync(playUriInternal(nextU, nextM, 0.0, protocol.getOrElse("dlna")))
          else
            // Transition immediately to STOPPED so Tencent Video / DLNA phone apps auto-push the next episode!
            val genAtEof = sessionGen.get()
            active = false
            phase = "idle"
            notifyGenaSubscribers("AVTransport")
            emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(6)))
            cancelEofGrace()
            runAsync(
              config.flatMap { cfg =>
                val graceMs = Contracts.parseDuration(cfg.eofGraceTimeout).toMillis.max(100L)
                IO {
                  val fut = scheduler.schedule(
                    new Runnable {
                      override def run(): Unit =
                        if !active && sessionGen.get() == genAtEof then
                          runAsync(teardownIdleCastWindow(cfg))
                    },
                    graceMs,
                    TimeUnit.MILLISECONDS
                  )
                  eofGraceFuture = Some(fut)
                }
              }
            )
        else if reason == "error" then
          phase = "error"
          lastError = Some("投屏视频流无法打开，请在手机端切换清晰度或重试")
          notifyGenaSubscribers("AVTransport")
          emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(6)))

    case MpvInstanceEvent.Exited(_, _) =>
      if active then
        runAsync(stopCastingInternal)

  private def teardownIdleCastWindow(cfg: CastConfig): IO[Unit] =
    val mpvName = cfg.mpvInstance.trim
    val winClass = MpvValidation.windowClassFor(mpvName)
    mpv.stop(mpvName).attempt.void *> hooks.dismissCastWindow(cfg, winClass)

  private def runAsync(task: IO[Unit]): Unit =
    if !closed.get() then
      dispatcher.unsafeRunAndForget(task.attempt.void)

  private def playUriInternal(
      rawUri: String,
      metadata: String,
      startSec: Double,
      viaProtocol: String
  ): IO[Unit] =
    for
      uri <- IO.fromEither(
        scala.util.Try(URI.create(rawUri.trim)).toEither.left
          .map(_ => CastFailure("invalid_cast", "Invalid cast stream URI"))
          .flatMap { u =>
            val sch = Option(u.getScheme).map(_.toLowerCase(Locale.ROOT)).getOrElse("")
            if sch == "http" || sch == "https" then Right(u)
            else Left(CastFailure("invalid_cast", s"Unsupported cast URI scheme '$sch'"))
          }
      )
      cfg <- config
      _ <- ensureMpvSubscription(cfg.mpvInstance)
      mpvName = cfg.mpvInstance.trim
      winClass = MpvValidation.windowClassFor(mpvName)
      urlStr = uri.toString
      meta = parseDidlMetadata(metadata)
      app = inferSourceAppFromUrl(urlStr, meta.sourceApp)
      resolvedTitle = meta.title.getOrElse(s"$app · 投屏播放")
      hdrProfile = resolveHttpHeadersForCastUrl(urlStr)
      _ <- IO {
        sessionGen.incrementAndGet()
        cancelEofGrace()
        currentUri = urlStr
        currentMetadata = metadata
        loadingStartedAtMs = System.currentTimeMillis()
        active = true
        phase = "loading"
        protocol = Some(viaProtocol)
        sourceApp = Some(app)
        title = Some(resolvedTitle)
        positionSec = if startSec > 0.0 then startSec else 0.0
        durationSec = meta.durationSec.getOrElse(0.0)
        lastError = None
        notifyGenaSubscribers("AVTransport")
        emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(3)))
      }
      // Wake TV and freeze running gamescope games concurrently with mpv launch!
      _ <- (hooks.wakeDisplay(cfg), hooks.freezeRunningGames(cfg)).parTupled.attempt.void
      _ <- mpv
        .play(
          MpvPlayRequest(
            name = mpvName,
            items = Vector(MpvPlayItem(url = urlStr)),
            append = false,
            video = true,
            ytdl = false,
            title = Some(resolvedTitle),
            startSec = Option.when(startSec > 0.0)(startSec),
            volume = Some(volume),
            muted = Some(muted),
            speed = Some(speed),
            userAgent = Some(hdrProfile.userAgent),
            headers = hdrProfile.headers,
            waitWindowMs = if cfg.autoPresent then 4000 else 0
          )
        )
        .onError { e =>
          IO {
            phase = "error"
            lastError = Some(e.getMessage)
            notifyGenaSubscribers("AVTransport")
            emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(6)))
          }
        }
      _ <- hooks.presentCastWindow(cfg, winClass)
      _ <- mpv.control(MpvControlOptions(name = mpvName, osdText = Some(s"$app · $resolvedTitle"), osdDurationMs = 3500)).attempt.void
    yield ()

  private def pauseInternal(mpvName: String): IO[Unit] =
    if !active then IO.unit
    else
      IO {
        phase = "paused"
        notifyGenaSubscribers("AVTransport")
        emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(5)))
      } *> mpv.control(MpvControlOptions(name = mpvName, paused = Some(true), osdText = Some("⏸ 已暂停"), osdDurationMs = 2000)).attempt.void

  private def resumeInternal(mpvName: String): IO[Unit] =
    if !active then
      if currentUri.nonEmpty then playUriInternal(currentUri, currentMetadata, 0.0, protocol.getOrElse("dlna"))
      else IO.unit
    else
      IO {
        phase = "playing"
        notifyGenaSubscribers("AVTransport")
        emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(4)))
      } *> mpv.control(MpvControlOptions(name = mpvName, paused = Some(false), osdText = Some("▶ 继续播放"), osdDurationMs = 1800)).attempt.void

  private def seekToSecondsInternal(mpvName: String, targetSec: Double): IO[Unit] =
    if !active || !targetSec.isFinite then IO.unit
    else
      val clamped = math.max(0.0, if durationSec > 0.5 then math.min(targetSec, durationSec - 0.5) else targetSec)
      IO {
        positionSec = clamped
        emitNvaEvent("OnProgress", Json.obj("position" -> Json.fromDoubleOrNull(clamped), "duration" -> Json.fromDoubleOrNull(durationSec)))
      } *> mpv.control(MpvControlOptions(name = mpvName, seek = Some(f"$clamped%.2f"))).attempt.void

  private def setVolumeInternal(mpvName: String, desired: Int): IO[Unit] =
    val clamped = math.max(0, math.min(100, desired))
    IO {
      volume = clamped
      notifyGenaSubscribers("RenderingControl")
    } *> (
      if active then
        mpv.control(MpvControlOptions(name = mpvName, volume = Some(clamped.toString), osdText = Some(s"投屏音量 $clamped%"), osdDurationMs = 1800)).attempt.void
      else IO.unit
    )

  private def setMuteInternal(mpvName: String, desired: Boolean): IO[Unit] =
    IO {
      muted = desired
      notifyGenaSubscribers("RenderingControl")
    } *> (
      if active then mpv.control(MpvControlOptions(name = mpvName, muted = Some(desired))).attempt.void
      else IO.unit
    )

  private def setSpeedInternal(mpvName: String, desired: Double): IO[Unit] =
    if !desired.isFinite || desired < 0.25 || desired > 4.0 then IO.unit
    else
      IO {
        speed = desired
        emitNvaEvent(
          "SpeedChanged",
          Json.obj(
            "currSpeed" -> Json.fromDoubleOrNull(desired),
            "supportSpeedList" -> Json.arr(
              Json.fromDoubleOrNull(0.5),
              Json.fromDoubleOrNull(0.75),
              Json.fromInt(1),
              Json.fromDoubleOrNull(1.25),
              Json.fromDoubleOrNull(1.5),
              Json.fromInt(2)
            )
          )
        )
      } *> (
        if active then
          mpv.control(MpvControlOptions(name = mpvName, speed = Some(desired), osdText = Some(s"倍速 ${desired}x"), osdDurationMs = 1800)).attempt.void
        else IO.unit
      )

  private def stopCastingInternal: IO[Unit] =
    for
      cfg <- config
      mpvName = cfg.mpvInstance.trim
      winClass = MpvValidation.windowClassFor(mpvName)
      wasActive <- IO {
        sessionGen.incrementAndGet()
        cancelEofGrace()
        val prev = active
        active = false
        phase = "idle"
        positionSec = 0.0
        durationSec = 0.0
        nextUri = ""
        nextMetadata = ""
        lastError = None
        notifyGenaSubscribers("AVTransport")
        emitNvaEvent("OnPlayState", Json.obj("playState" -> Json.fromInt(7)))
        prev
      }
      _ <- mpv.stop(mpvName).attempt.void
      _ <- if wasActive then hooks.dismissCastWindow(cfg, winClass) else IO.unit
    yield ()

  private def transportStateString(): String =
    if !active then "STOPPED"
    else if phase == "paused" then "PAUSED_PLAYBACK"
    else if phase == "loading" && (System.currentTimeMillis() - loadingStartedAtMs) < 1500L then "TRANSITIONING"
    else if phase == "loading" || phase == "playing" then "PLAYING"
    else "STOPPED"

  // ==================== GENA & NVA Event Push ====================

  private def emitNvaEvent(action: String, content: Json): Unit =
    nvaListeners.iterator().asScala.foreach { fn =>
      try fn(action, content) catch case _: Throwable => ()
    }

  private def notifyGenaSubscribers(service: String): Unit =
    val now = System.currentTimeMillis()
    val xmlBody =
      if service == "AVTransport" then buildAvTransportLastChangeXml(transportStateString(), durationSec, currentUri)
      else buildRenderingLastChangeXml(volume, muted)
    val bodyBytes = xmlBody.getBytes(UTF_8)

    subscriptions.entrySet().iterator().asScala.foreach { entry =>
      val sub = entry.getValue
      if sub.expiresAtMs < now then
        subscriptions.remove(entry.getKey)
      else if sub.service == service then
        val seq = sub.nextSeq()
        Thread.ofVirtual().start(() => sendGenaHttpNotify(sub.callbackUrl, sub.sid, seq, bodyBytes))
    }

  private def sendGenaHttpNotify(callbackUrl: String, sid: String, seq: Long, bodyBytes: Array[Byte]): Unit =
    try
      val u = URI.create(callbackUrl)
      val host = u.getHost
      val port = if u.getPort > 0 then u.getPort else 80
      val rawPath = Option(u.getRawPath).filter(_.nonEmpty).getOrElse("/")
      val fullPath = Option(u.getRawQuery).filter(_.nonEmpty).fold(rawPath)(q => s"$rawPath?$q")
      val sock = new Socket()
      try
        sock.connect(new InetSocketAddress(host, port), 2000)
        sock.setSoTimeout(2000)
        val reqHead = Vector(
          s"NOTIFY $fullPath HTTP/1.1",
          s"Host: $host:$port",
          """Content-Type: text/xml; charset="utf-8"""",
          s"Content-Length: ${bodyBytes.length}",
          "NT: upnp:event",
          "NTS: upnp:propchange",
          s"SID: $sid",
          s"SEQ: $seq",
          "Connection: close",
          "",
          ""
        ).mkString("\r\n").getBytes(UTF_8)
        val out = sock.getOutputStream
        out.write(reqHead)
        out.write(bodyBytes)
        out.flush()
        val discard = new Array[Byte](256)
        val _ = sock.getInputStream.read(discard)
      finally
        try sock.close() catch case _: Throwable => ()
    catch case _: Throwable => ()

  // ==================== Raw TCP HTTP & Bilibili NVA/1.0 Server ====================

  private def acceptHttpLoop(srv: ServerSocket): Unit =
    while !srv.isClosed && !closed.get() do
      try
        val client = srv.accept()
        Thread.ofVirtual().name("groot-cast-conn").start(() => handleTcpConnection(client))
      catch case _: Throwable => ()

  private def handleTcpConnection(socket: Socket): Unit =
    var upgradedToNva = false
    try
      socket.setSoTimeout(12000)
      socket.setTcpNoDelay(true)
      val in = socket.getInputStream
      val out = socket.getOutputStream

      def sendHttpResponse(
          statusLine: String,
          extraHeaders: Seq[String] = Seq.empty,
          body: String = "",
          contentType: String = """text/xml; charset="utf-8""""
      ): Unit =
        val bodyBytes = body.getBytes(UTF_8)
        val headLines = Vector(
          s"HTTP/1.1 $statusLine",
          "Server: Linux/6.0 UPnP/1.0 GrootDLNA/1.5",
          s"Content-Type: $contentType",
          s"Content-Length: ${bodyBytes.length}",
          "Access-Control-Allow-Origin: *",
          "Connection: close"
        ) ++ extraHeaders ++ Vector("", "")
        out.write(headLines.mkString("\r\n").getBytes(UTF_8))
        if bodyBytes.nonEmpty then out.write(bodyBytes)
        out.flush()

      readHttpFrame(in) match
        case None => ()
        case Some(Left(errStatus)) =>
          sendHttpResponse(errStatus)
        case Some(Right(req)) =>
          if (req.method == "SETUP" || req.method == "RESTORE") && req.path == "/projection" then
            req.headers.get("session") match
              case None =>
                sendHttpResponse("400 Bad Request")
              case Some(sessionId) =>
                upgradedToNva = true
                socket.setSoTimeout(0)
                val handshake = Vector(
                  "NVA/1.0 200 OK",
                  s"Session: $sessionId",
                  "NvaVersion: 1",
                  "Connection: Keep-Alive",
                  s"UUID: $currentUuid",
                  "User-Agent: Linux/6.0 UPnP/1.0 Platinum/1.0.5.13",
                  "Server: Swifter 1.5.0",
                  "Content-Length: 0",
                  "",
                  ""
                ).mkString("\r\n").getBytes(UTF_8)
                out.write(handshake)
                out.flush()
                runNvaSession(socket, in, out, req.leftover, restored = req.method == "RESTORE")
          else if req.method == "GET" || req.method == "HEAD" then
            if req.path == "/description.xml" || req.path == "/rootDesc.xml" then
              val xml = buildDeviceDescriptionXml(DeviceDescriptor(boundIp, boundPort, currentUuid, currentDeviceName))
              sendHttpResponse("200 OK", body = if req.method == "HEAD" then "" else xml)
            else if req.path.matches("""^/dlna/(AVTransport|RenderingControl|ConnectionManager|NirvanaControl)\.xml$""") then
              val xml = buildScpdXml(req.path)
              sendHttpResponse("200 OK", body = if req.method == "HEAD" then "" else xml)
            else if req.path == "/health" then
              val json = Json.obj(
                "online" -> Json.fromBoolean(true),
                "deviceName" -> Json.fromString(currentDeviceName),
                "active" -> Json.fromBoolean(active),
                "phase" -> Json.fromString(phase)
              ).noSpaces
              sendHttpResponse("200 OK", body = if req.method == "HEAD" then "" else json, contentType = "application/json; charset=utf-8")
            else
              sendHttpResponse("404 Not Found")
          else if req.path.endsWith("/event") then
            val (statusStr, extra) = handleGenaRequest(req.method, req.path, req.headers)
            sendHttpResponse(statusStr, extraHeaders = extra)
          else if req.method == "POST" && (req.path == "/AVTransport/action" || req.path == "/RenderingControl/action" || req.path == "/ConnectionManager/action") then
            val svc =
              if req.path.startsWith("/Rendering") then "RenderingControl"
              else if req.path.startsWith("/ConnectionManager") then "ConnectionManager"
              else "AVTransport"
            val bodyXml = new String(req.body, UTF_8)
            val (ok, respXml) = handleSoapCall(svc, bodyXml, req.headers.get("soapaction"))
            sendHttpResponse(if ok then "200 OK" else "500 Internal Server Error", extraHeaders = Seq("""EXT: """""), body = respXml)
          else
            sendHttpResponse("404 Not Found")
    catch case _: Throwable => ()
    finally
      if !upgradedToNva then
        try socket.close() catch case _: Throwable => ()

  private def handleSoapCall(
      service: String,
      xmlBody: String,
      soapActionHeader: Option[String]
  ): (Boolean, String) =
    parseSoapRequest(xmlBody, soapActionHeader) match
      case None =>
        (false, buildSoapFault(401, "Invalid Action"))
      case Some(ParsedSoapRequest(action, args)) =>
        val mpvName = subscribedMpvName.nn match
          case s if s.nonEmpty => s
          case _               => "cast"
        service match
          case "ConnectionManager" =>
            action match
              case "GetProtocolInfo" =>
                (true, buildSoapEnvelope(service, action, Seq("Source" -> "", "Sink" -> SinkProtocols)))
              case "GetCurrentConnectionIDs" =>
                (true, buildSoapEnvelope(service, action, Seq("ConnectionIDs" -> "0")))
              case "GetCurrentConnectionInfo" =>
                (
                  true,
                  buildSoapEnvelope(
                    service,
                    action,
                    Seq(
                      "RcsID" -> "0",
                      "AVTransportID" -> "0",
                      "ProtocolInfo" -> "",
                      "PeerConnectionManager" -> "",
                      "PeerConnectionID" -> "-1",
                      "Direction" -> "Input",
                      "Status" -> "OK"
                    )
                  )
                )
              case _ =>
                (false, buildSoapFault(401, "Invalid Action"))

          case "RenderingControl" =>
            action match
              case "GetVolume" =>
                (true, buildSoapEnvelope(service, action, Seq("CurrentVolume" -> volume.toString)))
              case "SetVolume" =>
                args.get("DesiredVolume").flatMap(_.toDoubleOption).filter(_.isFinite).foreach { v =>
                  runAsync(setVolumeInternal(mpvName, math.round(v).toInt))
                }
                (true, buildSoapEnvelope(service, action))
              case "GetMute" =>
                (true, buildSoapEnvelope(service, action, Seq("CurrentMute" -> (if muted then "1" else "0"))))
              case "SetMute" =>
                val m = args.get("DesiredMute").exists(v => v == "1" || v.equalsIgnoreCase("true"))
                runAsync(setMuteInternal(mpvName, m))
                (true, buildSoapEnvelope(service, action))
              case _ =>
                (false, buildSoapFault(401, "Invalid Action"))

          case _ => // AVTransport
            action match
              case "SetAVTransportURI" =>
                val uri = args.getOrElse("CurrentURI", "").trim
                if uri.isEmpty then (false, buildSoapFault(402, "Invalid Args"))
                else
                  val meta = args.getOrElse("CurrentURIMetaData", "")
                  runAsync(playUriInternal(uri, meta, 0.0, "dlna"))
                  (true, buildSoapEnvelope(service, action))
              case "SetNextAVTransportURI" =>
                nextUri = args.getOrElse("NextURI", "").trim
                nextMetadata = args.getOrElse("NextURIMetaData", "")
                (true, buildSoapEnvelope(service, action))
              case "Play" =>
                if phase == "paused" then runAsync(resumeInternal(mpvName))
                else if !active && currentUri.nonEmpty then runAsync(playUriInternal(currentUri, currentMetadata, 0.0, "dlna"))
                (true, buildSoapEnvelope(service, action))
              case "Pause" =>
                runAsync(pauseInternal(mpvName))
                (true, buildSoapEnvelope(service, action))
              case "Stop" =>
                runAsync(stopCastingInternal)
                (true, buildSoapEnvelope(service, action))
              case "Seek" =>
                args.get("Target").flatMap(parseHmsToSeconds).foreach { sec =>
                  runAsync(seekToSecondsInternal(mpvName, sec))
                }
                (true, buildSoapEnvelope(service, action))
              case "Next" =>
                if nextUri.nonEmpty then
                  val u = nextUri
                  val m = nextMetadata
                  nextUri = ""
                  nextMetadata = ""
                  runAsync(playUriInternal(u, m, 0.0, "dlna"))
                (true, buildSoapEnvelope(service, action))
              case "Previous" =>
                runAsync(seekToSecondsInternal(mpvName, 0.0))
                (true, buildSoapEnvelope(service, action))
              case "GetTransportInfo" =>
                (
                  true,
                  buildSoapEnvelope(
                    service,
                    action,
                    Seq(
                      "CurrentTransportState" -> transportStateString(),
                      "CurrentTransportStatus" -> "OK",
                      "CurrentSpeed" -> "1"
                    )
                  )
                )
              case "GetPositionInfo" =>
                val pos = math.floor(positionSec).toLong
                val posHms = formatSecondsToHms(positionSec)
                (
                  true,
                  buildSoapEnvelope(
                    service,
                    action,
                    Seq(
                      "Track" -> (if currentUri.nonEmpty then "1" else "0"),
                      "TrackDuration" -> formatSecondsToHms(durationSec),
                      "TrackMetaData" -> currentMetadata,
                      "TrackURI" -> currentUri,
                      "RelTime" -> posHms,
                      "AbsTime" -> posHms,
                      "RelCount" -> pos.toString,
                      "AbsCount" -> pos.toString
                    )
                  )
                )
              case "GetMediaInfo" =>
                (
                  true,
                  buildSoapEnvelope(
                    service,
                    action,
                    Seq(
                      "NrTracks" -> (if currentUri.nonEmpty then "1" else "0"),
                      "MediaDuration" -> formatSecondsToHms(durationSec),
                      "CurrentURI" -> currentUri,
                      "CurrentURIMetaData" -> currentMetadata,
                      "NextURI" -> nextUri,
                      "NextURIMetaData" -> nextMetadata,
                      "PlayMedium" -> "NETWORK",
                      "RecordMedium" -> "NOT_IMPLEMENTED",
                      "WriteStatus" -> "NOT_IMPLEMENTED"
                    )
                  )
                )
              case "GetDeviceCapabilities" =>
                (
                  true,
                  buildSoapEnvelope(
                    service,
                    action,
                    Seq(
                      "PlayMedia" -> "NETWORK",
                      "RecMedia" -> "NOT_IMPLEMENTED",
                      "RecQualityModes" -> "NOT_IMPLEMENTED"
                    )
                  )
                )
              case "GetTransportSettings" =>
                (
                  true,
                  buildSoapEnvelope(
                    service,
                    action,
                    Seq("PlayMode" -> "NORMAL", "RecQualityMode" -> "NOT_IMPLEMENTED")
                  )
                )
              case "GetCurrentTransportActions" =>
                (true, buildSoapEnvelope(service, action, Seq("Actions" -> "Play,Pause,Stop,Seek,Next,Previous")))
              case _ =>
                (false, buildSoapFault(401, "Invalid Action"))

  private val CallbackUrlPattern = """<([^>]+)>""".r

  private def handleGenaRequest(
      method: String,
      path: String,
      headers: Map[String, String]
  ): (String, Seq[String]) =
    val svc =
      if path.contains("Rendering") then "RenderingControl"
      else if path.contains("ConnectionManager") then "ConnectionManager"
      else "AVTransport"

    if method == "SUBSCRIBE" then
      val callbackHdr = headers.getOrElse("callback", "")
      val existingSid = headers.getOrElse("sid", "")
      if callbackHdr.nonEmpty then
        val cbUrl = CallbackUrlPattern.findFirstMatchIn(callbackHdr).map(_.group(1).trim).getOrElse("")
        if !isSafeLanCallbackUrl(cbUrl) then ("412 Precondition Failed", Seq.empty)
        else
          val sid = s"uuid:${UUID.randomUUID()}"
          subscriptions.put(sid, new GenaSubscription(sid, svc, cbUrl, System.currentTimeMillis() + 1800L * 1000L))
          if svc == "AVTransport" || svc == "RenderingControl" then
            scheduler.schedule(new Runnable { override def run(): Unit = notifyGenaSubscribers(svc) }, 50L, TimeUnit.MILLISECONDS)
          ("200 OK", Seq(s"SID: $sid", "TIMEOUT: Second-1800"))
      else if existingSid.nonEmpty && subscriptions.containsKey(existingSid) then
        val sub = subscriptions.get(existingSid)
        if sub != null then sub.expiresAtMs = System.currentTimeMillis() + 1800L * 1000L
        ("200 OK", Seq(s"SID: $existingSid", "TIMEOUT: Second-1800"))
      else ("412 Precondition Failed", Seq.empty)
    else if method == "UNSUBSCRIBE" then
      headers.get("sid").filter(_.nonEmpty).foreach(subscriptions.remove)
      ("200 OK", Seq.empty)
    else
      ("405 Method Not Allowed", Seq.empty)

  private def runNvaSession(
      socket: Socket,
      in: InputStream,
      out: OutputStream,
      initialBytes: Array[Byte],
      restored: Boolean
  ): Unit =
    val writeLock = new Object()
    @volatile var version: Int = 1
    val mpvName = if subscribedMpvName.nonEmpty then subscribedMpvName else "cast"

    def writeFrame(bytes: Array[Byte], nextVer: Int): Unit = writeLock.synchronized {
      version = nextVer
      if !socket.isClosed then
        out.write(bytes)
        out.flush()
    }

    val listener: (String, Json) => Unit = (act, content) => {
      try
        val (bytes, nextVer) = encodeNvaServerEvent(version, act, content)
        writeFrame(bytes, nextVer)
      catch case _: Throwable => try socket.close() catch case _: Throwable => ()
    }
    nvaListeners.add(listener)

    try
      var pendingBuf = initialBytes
      def processPending(): Unit =
        val (frames, rem) = decodeNvaFrames(pendingBuf)
        pendingBuf = rem
        frames.foreach {
          case NvaInboundFrame.Heartbeat(ver) =>
            version = ver
          case NvaInboundFrame.Command(ver, act, content) =>
            version = ver
            if act == "GetVolume" then
              val reply = encodeNvaReply(ver, Some(Json.obj("volume" -> Json.fromInt(volume))))
              writeFrame(reply, ver)
            else
              writeFrame(encodeNvaReply(ver, None), ver)
              val c = content.hcursor
              act match
                case "PlayUrl" =>
                  c.get[String]("url").toOption.filter(_.nonEmpty).foreach { playUrl =>
                    val (extTitleOpt, seekTs) = extractNvaUrlExt(playUrl)
                    val fakeDidl = extTitleOpt
                      .map(t => s"<DIDL-Lite><item><dc:title>${xmlEscape(t)}</dc:title></item></DIDL-Lite>")
                      .getOrElse("")
                    runAsync(playUriInternal(playUrl, fakeDidl, seekTs, "bilibili_nva"))
                  }
                case "Pause" =>
                  runAsync(pauseInternal(mpvName))
                case "Resume" =>
                  runAsync(resumeInternal(mpvName))
                case "Stop" =>
                  runAsync(stopCastingInternal)
                case "Seek" =>
                  val target = c.get[Double]("seekTs").orElse(c.get[Double]("startPosition")).getOrElse(0.0)
                  runAsync(seekToSecondsInternal(mpvName, target))
                case "SetVolume" =>
                  c.get[Double]("volume").toOption.filter(_.isFinite).foreach { v =>
                    runAsync(setVolumeInternal(mpvName, math.round(v).toInt))
                  }
                case "SwitchSpeed" =>
                  c.get[Double]("speed").toOption.filter(_.isFinite).foreach { s =>
                    runAsync(setSpeedInternal(mpvName, s))
                  }
                case _ => ()
        }

      if pendingBuf.nonEmpty then processPending()
      if restored then
        val playState = if !active then 7 else if phase == "paused" then 5 else 4
        listener("OnPlayState", Json.obj("playState" -> Json.fromInt(playState)))
        listener(
          "OnProgress",
          Json.obj("duration" -> Json.fromDoubleOrNull(durationSec), "position" -> Json.fromDoubleOrNull(positionSec))
        )

      val chunk = new Array[Byte](8192)
      var n = in.read(chunk)
      while n >= 0 && !socket.isClosed && !closed.get() do
        if n > 0 then
          if pendingBuf.length + n > 1024 * 1024 then
            throw new IllegalStateException("NVA session buffer exceeded 1 MiB")
          val merged = new Array[Byte](pendingBuf.length + n)
          System.arraycopy(pendingBuf, 0, merged, 0, pendingBuf.length)
          System.arraycopy(chunk, 0, merged, pendingBuf.length, n)
          pendingBuf = merged
          processPending()
        n = in.read(chunk)
    catch case _: Throwable => ()
    finally
      nvaListeners.remove(listener)
      try socket.close() catch case _: Throwable => ()

  // ==================== SSDP Multicast Discovery ====================

  private def buildSsdpCommonHeaders(): Vector[String] =
    Vector(
      s"LOCATION: http://$boundIp:$boundPort/description.xml",
      "CACHE-CONTROL: max-age=60",
      "SERVER: Linux/6.0 UPnP/1.0 GrootDLNA/1.5",
      s"BOOTID.UPNP.ORG: $bootId",
      "CONFIGID.UPNP.ORG: 10177364"
    )

  private def sendSsdpNotify(kind: String, ssdpPort: Int, configuredIp: String): Unit =
    ssdpChannel.filter(_.isOpen).foreach { ch =>
      if kind == "alive" then
        val (liveIp, _) = detectPrimaryLanIpv4(configuredIp)
        if liveIp != "127.0.0.1" && liveIp != boundIp then boundIp = liveIp
      val common = buildSsdpCommonHeaders()
      val dest = new InetSocketAddress(SsdpMulticastAddr, if ssdpPort > 0 then ssdpPort else 1900)
      ssdpTargetsForDevice(currentUuid).foreach { target =>
        val pkt = (Vector(
          "NOTIFY * HTTP/1.1",
          s"HOST: $SsdpMulticastAddr:1900"
        ) ++ common ++ Vector(
          s"NT: $target",
          s"NTS: ssdp:$kind",
          s"USN: ${usnForTarget(currentUuid, target)}",
          "",
          ""
        )).mkString("\r\n").getBytes(UTF_8)
        try ch.send(ByteBuffer.wrap(pkt), dest) catch case _: Throwable => ()
      }
    }

  private def ssdpReceiveLoop(ch: DatagramChannel): Unit =
    val buf = ByteBuffer.allocate(8192)
    while ch.isOpen && !closed.get() do
      try
        buf.clear()
        val peer = ch.receive(buf)
        if peer != null then
          buf.flip()
          if buf.remaining() <= 8192 then
            val bytes = new Array[Byte](buf.remaining())
            buf.get(bytes)
            val text = new String(bytes, UTF_8)
            val matched = matchSsdpSearchTargets(text, currentUuid)
            if matched.nonEmpty then
              val common = buildSsdpCommonHeaders()
              val dateHdr = s"DATE: ${DateTimeFormatter.RFC_1123_DATE_TIME.format(ZonedDateTime.now(ZoneOffset.UTC))}"
              matched.foreach { target =>
                val reply = (Vector("HTTP/1.1 200 OK") ++ common ++ Vector(
                  dateHdr,
                  "EXT:",
                  s"ST: $target",
                  s"USN: ${usnForTarget(currentUuid, target)}",
                  "",
                  ""
                )).mkString("\r\n").getBytes(UTF_8)
                try ch.send(ByteBuffer.wrap(reply), peer) catch case _: Throwable => ()
              }
      catch case _: Throwable => ()

object CastService:
  val KvKey = "cast:receiver"

  def resource(ctx: ServerContext, config: IO[CastConfig]): Resource[IO, CastService] =
    val sway = new SwayService(ctx.home, ctx.config(SwayModule.config))
    for
      mpv <- MpvService.sharedResource(ctx.home, ctx.config(MpvModule.config), ctx.streams)
      svc <- resourceWith(ctx.kv, mpv, CastOrchestratorHooks.live(ctx, sway), config)
    yield svc

  private[cast] def resourceWith(
      kv: KvService,
      mpv: MpvService,
      hooks: CastOrchestratorHooks,
      config: IO[CastConfig]
  ): Resource[IO, CastService] =
    for
      dispatcher <- Dispatcher.parallel[IO]
      scheduler <- Resource.make(
        IO.blocking(
          Executors.newSingleThreadScheduledExecutor(r => {
            val t = new Thread(r, "groot-cast-timer")
            t.setDaemon(true)
            t
          })
        )
      )(ex => IO.blocking { ex.shutdownNow(); () })
      svc <- Resource.make(
        IO(new CastService(kv, mpv, hooks, config, dispatcher, scheduler)).flatTap(_.initialize)
      )(_.shutdownAll)
    yield svc

  private final class GenaSubscription(
      val sid: String,
      val service: String,
      val callbackUrl: String,
      @volatile var expiresAtMs: Long
  ):
    private val seq = new AtomicLong(0L)
    def nextSeq(): Long = seq.getAndIncrement() & 0xffffffffL

  private final case class RawHttpRequest(
      method: String,
      path: String,
      headers: Map[String, String],
      body: Array[Byte],
      leftover: Array[Byte]
  )

  private def indexOfCrlfCrlf(bytes: Array[Byte], len: Int): Int =
    var i = 0
    while i <= len - 4 do
      if bytes(i) == '\r' && bytes(i + 1) == '\n' && bytes(i + 2) == '\r' && bytes(i + 3) == '\n' then
        return i
      i += 1
    -1

  private def readHttpFrame(in: InputStream): Option[Either[String, RawHttpRequest]] =
    val acc = new ByteArrayOutputStream(1024)
    val tmp = new Array[Byte](4096)
    var headerEnd = -1
    var eof = false
    while headerEnd < 0 && !eof do
      val n = in.read(tmp)
      if n < 0 then eof = true
      else
        if acc.size() + n > 1024 * 1024 then return Some(Left("413 Payload Too Large"))
        acc.write(tmp, 0, n)
        val cur = acc.toByteArray
        headerEnd = indexOfCrlfCrlf(cur, cur.length)

    if headerEnd < 0 then None
    else
      val initial = acc.toByteArray
      val headText = new String(initial, 0, headerEnd, UTF_8)
      val lines = headText.split("\r\n")
      val parts = lines.headOption.getOrElse("").trim.split("\\s+")
      if parts.length < 2 then Some(Left("400 Bad Request"))
      else
        val method = parts(0).toUpperCase(Locale.ROOT)
        val rawTarget = parts(1)
        val path =
          if rawTarget.startsWith("http://") || rawTarget.startsWith("https://") then
            scala.util.Try(Option(URI.create(rawTarget).getPath).filter(_.nonEmpty).getOrElse("/")).getOrElse(rawTarget)
          else
            val q = rawTarget.indexOf('?')
            val p = if q >= 0 then rawTarget.substring(0, q) else rawTarget
            if p.isEmpty then "/" else p

        val hdrBuilder = Map.newBuilder[String, String]
        lines.drop(1).foreach { line =>
          val idx = line.indexOf(':')
          if idx > 0 then
            hdrBuilder += (line.substring(0, idx).trim.toLowerCase(Locale.ROOT) -> line.substring(idx + 1).trim)
        }
        val headers = hdrBuilder.result()
        headers.get("content-length") match
          case Some(rawLen) if rawLen.toIntOption.forall(l => l < 0 || l > 1024 * 1024) =>
            Some(Left("400 Bad Request"))
          case lenOpt =>
            val contentLen = lenOpt.flatMap(_.toIntOption).getOrElse(0)
            val bodyStart = headerEnd + 4
            val totalNeeded = bodyStart + contentLen
            while acc.size() < totalNeeded && !eof do
              val n = in.read(tmp)
              if n < 0 then eof = true
              else
                if acc.size() + n > 1024 * 1024 + 65536 then return Some(Left("413 Payload Too Large"))
                acc.write(tmp, 0, n)
            val all = acc.toByteArray
            if all.length < totalNeeded then Some(Left("400 Bad Request"))
            else
              val body = java.util.Arrays.copyOfRange(all, bodyStart, totalNeeded)
              val leftover = java.util.Arrays.copyOfRange(all, totalNeeded, all.length)
              Some(Right(RawHttpRequest(method, path, headers, body, leftover)))
