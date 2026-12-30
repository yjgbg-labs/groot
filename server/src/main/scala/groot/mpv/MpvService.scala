package groot.mpv

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import framework.validation.Contracts
import groot.BlockingStreamPool
import groot.sway.{SwayIpc, SwayWindow}
import io.circe.Json
import java.io.{BufferedReader, InputStream, InputStreamReader}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import java.time.Instant
import java.util.ArrayDeque
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap, CopyOnWriteArrayList}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

private[groot] trait MpvProcessHandle:
  def pid: Long
  def isAlive: Boolean
  def exitValue: Option[Int]
  def onExit: CompletableFuture[Unit]
  def inputStream: InputStream
  def destroy(): Unit
  def destroyForcibly(): Unit

private[groot] trait MpvProcessLauncher:
  def start(cmd: Vector[String], envOverrides: Map[String, String]): MpvProcessHandle

private[groot] object MpvProcessLauncher:
  object System extends MpvProcessLauncher:
    override def start(cmd: Vector[String], envOverrides: Map[String, String]): MpvProcessHandle =
      val pb = new ProcessBuilder(cmd.asJava).redirectErrorStream(true)
      val env = pb.environment()
      envOverrides.foreach { (k, v) => env.put(k, v) }
      val proc =
        try pb.start()
        catch
          case e: java.io.IOException =>
            throw MpvFailure("mpv_unavailable", s"Could not start mpv binary '${cmd.headOption.getOrElse("mpv")}': ${e.getMessage}")
      proc.getOutputStream.close()
      new MpvProcessHandle:
        override def pid: Long = proc.pid()
        override def isAlive: Boolean = proc.isAlive
        override def exitValue: Option[Int] = Option.when(!proc.isAlive)(try proc.exitValue() catch case _: Throwable => -1)
        override def onExit: CompletableFuture[Unit] = proc.onExit().thenApply(_ => ())
        override def inputStream: InputStream = proc.getInputStream
        override def destroy(): Unit = proc.destroy()
        override def destroyForcibly(): Unit =
          Using.resource(proc.toHandle.descendants())(_.iterator().asScala.toVector.foreach(h => if h.isAlive then h.destroyForcibly()))
          if proc.isAlive then proc.destroyForcibly()

final class MpvService private (
    grootHome: Path,
    entries: Ref[IO, Map[String, MpvService.ManagedInstance]],
    gate: Semaphore[IO],
    config: IO[MpvConfig],
    launcher: MpvProcessLauncher,
    streams: BlockingStreamPool,
    listeners: ConcurrentHashMap[String, CopyOnWriteArrayList[MpvInstanceEvent => Unit]]
):
  import MpvService.*

  private[groot] def subscribe(instanceName: String, listener: MpvInstanceEvent => Unit): IO[IO[Unit]] = IO {
    val list = listeners.computeIfAbsent(instanceName, _ => new CopyOnWriteArrayList[MpvInstanceEvent => Unit]())
    list.add(listener)
    IO { val _ = list.remove(listener) }
  }

  private def notifyListeners(ev: MpvInstanceEvent): Unit =
    val name = ev match
      case MpvInstanceEvent.PropertyChanged(n, _, _) => n
      case MpvInstanceEvent.FileLoaded(n)            => n
      case MpvInstanceEvent.EndFile(n, _, _)         => n
      case MpvInstanceEvent.Exited(n, _)             => n
    val list = listeners.get(name)
    if list != null then
      list.iterator().asScala.foreach { fn =>
        try fn(ev) catch case _: Throwable => ()
      }

  def play(req: MpvPlayRequest): IO[MpvInstanceStatus] =
    val normalizedEntries: Vector[(String, Map[String, String])] =
      req.items.map { item =>
        val perFile = scala.collection.mutable.LinkedHashMap.from(item.options)
        item.title.map(_.trim).filter(_.nonEmpty).foreach(t => perFile.put("force-media-title", t))
        item.decryptionKey.map(_.trim.toLowerCase(java.util.Locale.ROOT)).filter(_.nonEmpty).foreach { hex =>
          val existingLavf = perFile.get("demuxer-lavf-o").filter(_.nonEmpty)
          val nextLavf = existingLavf.fold(s"decryption_key=$hex")(prev => s"$prev,decryption_key=$hex")
          perFile.put("demuxer-lavf-o", nextLavf)
        }
        item.ytdl.orElse(Option.when(!req.ytdl)(false)).foreach { y =>
          perFile.put("ytdl", if y then "yes" else "no")
        }
        (item.url.trim, perFile.toMap)
      }
    if normalizedEntries.isEmpty || normalizedEntries.size > 256 then
      IO.raiseError(MpvFailure("invalid_mpv", "Provide 1..256 media entries in items"))
    else
      gate.permit.use { _ =>
        for
          cfg <- config
          ipcTimeout = Contracts.parseDuration(cfg.ipcTimeout)
          stopTimeout = Contracts.parseDuration(cfg.stopTimeout)
          current <- entries.get
          reusableOpt <- current.get(req.name) match
            case Some(existing) if existing.isAlive && existing.ipc.isOpen && existing.video == req.video =>
              IO.pure(Some(existing))
            case Some(existing) =>
              stopManaged(existing, force = false, ipcTimeout, stopTimeout).as(None)
            case None =>
              IO.pure(None)
          inst <- reusableOpt match
            case Some(existing) => IO.pure(existing)
            case None =>
              for
                afterClean <- entries.get
                activeCount = afterClean.values.count(_.isAlive)
                _ <- IO.raiseWhen(activeCount >= cfg.maxInstances)(
                  MpvFailure("mpv_conflict", s"Maximum active mpv instances (${cfg.maxInstances}) reached")
                )
                fresh <- launchInstance(req, cfg, ipcTimeout)
                _ <- entries.update(_ + (req.name -> fresh))
              yield fresh
          _ <- applyPlayCommands(inst, req, normalizedEntries, ipcTimeout)
        yield inst.snapshot(includeLogs = false)
      }

  def control(opts: MpvControlOptions): IO[MpvInstanceStatus] =
    if !opts.name.matches(MpvValidation.NamePattern) then
      IO.raiseError(MpvFailure("invalid_mpv", s"Invalid mpv instance name '${opts.name}'"))
    else if opts.isEmpty then
      IO.raiseError(MpvFailure("invalid_mpv", "At least one control parameter (paused, muted, volume, speed, seek, loop, playlistStep, audioTrack, subTrack, osdText) must be provided"))
    else if opts.speed.exists(s => !s.isFinite || s < 0.25 || s > 4.0) then
      IO.raiseError(MpvFailure("invalid_mpv", "speed must be in 0.25..4.0"))
    else if opts.audioTrack.exists(_ < 0) || opts.subTrack.exists(_ < 0) then
      IO.raiseError(MpvFailure("invalid_mpv", "audioTrack and subTrack must be >= 0 (0 disables track)"))
    else
      for
        seekSpecOpt <- opts.seek.traverse(s => IO.fromEither(MpvValidation.parseSeek(s).left.map(MpvFailure("invalid_mpv", _))))
        volSpecOpt <- opts.volume.traverse(v => IO.fromEither(MpvValidation.parseVolume(v, 150.0).left.map(MpvFailure("invalid_mpv", _))))
        cfg <- config
        ipcTimeout = Contracts.parseDuration(cfg.ipcTimeout)
        inst <- requireLive(opts.name)
        _ <- opts.paused.traverse_ { p =>
          inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("pause"), Json.fromBoolean(p)), ipcTimeout) *>
            IO { inst.paused = p }
        }
        _ <- opts.muted.traverse_ { m =>
          inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("mute"), Json.fromBoolean(m)), ipcTimeout) *>
            IO { inst.muted = m }
        }
        _ <- volSpecOpt.traverse_ { spec =>
          val targetVol = spec match
            case MpvValidation.VolumeSpec.Absolute(v) => v
            case MpvValidation.VolumeSpec.Relative(d) => math.max(0.0, math.min(150.0, inst.volume + d))
          inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("volume"), Json.fromDoubleOrNull(targetVol)), ipcTimeout) *>
            IO { inst.volume = targetVol }
        }
        _ <- opts.speed.traverse_ { s =>
          inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("speed"), Json.fromDoubleOrNull(s)), ipcTimeout) *>
            IO { inst.speed = s }
        }
        _ <- opts.loop.traverse_ { lp =>
          applyLoopMode(inst, lp, ipcTimeout)
        }
        _ <- opts.audioTrack.traverse_ { aid =>
          val v = if aid == 0 then Json.fromString("no") else Json.fromInt(aid)
          inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("aid"), v), ipcTimeout).void
        }
        _ <- opts.subTrack.traverse_ { sid =>
          val v = if sid == 0 then Json.fromString("no") else Json.fromInt(sid)
          inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("sid"), v), ipcTimeout).void
        }
        _ <- opts.playlistStep.traverse_ {
          case MpvPlaylistStep.next =>
            inst.ipc.commandChecked(Vector(Json.fromString("playlist-next"), Json.fromString("weak")), ipcTimeout).void
          case MpvPlaylistStep.previous =>
            inst.ipc.commandChecked(Vector(Json.fromString("playlist-prev"), Json.fromString("weak")), ipcTimeout).void
        }
        _ <- seekSpecOpt.traverse_ {
          case MpvValidation.SeekSpec.Relative(delta) =>
            inst.ipc.commandChecked(
              Vector(Json.fromString("seek"), Json.fromDoubleOrNull(delta), Json.fromString("relative")),
              ipcTimeout
            ) *> IO { inst.positionSec = math.max(0.0, inst.positionSec + delta) }
          case MpvValidation.SeekSpec.Absolute(target) =>
            inst.ipc.commandChecked(
              Vector(Json.fromString("seek"), Json.fromDoubleOrNull(target), Json.fromString("absolute")),
              ipcTimeout
            ) *> IO { inst.positionSec = math.max(0.0, target) }
        }
        _ <- opts.osdText.map(_.trim).filter(_.nonEmpty).traverse_ { text =>
          inst.ipc.commandChecked(
            Vector(Json.fromString("show-text"), Json.fromString(text), Json.fromInt(opts.osdDurationMs)),
            ipcTimeout
          ).void
        }
      yield inst.snapshot(includeLogs = false)

  def status(
      name: String = "main",
      includeTracks: Boolean = false,
      includePlaylist: Boolean = false,
      includeLogs: Boolean = false
  ): IO[MpvInstanceStatus] =
    for
      cfg <- config
      ipcTimeout = Contracts.parseDuration(cfg.ipcTimeout)
      inst <- requireLive(name)
      _ <- refreshConIdIfNeeded(inst, cfg)
      tracksOpt <-
        if includeTracks then
          inst.ipc
            .commandChecked(Vector(Json.fromString("get_property"), Json.fromString("track-list")), ipcTimeout)
            .map(j => Some(parseTracks(j)))
            .recover(_ => Some(Vector.empty))
        else IO.pure(None)
      playlistOpt <-
        if includePlaylist then
          inst.ipc
            .commandChecked(Vector(Json.fromString("get_property"), Json.fromString("playlist")), ipcTimeout)
            .map(j => Some(parsePlaylist(j)))
            .recover(_ => Some(Vector.empty))
        else IO.pure(None)
    yield inst.snapshot(includeLogs = includeLogs).copy(tracks = tracksOpt, playlist = playlistOpt)

  def list(includeLogs: Boolean = false): IO[Vector[MpvInstanceStatus]] =
    for
      cfg <- config
      map <- entries.get
      alive = map.values.toVector.filter(_.isAlive).sortBy(_.name)
      _ <-
        if alive.exists(i => i.video && i.conId.isEmpty) then refreshAllConIds(alive, cfg)
        else IO.unit
    yield alive.map(_.snapshot(includeLogs = includeLogs))

  def stop(name: String = "main", force: Boolean = false): IO[MpvInstanceStatus] =
    gate.permit.use { _ =>
      for
        cfg <- config
        ipcTimeout = Contracts.parseDuration(cfg.ipcTimeout)
        stopTimeout = Contracts.parseDuration(cfg.stopTimeout)
        current <- entries.get
        inst <- current.get(name).liftTo[IO](MpvFailure("mpv_not_found", s"Unknown mpv instance: $name"))
        snap <- stopManaged(inst, force, ipcTimeout, stopTimeout)
        _ <- entries.update(_ - name)
      yield snap
    }

  def ipc(name: String, req: MpvIpcRequest): IO[MpvIpcResult] =
    for
      cfg <- config
      ipcTimeout = Contracts.parseDuration(cfg.ipcTimeout)
      inst <- requireLive(name)
      raw <- inst.ipc.request(req.command, ipcTimeout)
      err = raw.hcursor.get[String]("error").getOrElse("success")
      data = raw.hcursor.get[Json]("data").getOrElse(Json.Null)
    yield MpvIpcResult(name = name, error = err, data = data)

  private def requireLive(name: String): IO[MpvInstance] =
    entries.get.flatMap { map =>
      map.get(name).filter(_.isAlive) match
        case Some(inst) => IO.pure(inst)
        case None       => IO.raiseError(MpvFailure("mpv_not_found", s"No running mpv instance named '$name'"))
    }

  private type MpvInstance = ManagedInstance

  private def closeAll: IO[Unit] =
    config.attempt.flatMap { cfgEither =>
      val ipcTimeout = cfgEither.toOption.map(c => Contracts.parseDuration(c.ipcTimeout)).getOrElse(2.seconds)
      val stopTimeout = cfgEither.toOption.map(c => Contracts.parseDuration(c.stopTimeout)).getOrElse(2.seconds)
      entries.get.flatMap { map =>
        map.values.toVector.parTraverse_(inst => stopManaged(inst, force = false, ipcTimeout, stopTimeout).attempt.void)
      } *> entries.set(Map.empty)
    }

  private def stopManaged(
      inst: ManagedInstance,
      force: Boolean,
      ipcTimeout: FiniteDuration,
      stopTimeout: FiniteDuration
  ): IO[MpvInstanceStatus] =
    IO.uncancelable { _ =>
      val quitIpc =
        if !force && inst.isAlive && inst.ipc.isOpen then
          inst.ipc.request(Vector(Json.fromString("quit")), ipcTimeout.min(500.millis)).attempt.void
        else IO.unit
      for
        _ <- quitIpc
        _ <- IO.blocking(inst.ipc.close())
        _ <-
          if !inst.isAlive then IO.unit
          else if force then IO.blocking(inst.process.destroyForcibly())
          else
            IO.blocking(inst.process.destroy()) *>
              IO.fromCompletableFuture(IO(inst.process.onExit.copy())).timeoutTo(
                stopTimeout,
                IO.blocking(inst.process.destroyForcibly())
              )
        _ <- IO.fromCompletableFuture(IO(inst.process.onExit.copy())).timeoutTo(1.second, IO.unit)
        _ <- IO.blocking { try Files.deleteIfExists(inst.socketPath) catch case _: Throwable => () }
      yield inst.markExitedSnapshot()
    }

  private def launchInstance(
      req: MpvPlayRequest,
      cfg: MpvConfig,
      ipcTimeout: FiniteDuration
  ): IO[ManagedInstance] =
    for
      sockPath <- IO.blocking(resolveSocketPath(grootHome, req.name))
      _ <- IO.blocking {
        Option(sockPath.getParent).foreach(p => Files.createDirectories(p))
        Files.deleteIfExists(sockPath)
      }
      launched <- IO.blocking {
        val swaySockOpt = SwayIpc.discoverSocket(cfg.swaySocketPath)
        val wlOpt = SwayIpc.resolveWaylandDisplay(cfg.waylandDisplay, swaySockOpt)
        val x11Opt = SwayIpc.resolveX11Display(cfg.x11Display)
        if req.video && wlOpt.isEmpty && x11Opt.isEmpty then
          throw MpvFailure("mpv_unavailable", "No graphical display (Wayland or X11) found for video=true; pass video=false for headless audio or start Sway")

        val initVol = req.volume.getOrElse(cfg.defaultVolume)
        val winClassOpt = Option.when(req.video)(MpvValidation.windowClassFor(req.name))
        val args = buildCommandArgs(
          binary = cfg.binary.trim,
          name = req.name,
          socketPath = sockPath,
          video = req.video,
          ytdl = req.ytdl,
          initialVolume = initVol
        )

        val envMap = scala.collection.mutable.Map.empty[String, String]
        wlOpt.foreach { (rtOpt, wl) =>
          envMap.put("WAYLAND_DISPLAY", wl)
          rtOpt.foreach(rt => envMap.put("XDG_RUNTIME_DIR", rt.toString))
        }
        x11Opt.foreach(d => envMap.put("DISPLAY", d))
        winClassOpt.foreach(wc => envMap.put("GROOT_WINDOW_CLASS", wc))
        envMap.put("GROOT_MPV_NAME", req.name)

        val handle = launcher.start(args, envMap.toMap)
        (handle, swaySockOpt, winClassOpt, initVol)
      }
      (procHandle, swaySockOpt, winClassOpt, initVol) = launched
      startedAt = Instant.now().toString
      holder = new Array[ManagedInstance](1)
      onExitIO = IO.fromCompletableFuture(IO(procHandle.onExit.copy()))
      logPump = startLogReader(req.name, procHandle.inputStream, cfg.maxLogLines, streams)
      ipcClient <- MpvIpcClient
        .connect(
          instanceName = req.name,
          socketPath = sockPath,
          onExit = onExitIO,
          timeout = ipcTimeout,
          streams = streams,
          onEvent = ev => {
            val inst = holder(0)
            if inst != null then inst.applyEvent(ev)
            notifyListeners(ev)
          }
        )
        .onError { _ =>
          IO.blocking {
            try procHandle.destroyForcibly() catch case _: Throwable => ()
            try Files.deleteIfExists(sockPath) catch case _: Throwable => ()
          }.flatMap { _ =>
            if !procHandle.isAlive then
              IO.sleep(40.millis) *> IO.blocking {
                val tail = logPump.snapshot().takeRight(8).mkString(" | ")
                val detail = if tail.nonEmpty then s": $tail" else ""
                throw MpvFailure(
                  "mpv_start_failed",
                  s"mpv instance '${req.name}' exited prematurely (code ${procHandle.exitValue.getOrElse(-1)})$detail"
                )
              }
            else IO.unit
          }
        }
      inst <- IO.blocking {
        val m = new ManagedInstance(
          name = req.name,
          windowClass = winClassOpt,
          video = req.video,
          socketPath = sockPath,
          process = procHandle,
          ipc = ipcClient,
          startedAt = startedAt,
          logBuffer = logPump,
          initialVolume = initVol.toDouble
        )
        holder(0) = m
        procHandle.onExit.thenRun(() => {
          ipcClient.close()
          try Files.deleteIfExists(sockPath) catch case _: Throwable => ()
          val code = procHandle.exitValue.getOrElse(0)
          m.markExitedSnapshot()
          notifyListeners(MpvInstanceEvent.Exited(req.name, code))
        })
        m
      }
      _ <- (swaySockOpt, winClassOpt) match
        case (Some(swaySock), Some(winClass)) if req.waitWindowMs > 0 && Files.exists(swaySock) =>
          val pid = procHandle.pid
          SwayIpc
            .awaitWindow(
              socketPath = swaySock,
              predicate = w => matchesSwayWindow(winClass, pid, w),
              budget = req.waitWindowMs.millis
            )
            .flatMap {
              case Some(w) => IO { inst.conId = Some(w.conId) }
              case None    => IO.unit
            }
            .recover(_ => ())
        case _ => IO.unit
    yield inst

  private def applyPlayCommands(
      inst: ManagedInstance,
      req: MpvPlayRequest,
      entries: Vector[(String, Map[String, String])],
      ipcTimeout: FiniteDuration
  ): IO[Unit] =
    val cleanUrls = entries.map(_._1)
    val itemOptions = entries.map(_._2)
    val biliTarget = req.ytdl && cleanUrls.exists(isBilibiliUrl)
    val biliProfileDir = grootHome.resolve("chrome").resolve("instances").resolve("bilibili").resolve("profile")
    val autoBiliCookies = biliTarget && Files.isRegularFile(biliProfileDir.resolve("Default").resolve("Cookies"))
    val effectiveUa = req.userAgent.map(_.trim).filter(_.nonEmpty).orElse(
      Option.when(biliTarget)("Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Safari/537.36")
    )
    val effectiveHeaders =
      if biliTarget && !req.headers.keys.exists(_.equalsIgnoreCase("referer")) then
        req.headers + ("Referer" -> "https://www.bilibili.com/")
      else req.headers
    for
      _ <- inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("ytdl"), Json.fromBoolean(req.ytdl)), ipcTimeout)
      _ <-
        if autoBiliCookies then
          inst.ipc.commandChecked(
            Vector(
              Json.fromString("set_property"),
              Json.fromString("ytdl-raw-options"),
              Json.fromString(s"cookies-from-browser=chromium:${biliProfileDir.toAbsolutePath.normalize()}")
            ),
            ipcTimeout
          ) *> IO { inst.autoBiliCookiesApplied = true }
        else if !req.append && inst.autoBiliCookiesApplied then
          inst.ipc.commandChecked(
            Vector(Json.fromString("set_property"), Json.fromString("ytdl-raw-options"), Json.fromString("")),
            ipcTimeout
          ) *> IO { inst.autoBiliCookiesApplied = false }
        else IO.unit
      _ <- effectiveUa.traverse_ { ua =>
        inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("user-agent"), Json.fromString(ua)), ipcTimeout)
      }
      _ <-
        if !req.append || effectiveHeaders.nonEmpty then
          val headerLines = effectiveHeaders.toVector.map((k, v) => Json.fromString(s"${k.trim}: ${v.trim}"))
          inst.ipc.commandChecked(
            Vector(Json.fromString("set_property"), Json.fromString("http-header-fields"), Json.fromValues(headerLines)),
            ipcTimeout
          ).void
        else IO.unit
      _ <-
        if !req.append || req.title.isDefined then
          val forced = req.title.map(_.trim).getOrElse("")
          inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("force-media-title"), Json.fromString(forced)), ipcTimeout) *>
            IO {
              inst.title = req.title.map(_.trim).orElse(req.items.headOption.flatMap(_.title).map(_.trim).filter(_.nonEmpty))
            }
        else IO.unit
      _ <- req.volume.traverse_ { v =>
        inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("volume"), Json.fromInt(v)), ipcTimeout) *>
          IO { inst.volume = v.toDouble }
      }
      _ <- req.muted.traverse_ { m =>
        inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("mute"), Json.fromBoolean(m)), ipcTimeout) *>
          IO { inst.muted = m }
      }
      _ <- req.speed.traverse_ { s =>
        inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("speed"), Json.fromDoubleOrNull(s)), ipcTimeout) *>
          IO { inst.speed = s }
      }
      _ <- req.loop.traverse_(lp => applyLoopMode(inst, lp, ipcTimeout))
      _ <- req.startSec match
        case Some(sec) if sec > 0.0 =>
          IO { inst.ipc.resetStartOnLoad = true } *>
            inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("start"), Json.fromString(s"+$sec")), ipcTimeout).void
        case _ =>
          IO { inst.ipc.resetStartOnLoad = false } *>
            inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("start"), Json.fromString("none")), ipcTimeout).void
      _ <- IO { inst.ipc.pendingSubFile = req.subFile.map(_.trim).filter(_.nonEmpty) }
      firstMode = if req.append then "append-play" else "replace"
      _ <- IO {
        if !req.append then
          inst.loading = true
          inst.path = Some(cleanUrls.head)
          inst.positionSec = req.startSec.getOrElse(0.0)
          inst.playlistCount = cleanUrls.size
          inst.playlistPos = 0
        else
          inst.playlistCount = inst.playlistCount + cleanUrls.size
      }
      _ <- inst.ipc.commandChecked(
        buildLoadfileCommand(cleanUrls.head, firstMode, itemOptions.headOption.getOrElse(Map.empty)),
        ipcTimeout
      )
      _ <- cleanUrls.tail.zipWithIndex.traverse_ { (u, idx) =>
        val opts = itemOptions.lift(idx + 1).getOrElse(Map.empty)
        inst.ipc.commandChecked(
          buildLoadfileCommand(u, "append", opts),
          ipcTimeout
        )
      }
      _ <-
        if !req.append then
          inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("pause"), Json.fromBoolean(false)), ipcTimeout) *>
            IO { inst.paused = false }
        else IO.unit
    yield ()

  private def buildLoadfileCommand(url: String, mode: String, perFileOpts: Map[String, String]): Vector[Json] =
    if perFileOpts.isEmpty then
      Vector(Json.fromString("loadfile"), Json.fromString(url), Json.fromString(mode))
    else
      Vector(
        Json.fromString("loadfile"),
        Json.fromString(url),
        Json.fromString(mode),
        Json.fromInt(-1),
        Json.obj(perFileOpts.toSeq.map((k, v) => k -> Json.fromString(v))*)
      )

  private def applyLoopMode(inst: ManagedInstance, mode: MpvLoopMode, ipcTimeout: FiniteDuration): IO[Unit] =
    val (loopFile, loopPlaylist) = mode match
      case MpvLoopMode.none     => ("no", "no")
      case MpvLoopMode.track    => ("inf", "no")
      case MpvLoopMode.playlist => ("no", "inf")
    inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("loop-file"), Json.fromString(loopFile)), ipcTimeout) *>
      inst.ipc.commandChecked(Vector(Json.fromString("set_property"), Json.fromString("loop-playlist"), Json.fromString(loopPlaylist)), ipcTimeout) *>
      IO { inst.loop = mode }

  private def refreshConIdIfNeeded(inst: ManagedInstance, cfg: MpvConfig): IO[Unit] =
    (inst.windowClass, Option.when(inst.video && inst.conId.isEmpty)(())).tupled match
      case Some((winClass, _)) =>
        IO.blocking(SwayIpc.discoverSocket(cfg.swaySocketPath)).flatMap {
          case Some(sock) if Files.exists(sock) =>
            SwayIpc
              .request(sock, SwayIpc.MsgGetTree, "", 2.seconds)
              .map(SwayIpc.parseTreeWindows)
              .flatMap { wins =>
                IO {
                  wins.find(w => matchesSwayWindow(winClass, inst.process.pid, w)).foreach(w => inst.conId = Some(w.conId))
                }
              }
              .recover(_ => ())
          case _ => IO.unit
        }
      case None => IO.unit

  private def refreshAllConIds(instances: Vector[ManagedInstance], cfg: MpvConfig): IO[Unit] =
    IO.blocking(SwayIpc.discoverSocket(cfg.swaySocketPath)).flatMap {
      case Some(sock) if Files.exists(sock) =>
        SwayIpc
          .request(sock, SwayIpc.MsgGetTree, "", 2.seconds)
          .map(SwayIpc.parseTreeWindows)
          .flatMap { wins =>
            IO {
              instances.foreach { inst =>
                inst.windowClass.foreach { wc =>
                  wins.find(w => matchesSwayWindow(wc, inst.process.pid, w)).foreach(w => inst.conId = Some(w.conId))
                }
              }
            }
          }
          .recover(_ => ())
      case _ => IO.unit
    }

object MpvService:
  private final case class SharedHandle(service: MpvService, close: IO[Unit], refCount: Int)
  private val sharedLock = new Object()
  private var sharedByHome = Map.empty[Path, SharedHandle]

  /** Shared ref-counted MpvService per ServerContext.home so `groot.mpv` and `groot.cast` coordinate directly in-process. */
  private[groot] def sharedResource(
      grootHome: Path,
      config: IO[MpvConfig],
      streams: BlockingStreamPool = BlockingStreamPool.shared
  ): Resource[IO, MpvService] =
    val key = grootHome.toAbsolutePath.normalize()
    Resource.make(
      IO.defer {
        sharedLock.synchronized {
          sharedByHome.get(key) match
            case Some(existing) =>
              sharedByHome = sharedByHome.updated(key, existing.copy(refCount = existing.refCount + 1))
              IO.pure(existing.service)
            case None =>
              createRaw(key, config, MpvProcessLauncher.System, streams).flatMap { (svc, closeIO) =>
                IO {
                  sharedLock.synchronized {
                    sharedByHome.get(key) match
                      case Some(raced) =>
                        sharedByHome = sharedByHome.updated(key, raced.copy(refCount = raced.refCount + 1))
                        (raced.service, Some(closeIO))
                      case None =>
                        sharedByHome = sharedByHome.updated(key, SharedHandle(svc, closeIO, 1))
                        (svc, None)
                  }
                }.flatMap {
                  case (winner, Some(discardClose)) => discardClose.attempt.as(winner)
                  case (winner, None)               => IO.pure(winner)
                }
              }
        }
      }
    ) { _ =>
      IO.defer {
        val toClose: Option[IO[Unit]] = sharedLock.synchronized {
          sharedByHome.get(key) match
            case Some(h) if h.refCount <= 1 =>
              sharedByHome = sharedByHome - key
              Some(h.close)
            case Some(h) =>
              sharedByHome = sharedByHome.updated(key, h.copy(refCount = h.refCount - 1))
              None
            case None => None
        }
        toClose.getOrElse(IO.unit)
      }
    }

  private[groot] def resource(
      grootHome: Path,
      config: IO[MpvConfig],
      launcher: MpvProcessLauncher = MpvProcessLauncher.System,
      streams: BlockingStreamPool = BlockingStreamPool.shared
  ): Resource[IO, MpvService] =
    Resource.make(createRaw(grootHome, config, launcher, streams))((_, closeIO) => closeIO).map(_._1)

  private def createRaw(
      grootHome: Path,
      config: IO[MpvConfig],
      launcher: MpvProcessLauncher,
      streams: BlockingStreamPool
  ): IO[(MpvService, IO[Unit])] =
    for
      entries <- Ref.of[IO, Map[String, ManagedInstance]](Map.empty)
      gate <- Semaphore[IO](1)
      listeners = new ConcurrentHashMap[String, CopyOnWriteArrayList[MpvInstanceEvent => Unit]]()
      svc = new MpvService(grootHome, entries, gate, config, launcher, streams, listeners)
    yield (svc, svc.closeAll)

  private[mpv] def buildCommandArgs(
      binary: String,
      name: String,
      socketPath: Path,
      video: Boolean,
      ytdl: Boolean,
      initialVolume: Int
  ): Vector[String] =
    val b = Vector.newBuilder[String]
    b += binary
    b += "--no-config"
    b += "--idle=yes"
    b += "--keep-open=no"
    b += (if ytdl then "--ytdl=yes" else "--ytdl=no")
    b += s"--volume=$initialVolume"
    b += s"--input-ipc-server=${socketPath.toString}"
    b += "--stream-lavf-o=reconnect=1,reconnect_streamed=1,reconnect_on_network_error=1,reconnect_delay_max=5"
    if video then
      val winClass = MpvValidation.windowClassFor(name)
      b += s"--wayland-app-id=$winClass"
      b += s"--x11-name=$winClass"
      b += "--force-window=immediate"
      b += "--fullscreen"
      b += "--hwdec=auto-safe"
      b += "--vo=gpu"
      b += "--osc=yes"
      b += "--osd-bar=yes"
      b += "--osd-font-size=36"
      b += "--osd-duration=2400"
      b += "--network-timeout=20"
      b += "--cache=yes"
      b += "--demuxer-max-bytes=128MiB"
    else
      b += "--vid=no"
      b += "--vo=null"
      b += "--force-window=no"
      b += "--audio-display=no"
    b.result()

  private def isBilibiliUrl(url: String): Boolean =
    val lower = url.toLowerCase(java.util.Locale.ROOT)
    lower.contains("bilibili.com/") || lower.contains("b23.tv/")

  private def resolveSocketPath(grootHome: Path, name: String): Path =
    val candidate = grootHome.toAbsolutePath.normalize().resolve("mpv").resolve(s"$name.sock")
    if candidate.toString.getBytes(UTF_8).length <= 96 then candidate
    else
      val digest = MessageDigest.getInstance("SHA-256").digest(grootHome.toAbsolutePath.toString.getBytes(UTF_8))
      val hex8 = digest.take(4).map(b => f"${b & 0xff}%02x").mkString
      val safeName = if name.length <= 40 then name else name.take(32)
      Path.of("/tmp", s"groot-mpv-$hex8-$safeName.sock")

  private def matchesSwayWindow(windowClass: String, pid: Long, w: SwayWindow): Boolean =
    w.appId.exists(_.equalsIgnoreCase(windowClass)) ||
      w.windowClass.exists(_.equalsIgnoreCase(windowClass)) ||
      w.pid.contains(pid)

  private def parseTracks(json: Json): Vector[MpvTrack] =
    json.asArray.getOrElse(Vector.empty).flatMap { item =>
      val c = item.hcursor
      for
        id <- c.get[Int]("id").toOption
        tpe <- c.get[String]("type").toOption
      yield MpvTrack(
        id = id,
        trackType = tpe,
        title = c.get[String]("title").toOption.filter(_.nonEmpty),
        lang = c.get[String]("lang").toOption.filter(_.nonEmpty),
        codec = c.get[String]("codec").toOption.filter(_.nonEmpty),
        selected = c.get[Boolean]("selected").getOrElse(false)
      )
    }

  private def parsePlaylist(json: Json): Vector[MpvPlaylistItem] =
    json.asArray.getOrElse(Vector.empty).zipWithIndex.flatMap { (item, idx) =>
      val c = item.hcursor
      c.get[String]("filename").toOption.map { fn =>
        MpvPlaylistItem(
          index = idx,
          filename = fn,
          title = c.get[String]("title").toOption.filter(_.nonEmpty),
          current = c.get[Boolean]("current").getOrElse(false),
          playing = c.get[Boolean]("playing").getOrElse(false)
        )
      }
    }

  private final class RingLogBuffer(maxLines: Int):
    private val buf = new ArrayDeque[String](math.min(maxLines, 64))
    def append(line: String): Unit = buf.synchronized {
      if buf.size() >= maxLines then buf.pollFirst()
      buf.addLast(line)
    }
    def snapshot(): Vector[String] = buf.synchronized {
      buf.iterator().asScala.toVector
    }

  private def startLogReader(
      instanceName: String,
      in: InputStream,
      maxLines: Int,
      streams: BlockingStreamPool
  ): RingLogBuffer =
    val ring = new RingLogBuffer(maxLines)
    val _ = streams.submit(s"mpv-log-$instanceName") {
      try
        val reader = new BufferedReader(new InputStreamReader(in, UTF_8))
        var line = reader.readLine()
        while line != null do
          ring.append(line)
          line = reader.readLine()
      catch case _: Throwable => ()
    }
    ring

  private final class ManagedInstance(
      val name: String,
      val windowClass: Option[String],
      val video: Boolean,
      val socketPath: Path,
      val process: MpvProcessHandle,
      val ipc: MpvIpcClient,
      val startedAt: String,
      logBuffer: RingLogBuffer,
      initialVolume: Double
  ):
    @volatile var conId: Option[Long] = None
    @volatile var loading: Boolean = false
    @volatile var exited: Boolean = false
    @volatile var title: Option[String] = None
    @volatile var path: Option[String] = None
    @volatile var positionSec: Double = 0.0
    @volatile var durationSec: Double = 0.0
    @volatile var paused: Boolean = false
    @volatile var coreIdle: Boolean = true
    @volatile var volume: Double = initialVolume
    @volatile var muted: Boolean = false
    @volatile var autoBiliCookiesApplied: Boolean = false
    @volatile var speed: Double = 1.0
    @volatile var loop: MpvLoopMode = MpvLoopMode.none
    @volatile var playlistPos: Int = -1
    @volatile var playlistCount: Int = 0

    def isAlive: Boolean = !exited && process.isAlive

    def applyEvent(ev: MpvInstanceEvent): Unit = ev match
      case MpvInstanceEvent.PropertyChanged(_, prop, data) =>
        prop match
          case "time-pos" =>
            data.asNumber.map(_.toDouble).filter(_.isFinite).foreach { pos =>
              positionSec = math.max(0.0, pos)
              if pos > 0.0 then loading = false
            }
          case "duration" =>
            data.asNumber.map(_.toDouble).filter(d => d.isFinite && d >= 0.0).foreach(durationSec = _)
          case "pause" =>
            data.asBoolean.foreach(paused = _)
          case "core-idle" =>
            data.asBoolean.foreach(coreIdle = _)
          case "volume" =>
            data.asNumber.map(_.toDouble).filter(_.isFinite).foreach(v => volume = math.max(0.0, v))
          case "mute" =>
            data.asBoolean.foreach(muted = _)
          case "speed" =>
            data.asNumber.map(_.toDouble).filter(s => s.isFinite && s > 0.0).foreach(speed = _)
          case "media-title" =>
            data.asString.map(_.trim).filter(_.nonEmpty).foreach(t => title = Some(t))
          case "path" =>
            data.asString.map(_.trim).filter(_.nonEmpty).foreach(p => path = Some(p))
          case "playlist-pos" =>
            data.asNumber.flatMap(_.toInt).foreach(playlistPos = _)
          case "playlist-count" =>
            data.asNumber.flatMap(_.toInt).foreach(playlistCount = _)
          case _ => ()
      case MpvInstanceEvent.FileLoaded(_) =>
        loading = false
      case MpvInstanceEvent.EndFile(_, reason, _) =>
        if reason == "eof" || reason == "stop" || reason == "quit" then loading = false
      case MpvInstanceEvent.Exited(_, _) =>
        exited = true

    def currentState: String =
      if !isAlive then "exited"
      else if loading then "loading"
      else if paused && path.isDefined then "paused"
      else if path.isDefined && (!coreIdle || !paused) then "playing"
      else "idle"

    def markExitedSnapshot(): MpvInstanceStatus =
      exited = true
      snapshot(includeLogs = false)

    def snapshot(includeLogs: Boolean): MpvInstanceStatus =
      val alive = isAlive
      MpvInstanceStatus(
        name = name,
        windowClass = windowClass,
        video = video,
        state = if alive then currentState else "exited",
        pid = Option.when(alive)(process.pid),
        conId = conId,
        title = title,
        path = path,
        positionSec = positionSec,
        durationSec = durationSec,
        paused = paused,
        volume = volume,
        muted = muted,
        speed = speed,
        loop = loop,
        playlistPos = playlistPos,
        playlistCount = playlistCount,
        startedAt = startedAt,
        recentLogs = Option.when(includeLogs)(logBuffer.snapshot())
      )
