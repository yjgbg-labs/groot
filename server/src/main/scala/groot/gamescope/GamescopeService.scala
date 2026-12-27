package groot.gamescope

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import framework.validation.Contracts
import groot.BlockingStreamPool
import groot.sway.{SwayIpc, SwayWindow}
import java.io.{BufferedReader, InputStreamReader}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.ArrayDeque
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Using

final class GamescopeService private (
    entries: Ref[IO, Map[String, GamescopeService.ManagedEntry]],
    gate: Semaphore[IO],
    config: IO[GamescopeConfig],
    streams: BlockingStreamPool
):
  import GamescopeService.*

  def start(req: GamescopeStartRequest): IO[GamescopeInstance] =
    for
      cwdOpt <- IO.blocking {
        req.cwd.map(_.trim).filter(_.nonEmpty).map { raw =>
          val p = Path.of(raw).toAbsolutePath.normalize()
          if !Files.isDirectory(p) then
            throw GamescopeFailure("invalid_gamescope", s"cwd does not exist or is not a directory: $p")
          p
        }
      }
      result <- gate.permit.use { _ =>
        for
          cfg <- config
          current <- entries.get
          existingOpt = current.get(req.name)
          _ <- existingOpt match
            case Some(existing) if existing.isAlive =>
              if !req.replace then
                IO.raiseError(GamescopeFailure("gamescope_conflict", s"Gamescope instance '${req.name}' is already running; pass replace=true or stop it first"))
              else stopEntry(existing, force = false, Contracts.parseDuration(cfg.stopTimeout)).void
            case _ => IO.unit
          afterStop <- entries.get
          activeCount = afterStop.values.count(_.isAlive)
          _ <- IO.raiseWhen(activeCount >= cfg.maxInstances)(
            GamescopeFailure("gamescope_conflict", s"Maximum active gamescope instances (${cfg.maxInstances}) reached")
          )
          launched <- launchProcess(req, cwdOpt, cfg)
          (entry, sockOpt) = launched
          _ <- entries.update { map =>
            pruneExited(map + (req.name -> entry), cfg.maxInstances)
          }
          awaited <- waitInitialWindowOrCrash(entry, sockOpt, req.waitWindowMs)
        yield awaited
      }
    yield result

  def list(includeExited: Boolean = false, includeLogs: Boolean = false): IO[Vector[GamescopeInstance]] =
    for
      cfg <- config
      map <- entries.get
      selected = map.values.toVector
        .filter(e => includeExited || e.isAlive)
        .sortBy(_.name)
      swayWins <- IO.blocking(SwayIpc.discoverSocket(cfg.swaySocketPath)).flatMap {
        case Some(sock) if selected.exists(_.isAlive) && Files.exists(sock) =>
          SwayIpc.request(sock, SwayIpc.MsgGetTree, "", 2.seconds).map(SwayIpc.parseTreeWindows).recover(_ => Vector.empty)
        case _ => IO.pure(Vector.empty[SwayWindow])
      }
      snapshots <- IO.blocking {
        selected.map { e =>
          if e.isAlive then
            findMatchingWindow(e, swayWins).foreach(w => e.conId = Some(w.conId))
          e.snapshot(includeLogs)
        }
      }
    yield snapshots

  def signal(name: String, action: GamescopeSignalAction): IO[GamescopeInstance] =
    gate.permit.use { _ =>
      entries.get.flatMap(_.get(name).liftTo[IO](GamescopeFailure("gamescope_not_found", s"Unknown gamescope instance: $name"))).flatMap { entry =>
        if !entry.isAlive then
          IO.raiseError(GamescopeFailure("gamescope_conflict", s"Gamescope instance '$name' has already exited"))
        else
          IO.blocking {
            action match
              case GamescopeSignalAction.freeze =>
                // Stop parent first, then re-scan descendants so newly forked children cannot escape.
                sendPosixSignal("STOP", Vector(entry.handle.pid()))
                val desc1 = collectDescendantPids(entry.handle)
                sendPosixSignal("STOP", desc1)
                val desc2 = collectDescendantPids(entry.handle).filterNot(desc1.toSet)
                if desc2.nonEmpty then sendPosixSignal("STOP", desc2)
                entry.frozen = true
              case GamescopeSignalAction.resume =>
                val all = entry.handle.pid() +: collectDescendantPids(entry.handle)
                sendPosixSignal("CONT", all)
                entry.frozen = false
            entry.snapshot(includeLogs = false)
          }
      }
    }

  def stop(name: String, force: Boolean = false): IO[GamescopeInstance] =
    gate.permit.use { _ =>
      for
        cfg <- config
        entry <- entries.get.flatMap(_.get(name).liftTo[IO](GamescopeFailure("gamescope_not_found", s"Unknown gamescope instance: $name")))
        snap <- stopEntry(entry, force, Contracts.parseDuration(cfg.stopTimeout))
      yield snap
    }

  private def closeAll: IO[Unit] =
    config.attempt.flatMap { cfgEither =>
      val timeout = cfgEither.toOption.map(c => Contracts.parseDuration(c.stopTimeout)).getOrElse(3.seconds)
      entries.get.flatMap { map =>
        map.values.toVector.filter(_.isAlive).parTraverse_(e => stopEntry(e, force = false, timeout).attempt.void)
      }
    }

  private def stopEntry(entry: ManagedEntry, force: Boolean, timeout: FiniteDuration): IO[GamescopeInstance] =
    IO.uncancelable { _ =>
      if !entry.isAlive then IO.blocking(entry.markExitedSnapshot())
      else
        for
          allHandles <- IO.blocking {
            if entry.frozen then
              val pids = entry.handle.pid() +: collectDescendantPids(entry.handle)
              try sendPosixSignal("CONT", pids) catch case _: Throwable => ()
              entry.frozen = false
            val desc = Using.resource(entry.handle.descendants())(_.iterator().asScala.toVector)
            desc :+ entry.handle
          }
          _ <-
            if force then IO.blocking(allHandles.reverse.foreach(h => if h.isAlive then h.destroyForcibly()))
            else
              IO.blocking(allHandles.reverse.foreach(h => if h.isAlive then h.destroy())) *>
                IO.fromCompletableFuture(IO(entry.process.onExit())).void.timeoutTo(timeout, IO.unit) *>
                IO.blocking {
                  val remaining = Using.resource(entry.handle.descendants())(_.iterator().asScala.toVector) ++ allHandles
                  remaining.distinctBy(_.pid()).reverse.foreach(h => if h.isAlive then h.destroyForcibly())
                }
          _ <- IO.fromCompletableFuture(IO(entry.process.onExit())).void.timeoutTo(2.seconds, IO.unit)
          snap <- IO.blocking(entry.markExitedSnapshot())
        yield snap
    }

  private def launchProcess(
      req: GamescopeStartRequest,
      cwdOpt: Option[Path],
      cfg: GamescopeConfig
  ): IO[(ManagedEntry, Option[Path])] = IO.blocking {
    val sockOpt = SwayIpc.discoverSocket(cfg.swaySocketPath)
    val wlOpt = SwayIpc.resolveWaylandDisplay(cfg.waylandDisplay, sockOpt)
    val x11Opt = SwayIpc.resolveX11Display(cfg.x11Display)

    req.backend match
      case GamescopeBackend.wayland if wlOpt.isEmpty =>
        throw GamescopeFailure("gamescope_unavailable", "No Wayland display found for backend=wayland; start Sway or configure gamescope.waylandDisplay")
      case GamescopeBackend.sdl | GamescopeBackend.auto if x11Opt.isEmpty && wlOpt.isEmpty =>
        throw GamescopeFailure("gamescope_unavailable", "No graphical session (X11 or Wayland) found; start Sway or configure gamescope.x11Display/waylandDisplay")
      case _ => ()

    val outW = req.outputWidth.getOrElse(cfg.defaultOutputWidth)
    val outH = req.outputHeight.getOrElse(cfg.defaultOutputHeight)
    val hideMs = req.hideCursorMs.getOrElse(cfg.defaultHideCursorMs)
    val winClass = GamescopeValidation.windowClassFor(req.name)
    val cmd = buildCommandArgs(cfg.binary.trim, req, outW, outH, hideMs)

    val pb = new ProcessBuilder(cmd.asJava).redirectErrorStream(true)
    cwdOpt.foreach(p => pb.directory(p.toFile))
    val env = pb.environment()

    wlOpt.foreach { (rtOpt, wl) =>
      env.put("WAYLAND_DISPLAY", wl)
      rtOpt.foreach(rt => env.put("XDG_RUNTIME_DIR", rt.toString))
    }
    x11Opt.foreach(d => env.put("DISPLAY", d))

    if req.backend == GamescopeBackend.sdl then
      if x11Opt.isDefined then env.put("SDL_VIDEODRIVER", "x11")
      else if wlOpt.isDefined then env.put("SDL_VIDEODRIVER", "wayland")

    // Apply user env overrides, then stamp authoritative container window class markers.
    req.env.foreach { (k, v) => env.put(k, v) }
    env.put("SDL_VIDEO_X11_WMCLASS", winClass)
    env.put("GROOT_WINDOW_CLASS", winClass)
    env.put("GROOT_GAMESCOPE_NAME", req.name)

    val proc =
      try pb.start()
      catch
        case e: java.io.IOException =>
          throw GamescopeFailure("gamescope_unavailable", s"Could not start gamescope binary '${cfg.binary.trim}': ${e.getMessage}")
    proc.getOutputStream.close()

    val startedAt = Instant.now().toString
    val entry = new ManagedEntry(
      name = req.name,
      windowClass = winClass,
      process = proc,
      startedAt = startedAt,
      command = req.command.trim,
      args = req.args,
      outputWidth = outW,
      outputHeight = outH,
      innerWidth = req.innerWidth,
      innerHeight = req.innerHeight,
      filter = req.filter,
      backend = req.backend,
      maxLogLines = cfg.maxLogLines
    )
    entry.startLogPump(streams)
    (entry, sockOpt)
  }

  private def waitInitialWindowOrCrash(
      entry: ManagedEntry,
      sockOpt: Option[Path],
      waitWindowMs: Int
  ): IO[GamescopeInstance] =
    val onExitIO: IO[Unit] = IO.fromCompletableFuture(IO(entry.process.onExit())).void
    def failExited: IO[GamescopeInstance] =
      IO.blocking(entry.awaitLogDrain(250)) *> IO.blocking {
        val snap = entry.markExitedSnapshot(includeLogs = true)
        val logsTail = snap.recentLogs.getOrElse(Vector.empty).takeRight(8).mkString(" | ")
        val detail = if logsTail.nonEmpty then s": $logsTail" else ""
        throw GamescopeFailure(
          "gamescope_start_failed",
          s"Gamescope instance '${entry.name}' exited prematurely (code ${snap.exitCode.getOrElse(-1)})$detail"
        )
      }

    sockOpt.filter(p => waitWindowMs > 0 && Files.exists(p)) match
      case Some(sock) =>
        val pid = entry.handle.pid()
        val watchIO = SwayIpc.awaitWindow(
          socketPath = sock,
          predicate = w => matchesWindow(entry.windowClass, pid, w),
          budget = waitWindowMs.millis
        )
        IO.race(onExitIO, watchIO).flatMap {
          case Left(_) => failExited
          case Right(Some(win)) =>
            IO.blocking {
              entry.conId = Some(win.conId)
              entry.snapshot(includeLogs = true)
            }
          case Right(None) =>
            if !entry.isAlive then failExited
            else IO.blocking(entry.snapshot(includeLogs = true))
        }
      case None =>
        IO.race(onExitIO, IO.sleep(40.millis)).flatMap {
          case Left(_) => failExited
          case Right(_) =>
            if !entry.isAlive then failExited
            else IO.blocking(entry.snapshot(includeLogs = true))
        }

object GamescopeService:
  private val registry = new java.util.concurrent.ConcurrentHashMap[Path, GamescopeService]()

  private[groot] def lookup(home: Path): Option[GamescopeService] =
    Option(registry.get(home.toAbsolutePath.normalize()))

  def resource(
      config: IO[GamescopeConfig],
      home: Option[Path] = None,
      streams: BlockingStreamPool = BlockingStreamPool.shared
  ): Resource[IO, GamescopeService] =
    for
      entries <- Resource.eval(Ref.of[IO, Map[String, ManagedEntry]](Map.empty))
      gate <- Resource.eval(Semaphore[IO](1))
      svc <- Resource.make(
        IO {
          val s = new GamescopeService(entries, gate, config, streams)
          home.foreach(h => registry.put(h.toAbsolutePath.normalize(), s))
          s
        }
      )(s =>
        IO(home.foreach(h => registry.remove(h.toAbsolutePath.normalize(), s))) *> s.closeAll
      )
    yield svc

  private[gamescope] def buildCommandArgs(
      binary: String,
      req: GamescopeStartRequest,
      outW: Int,
      outH: Int,
      hideCursorMs: Int
  ): Vector[String] =
    val b = Vector.newBuilder[String]
    b += binary
    b ++= Vector("-W", outW.toString, "-H", outH.toString)
    req.innerWidth.foreach(w => b ++= Vector("-w", w.toString))
    req.innerHeight.foreach(h => b ++= Vector("-h", h.toString))
    b ++= Vector("-S", req.scaler.toString, "-F", req.filter.toString)
    req.sharpness.foreach(s => b ++= Vector("--sharpness", s.toString))
    req.fpsLimit.foreach(r => b ++= Vector("-r", r.toString))
    req.unfocusedFpsLimit.foreach(o => b ++= Vector("-o", o.toString))
    if hideCursorMs > 0 then b ++= Vector("-C", hideCursorMs.toString)
    if req.exposeWayland then b += "--expose-wayland"
    if req.forceFullscreen then b += "--force-windows-fullscreen"
    if req.borderless then b += "-b"
    if req.steamIntegration then b += "-e"
    if req.backend != GamescopeBackend.auto then b ++= Vector("--backend", req.backend.toString)
    b += "--"
    b += req.command.trim
    b ++= req.args
    b.result()

  private def matchesWindow(windowClass: String, pid: Long, w: SwayWindow): Boolean =
    w.windowClass.exists(_.equalsIgnoreCase(windowClass)) ||
    w.appId.exists(_.equalsIgnoreCase(windowClass)) ||
    w.pid.contains(pid)

  private def findMatchingWindow(entry: ManagedEntry, windows: Vector[SwayWindow]): Option[SwayWindow] =
    val pid = entry.handle.pid()
    windows.find(w => matchesWindow(entry.windowClass, pid, w))

  private def pruneExited(map: Map[String, ManagedEntry], maxHistory: Int): Map[String, ManagedEntry] =
    val (alive, exited) = map.values.toVector.partition(_.isAlive)
    if exited.size <= maxHistory then map
    else
      val keptExited = exited.sortBy(e => e.endedAt.getOrElse(e.startedAt)).takeRight(maxHistory)
      (alive ++ keptExited).map(e => e.name -> e).toMap

  private def collectDescendantPids(root: ProcessHandle): Vector[Long] =
    Using.resource(root.descendants())(_.iterator().asScala.filter(_.isAlive).map(_.pid()).toVector)

  private def sendPosixSignal(sigName: String, pids: Seq[Long]): Unit =
    val valid = pids.filter(_ > 1).distinct
    if valid.nonEmpty then
      val cmd = Vector("kill", "-s", sigName) ++ valid.map(_.toString)
      val proc = new ProcessBuilder(cmd.asJava).redirectErrorStream(true).start()
      proc.getOutputStream.close()
      val out = new String(proc.getInputStream.readAllBytes(), UTF_8).trim
      val rc = proc.waitFor()
      if rc != 0 && valid.exists(p => ProcessHandle.of(p).toScala.exists(_.isAlive)) then
        throw GamescopeFailure("gamescope_signal_failed", s"kill -s $sigName failed (exit $rc)${if out.nonEmpty then s": $out" else ""}")

  private final class ManagedEntry(
      val name: String,
      val windowClass: String,
      val process: Process,
      val startedAt: String,
      val command: String,
      val args: Vector[String],
      val outputWidth: Int,
      val outputHeight: Int,
      val innerWidth: Option[Int],
      val innerHeight: Option[Int],
      val filter: GamescopeFilter,
      val backend: GamescopeBackend,
      maxLogLines: Int
  ):
    val handle: ProcessHandle = process.toHandle
    @volatile var frozen: Boolean = false
    @volatile var conId: Option[Long] = None
    @volatile var endedAt: Option[String] = None
    @volatile var exitCode: Option[Int] = None

    private val logs = new ArrayDeque[String](math.min(maxLogLines, 64))
    @volatile private var logFuture: java.util.concurrent.Future[?] = null

    process.onExit().thenAccept { p =>
      if endedAt.isEmpty then endedAt = Some(Instant.now().toString)
      exitCode = try Some(p.exitValue()) catch case _: Throwable => None
      frozen = false
    }

    def isAlive: Boolean = process.isAlive

    def startLogPump(streams: BlockingStreamPool): Unit =
      logFuture = streams.submit(s"gamescope-log-$name") {
        try
          val reader = new BufferedReader(new InputStreamReader(process.getInputStream, UTF_8))
          var line = reader.readLine()
          while line != null do
            val trimmed = if line.length > 1024 then line.substring(0, 1024) + "..." else line
            logs.synchronized {
              if logs.size() >= maxLogLines then logs.pollFirst()
              logs.addLast(trimmed)
            }
            line = reader.readLine()
        catch case _: Throwable => ()
      }

    def awaitLogDrain(maxWaitMs: Long): Unit =
      val f = logFuture
      if f != null then
        try { val _ = f.get(maxWaitMs, java.util.concurrent.TimeUnit.MILLISECONDS) }
        catch
          case _: InterruptedException => Thread.currentThread().interrupt()
          case _: Throwable            => ()

    private def snapshotLogs(): Vector[String] =
      logs.synchronized(logs.iterator().asScala.toVector)

    def markExitedSnapshot(includeLogs: Boolean = false): GamescopeInstance =
      if endedAt.isEmpty then endedAt = Some(Instant.now().toString)
      if exitCode.isEmpty && !process.isAlive then
        exitCode = try Some(process.exitValue()) catch case _: Throwable => None
      frozen = false
      snapshot(includeLogs)

    def snapshot(includeLogs: Boolean): GamescopeInstance =
      val alive = process.isAlive
      if !alive then
        if endedAt.isEmpty then endedAt = Some(Instant.now().toString)
        if exitCode.isEmpty then
          exitCode = try Some(process.exitValue()) catch case _: Throwable => None
      val st =
        if !alive then "exited"
        else if frozen then "frozen"
        else "running"
      GamescopeInstance(
        name = name,
        windowClass = windowClass,
        state = st,
        pid = Option.when(alive)(handle.pid()),
        conId = Option.when(alive)(conId).flatten,
        startedAt = startedAt,
        endedAt = Option.when(!alive)(endedAt).flatten,
        exitCode = Option.when(!alive)(exitCode).flatten,
        command = command,
        args = args,
        outputWidth = outputWidth,
        outputHeight = outputHeight,
        innerWidth = innerWidth,
        innerHeight = innerHeight,
        filter = filter,
        backend = backend,
        recentLogs = Option.when(includeLogs)(snapshotLogs())
      )
