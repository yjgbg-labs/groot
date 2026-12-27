package groot.sway

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.Json
import io.circe.parser.parse
import java.io.EOFException
import java.net.{StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.channels.SocketChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

private[groot] object SwayIpc:
  val Magic: Array[Byte] = "i3-ipc".getBytes(UTF_8)
  val HeaderBytes = 14
  val MaxFrameBytes: Int = 32 * 1024 * 1024

  val MsgRunCommand = 0
  val MsgGetWorkspaces = 1
  val MsgSubscribe = 2
  val MsgGetOutputs = 3
  val MsgGetTree = 4
  val MsgGetMarks = 5
  val MsgGetVersion = 7

  def resolveUid(): Int =
    try
      val status = Path.of("/proc/self/status")
      if Files.isReadable(status) then
        Files.readAllLines(status, UTF_8).asScala
          .find(_.startsWith("Uid:"))
          .flatMap(_.split("\\s+").lift(1))
          .flatMap(_.toIntOption)
          .getOrElse(1000)
      else 1000
    catch case _: Throwable => 1000

  def resolveRuntimeDir(): Option[Path] =
    val fromEnv = sys.env.get("XDG_RUNTIME_DIR").map(_.trim).filter(_.nonEmpty).map(Path.of(_))
    fromEnv.filter(Files.isDirectory(_)).orElse {
      val fallback = Path.of(s"/run/user/${resolveUid()}")
      Option.when(Files.isDirectory(fallback))(fallback)
    }

  def discoverSocket(configured: String): Option[Path] =
    val explicit = Option(configured).map(_.trim).filter(_.nonEmpty).map(Path.of(_))
    explicit match
      case Some(p) => Some(p)
      case None =>
        val envSock = sys.env.get("SWAYSOCK").map(_.trim).filter(_.nonEmpty).map(Path.of(_)).filter(Files.exists(_))
        envSock.orElse {
          resolveRuntimeDir().flatMap { dir =>
            try
              Using.resource(Files.list(dir)) { stream =>
                val candidates = stream.iterator().asScala.toVector.filter { p =>
                  val name = p.getFileName.toString
                  name.endsWith(".sock") && name.toLowerCase(java.util.Locale.ROOT).contains("sway")
                }
                candidates
                  .sortBy { p =>
                    val name = p.getFileName.toString
                    val isPrimary = if name.startsWith("sway-ipc.") then 0 else 1
                    val mtime =
                      try -Files.getLastModifiedTime(p).toMillis
                      catch case _: Throwable => 0L
                    (isPrimary, mtime, name)
                  }
                  .headOption
              }
            catch case _: Throwable => None
          }
        }

  def resolveWaylandDisplay(configured: String, socketOpt: Option[Path]): Option[(Option[Path], String)] =
    val runtimeDir = socketOpt.flatMap(p => Option(p.getParent)).filter(Files.isDirectory(_)).orElse(resolveRuntimeDir())
    Option(configured).map(_.trim).filter(_.nonEmpty).map(d => (runtimeDir, d))
      .orElse(sys.env.get("WAYLAND_DISPLAY").map(_.trim).filter(_.nonEmpty).map(d => (runtimeDir, d)))
      .orElse {
        runtimeDir.flatMap { dir =>
          try
            Using.resource(Files.list(dir)) { stream =>
              stream.iterator().asScala
                .map(_.getFileName.toString)
                .filter(_.matches("wayland-[0-9]+"))
                .toVector
                .sorted
                .headOption
                .map(d => (Some(dir), d))
            }
          catch case _: Throwable => None
        }
      }

  def resolveX11Display(configured: String): Option[String] =
    Option(configured).map(_.trim).filter(_.nonEmpty)
      .orElse(sys.env.get("DISPLAY").map(_.trim).filter(_.nonEmpty))
      .orElse {
        val x11Dir = Path.of("/tmp/.X11-unix")
        if Files.isDirectory(x11Dir) then
          try
            Using.resource(Files.list(x11Dir)) { stream =>
              stream.iterator().asScala
                .map(_.getFileName.toString)
                .collect { case s if s.matches("X[0-9]+") => s.drop(1).toInt }
                .toVector
                .sorted
                .headOption
                .map(n => s":$n")
            }
          catch case _: Throwable => None
        else None
      }

  /** Place heavy GUI/game child processes into their own transient `systemd --user` scope (`app.slice`)
    * so they do not inherit `groot-http.service`'s `CPUQuota=100%` single-core throttle.
    * `systemd-run --scope` moves its own PID into the transient scope and `exec`s the target binary in-place,
    * preserving PID, stdio pipes and ProcessHandle lifecycle.
    */
  def wrapSystemdUserScope(cmd: Vector[String], env: java.util.Map[String, String]): Vector[String] =
    val isLinux = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("linux")
    val systemdRun = Path.of("/usr/bin/systemd-run")
    if !isLinux || !Files.isExecutable(systemdRun) then cmd
    else
      resolveRuntimeDir().filter(dir => Files.exists(dir.resolve("bus"))) match
        case Some(dir) =>
          if !env.containsKey("XDG_RUNTIME_DIR") then env.put("XDG_RUNTIME_DIR", dir.toString)
          if !env.containsKey("DBUS_SESSION_BUS_ADDRESS") then
            env.put("DBUS_SESSION_BUS_ADDRESS", s"unix:path=${dir.resolve("bus")}")
          Vector(
            systemdRun.toString,
            "--user",
            "--scope",
            "--quiet",
            "--collect",
            "--expand-environment=no",
            "--"
          ) ++ cmd
        case None => cmd

  private def openChannel(socketPath: Path): Resource[IO, SocketChannel] =
    Resource.make(IO.blocking {
      if !Files.exists(socketPath) then
        throw SwayFailure("sway_offline", s"Sway socket does not exist: $socketPath")
      val ch = SocketChannel.open(StandardProtocolFamily.UNIX)
      try
        ch.connect(UnixDomainSocketAddress.of(socketPath))
        ch
      catch
        case e: Throwable =>
          try ch.close()
          catch case _: Throwable => ()
          throw SwayFailure("sway_offline", s"Could not connect to Sway socket $socketPath: ${e.getMessage}")
    })(ch => IO.blocking(try ch.close() catch case _: Throwable => ()))

  private def writeFrame(ch: SocketChannel, msgType: Int, payload: String): Unit =
    val body = payload.getBytes(UTF_8)
    val buf = ByteBuffer.allocate(HeaderBytes + body.length).order(ByteOrder.LITTLE_ENDIAN)
    buf.put(Magic)
    buf.putInt(body.length)
    buf.putInt(msgType)
    buf.put(body)
    buf.flip()
    while buf.hasRemaining do
      val n = ch.write(buf)
      if n < 0 then throw new EOFException("Sway IPC socket closed during write")

  private def readFully(ch: SocketChannel, buf: ByteBuffer): Unit =
    while buf.hasRemaining do
      val n = ch.read(buf)
      if n < 0 then throw new EOFException("Unexpected EOF from Sway IPC socket")

  private def readFrame(ch: SocketChannel): (Int, String) =
    val header = ByteBuffer.allocate(HeaderBytes).order(ByteOrder.LITTLE_ENDIAN)
    readFully(ch, header)
    header.flip()
    val magic = new Array[Byte](6)
    header.get(magic)
    if !java.util.Arrays.equals(magic, Magic) then
      throw SwayFailure("sway_ipc_error", "Invalid magic header in Sway IPC response")
    val len = header.getInt()
    val respType = header.getInt()
    if len < 0 || len > MaxFrameBytes then
      throw SwayFailure("sway_ipc_error", s"Sway IPC frame length out of bounds: $len")
    val payload = ByteBuffer.allocate(len)
    readFully(ch, payload)
    (respType, new String(payload.array(), UTF_8))

  def request(socketPath: Path, msgType: Int, payload: String = "", timeout: FiniteDuration = 10.seconds): IO[Json] =
    openChannel(socketPath)
      .use { ch =>
        IO.blocking {
          writeFrame(ch, msgType, payload)
          val (_, text) = readFrame(ch)
          parse(text).fold(
            err => throw SwayFailure("sway_ipc_error", s"Invalid JSON from Sway IPC: ${err.message}"),
            identity
          )
        }
      }
      .adaptError {
        case e: SwayFailure => e
        case e: java.nio.channels.ClosedChannelException =>
          SwayFailure("sway_offline", s"Sway IPC channel closed: ${e.getMessage}")
        case e: java.io.IOException =>
          SwayFailure("sway_ipc_error", s"Sway IPC I/O error: ${e.getMessage}")
      }
      .timeoutTo(timeout, IO.raiseError(SwayFailure("sway_timeout", s"Sway IPC request timed out after $timeout")))

  def parseTreeWindows(root: Json): Vector[SwayWindow] =
    val acc = Vector.newBuilder[SwayWindow]

    def readProcClassEnv(pidOpt: Option[Long]): Option[String] =
      pidOpt.flatMap { pid =>
        try
          val p = Path.of(s"/proc/$pid/environ")
          if Files.isReadable(p) then
            val entries = new String(Files.readAllBytes(p), UTF_8).split('\u0000')
            entries
              .collectFirst {
                case s if s.startsWith("GROOT_WINDOW_CLASS=") && s.length > "GROOT_WINDOW_CLASS=".length =>
                  s.substring("GROOT_WINDOW_CLASS=".length)
                case s if s.startsWith("SDL_VIDEO_X11_WMCLASS=") && s.length > "SDL_VIDEO_X11_WMCLASS=".length =>
                  s.substring("SDL_VIDEO_X11_WMCLASS=".length)
              }
              .map(_.trim)
              .filter(_.nonEmpty)
          else None
        catch case _: Throwable => None
      }

    def rectOf(c: io.circe.HCursor): SwayRect =
      val r = c.downField("rect")
      SwayRect(
        x = r.get[Int]("x").getOrElse(0),
        y = r.get[Int]("y").getOrElse(0),
        width = r.get[Int]("width").getOrElse(0),
        height = r.get[Int]("height").getOrElse(0)
      )

    def walk(node: Json, outputName: String, workspaceName: String, inFloating: Boolean): Unit =
      val c = node.hcursor
      val ntype = c.get[String]("type").getOrElse("")
      val nextOutput = if ntype == "output" then c.get[String]("name").getOrElse(outputName) else outputName
      val nextWs = if ntype == "workspace" then c.get[String]("name").getOrElse(workspaceName) else workspaceName
      val nodes = c.get[Vector[Json]]("nodes").getOrElse(Vector.empty)
      val floatingNodes = c.get[Vector[Json]]("floating_nodes").getOrElse(Vector.empty)

      val pidOpt = c.get[Long]("pid").toOption.filter(_ > 0)
      val appIdOpt = c.get[String]("app_id").toOption.map(_.trim).filter(_.nonEmpty)
      val wp = c.downField("window_properties")
      val x11ClassOpt = wp.get[String]("class").toOption.map(_.trim).filter(_.nonEmpty)
        .orElse(wp.get[String]("instance").toOption.map(_.trim).filter(_.nonEmpty))
      val x11WinId = c.get[Long]("window").toOption

      val isLeafContainer = (ntype == "con" || ntype == "floating_con") && nodes.isEmpty && floatingNodes.isEmpty
      val hasClientIdentity = pidOpt.isDefined || appIdOpt.isDefined || x11ClassOpt.isDefined || x11WinId.isDefined

      if isLeafContainer && hasClientIdentity then
        val resolvedClass = x11ClassOpt.orElse {
          if appIdOpt.forall(_.equalsIgnoreCase("gamescope")) then readProcClassEnv(pidOpt)
          else None
        }
        acc += SwayWindow(
          conId = c.get[Long]("id").getOrElse(0L),
          pid = pidOpt,
          windowClass = resolvedClass,
          appId = appIdOpt,
          title = c.get[String]("name").getOrElse(""),
          workspace = nextWs,
          output = nextOutput,
          floating = inFloating || ntype == "floating_con",
          sticky = c.get[Boolean]("sticky").getOrElse(false),
          fullscreen = c.get[Int]("fullscreen_mode").getOrElse(0) > 0,
          visible = c.get[Boolean]("visible").getOrElse(false),
          focused = c.get[Boolean]("focused").getOrElse(false),
          marks = c.get[Vector[String]]("marks").getOrElse(Vector.empty),
          rect = rectOf(c)
        )

      nodes.foreach(walk(_, nextOutput, nextWs, inFloating))
      floatingNodes.foreach(walk(_, nextOutput, nextWs, inFloating = true))

    walk(root, "", "", inFloating = false)
    acc.result()

  def parseOutputs(json: Json): Vector[SwayOutput] =
    json.asArray.getOrElse(Vector.empty).map { item =>
      val c = item.hcursor
      val r = c.downField("rect")
      val modeOpt = c.downField("current_mode").focus.filterNot(_.isNull).map { m =>
        val mc = m.hcursor
        SwayOutputMode(
          width = mc.get[Int]("width").getOrElse(0),
          height = mc.get[Int]("height").getOrElse(0),
          refreshHz = mc.get[Long]("refresh").map(_ / 1000.0).getOrElse(0.0)
        )
      }
      val power = c.get[Boolean]("power").orElse(c.get[Boolean]("dpms")).getOrElse(false)
      SwayOutput(
        name = c.get[String]("name").getOrElse(""),
        make = c.get[String]("make").getOrElse(""),
        model = c.get[String]("model").getOrElse(""),
        active = c.get[Boolean]("active").getOrElse(false),
        power = power,
        scale = c.get[Double]("scale").getOrElse(1.0),
        currentWorkspace = c.get[String]("current_workspace").toOption.filter(_.nonEmpty),
        rect = SwayRect(
          x = r.get[Int]("x").getOrElse(0),
          y = r.get[Int]("y").getOrElse(0),
          width = r.get[Int]("width").getOrElse(0),
          height = r.get[Int]("height").getOrElse(0)
        ),
        currentMode = modeOpt
      )
    }

  /** Wait via Sway SUBSCRIBE ["window"] + GET_TREE until a matching window appears, or `abortIf` fires, or `budget` elapses. */
  def awaitWindow(
      socketPath: Path,
      predicate: SwayWindow => Boolean,
      budget: FiniteDuration,
      ioTimeout: FiniteDuration = 5.seconds
  ): IO[Option[SwayWindow]] =
    def checkNow: IO[Option[SwayWindow]] =
      request(socketPath, MsgGetTree, "", ioTimeout).map(parseTreeWindows(_).find(predicate))

    if budget <= Duration.Zero then checkNow.recover(_ => None)
    else
      checkNow.attempt.flatMap {
        case Right(Some(found)) => IO.pure(Some(found))
        case Left(_)            => IO.pure(None)
        case Right(None) =>
          val watch = openChannel(socketPath).use { subCh =>
            def waitNextEvent: IO[Unit] = IO.blocking {
              val _ = readFrame(subCh)
            }
            def loop: IO[SwayWindow] =
              checkNow.flatMap {
                case Some(w) => IO.pure(w)
                case None    => waitNextEvent *> loop
              }
            IO.blocking {
              writeFrame(subCh, MsgSubscribe, """["window"]""")
              val _ = readFrame(subCh)
            } *> loop
          }
          watch.map(Some(_)).timeoutTo(budget, checkNow.recover(_ => None)).recover(_ => None)
      }
