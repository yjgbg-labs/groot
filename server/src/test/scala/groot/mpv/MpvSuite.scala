package groot.mpv

import cats.effect.{IO, Resource}
import framework.rpcDsl.*
import groot.core.config.ConfigLoader
import groot.core.graaljs.GraalCommandSdk
import io.circe.Json
import io.circe.parser.parse
import java.io.{BufferedReader, ByteArrayInputStream, InputStream, InputStreamReader}
import java.net.{StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.ByteBuffer
import java.nio.channels.{Channels, ServerSocketChannel}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, CopyOnWriteArrayList}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong}
import munit.CatsEffectSuite
import scala.jdk.CollectionConverters.*
import scala.util.Using

class MpvSuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory(Path.of("/tmp"), "groot-mpv-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private final class MockMpvServer(val socketPath: Path):
    val commands = new CopyOnWriteArrayList[Vector[Json]]()
    private val alive = new AtomicBoolean(true)
    private val exitFuture = new CompletableFuture[Unit]()
    private val server = ServerSocketChannel.open(StandardProtocolFamily.UNIX)
    @volatile private var volume: Double = 85.0
    @volatile private var paused: Boolean = false
    @volatile private var muted: Boolean = false
    @volatile private var speed: Double = 1.0
    @volatile private var pos: Double = 12.0
    @volatile private var playlist = Vector.empty[String]

    def start(): MpvProcessHandle =
      Option(socketPath.getParent).foreach(p => Files.createDirectories(p))
      Files.deleteIfExists(socketPath)
      server.bind(UnixDomainSocketAddress.of(socketPath))
      Thread.ofVirtual().start(() => {
        while alive.get() && server.isOpen do
          try
            val ch = server.accept()
            Thread.ofVirtual().start(() => handleClient(ch))
          catch case _: Throwable => ()
      })
      val fakePid = MockMpvServer.nextPid.incrementAndGet()
      new MpvProcessHandle:
        override def pid: Long = fakePid
        override def isAlive: Boolean = alive.get()
        override def exitValue: Option[Int] = Option.when(!alive.get())(0)
        override def onExit: CompletableFuture[Unit] = exitFuture.copy()
        override def inputStream: InputStream = new ByteArrayInputStream(Array.emptyByteArray)
        override def destroy(): Unit = shutdown()
        override def destroyForcibly(): Unit = shutdown()

    private def handleClient(ch: java.nio.channels.SocketChannel): Unit =
      try
        val reader = new BufferedReader(new InputStreamReader(Channels.newInputStream(ch), UTF_8))
        def writeJson(j: Json): Unit = ch.synchronized {
          val bytes = (j.noSpaces + "\n").getBytes(UTF_8)
          val buf = ByteBuffer.wrap(bytes)
          while buf.hasRemaining do ch.write(buf)
        }
        var line = reader.readLine()
        while line != null && alive.get() do
          parse(line).toOption.foreach { msg =>
            val c = msg.hcursor
            val cmd = c.get[Vector[Json]]("command").getOrElse(Vector.empty)
            val reqIdOpt = c.get[Long]("request_id").toOption
            commands.add(cmd)
            val op = cmd.headOption.flatMap(_.asString).getOrElse("")
            op match
              case "quit" =>
                reqIdOpt.foreach(id => writeJson(Json.obj("request_id" -> Json.fromLong(id), "error" -> Json.fromString("success"), "data" -> Json.Null)))
                shutdown()
              case "loadfile" =>
                val url = cmd.lift(1).flatMap(_.asString).getOrElse("")
                val mode = cmd.lift(2).flatMap(_.asString).getOrElse("replace")
                if mode == "replace" then playlist = Vector(url) else playlist = playlist :+ url
                reqIdOpt.foreach(id => writeJson(Json.obj("request_id" -> Json.fromLong(id), "error" -> Json.fromString("success"), "data" -> Json.Null)))
                writeJson(Json.obj("event" -> Json.fromString("file-loaded")))
                writeJson(Json.obj("event" -> Json.fromString("property-change"), "name" -> Json.fromString("duration"), "data" -> Json.fromDoubleOrNull(180.0)))
                writeJson(Json.obj("event" -> Json.fromString("property-change"), "name" -> Json.fromString("time-pos"), "data" -> Json.fromDoubleOrNull(pos)))
                writeJson(Json.obj("event" -> Json.fromString("property-change"), "name" -> Json.fromString("playlist-count"), "data" -> Json.fromInt(playlist.size)))
              case "set_property" =>
                val prop = cmd.lift(1).flatMap(_.asString).getOrElse("")
                val v = cmd.lift(2).getOrElse(Json.Null)
                prop match
                  case "volume" => v.asNumber.map(_.toDouble).foreach(volume = _)
                  case "pause"  => v.asBoolean.foreach(paused = _)
                  case "mute"   => v.asBoolean.foreach(muted = _)
                  case "speed"  => v.asNumber.map(_.toDouble).foreach(speed = _)
                  case _        => ()
                reqIdOpt.foreach(id => writeJson(Json.obj("request_id" -> Json.fromLong(id), "error" -> Json.fromString("success"), "data" -> Json.Null)))
              case "seek" =>
                val target = cmd.lift(1).flatMap(_.asNumber).map(_.toDouble).getOrElse(0.0)
                val mode = cmd.lift(2).flatMap(_.asString).getOrElse("relative")
                pos = if mode == "relative" then math.max(0.0, pos + target) else math.max(0.0, target)
                reqIdOpt.foreach(id => writeJson(Json.obj("request_id" -> Json.fromLong(id), "error" -> Json.fromString("success"), "data" -> Json.Null)))
              case "get_property" =>
                val prop = cmd.lift(1).flatMap(_.asString).getOrElse("")
                val data = prop match
                  case "track-list" =>
                    Json.arr(
                      Json.obj("id" -> Json.fromInt(1), "type" -> Json.fromString("video"), "codec" -> Json.fromString("hevc"), "selected" -> Json.True),
                      Json.obj("id" -> Json.fromInt(1), "type" -> Json.fromString("audio"), "lang" -> Json.fromString("jpn"), "codec" -> Json.fromString("flac"), "selected" -> Json.True)
                    )
                  case "playlist" =>
                    Json.fromValues(playlist.zipWithIndex.map { (u, idx) =>
                      Json.obj("filename" -> Json.fromString(u), "current" -> Json.fromBoolean(idx == 0), "playing" -> Json.fromBoolean(idx == 0))
                    })
                  case "volume" => Json.fromDoubleOrNull(volume)
                  case _        => Json.fromString("ok")
                reqIdOpt.foreach(id => writeJson(Json.obj("request_id" -> Json.fromLong(id), "error" -> Json.fromString("success"), "data" -> data)))
              case _ =>
                reqIdOpt.foreach(id => writeJson(Json.obj("request_id" -> Json.fromLong(id), "error" -> Json.fromString("success"), "data" -> Json.Null)))
          }
          line = reader.readLine()
      catch case _: Throwable => ()
      finally try ch.close() catch case _: Throwable => ()

    def shutdown(): Unit =
      if alive.compareAndSet(true, false) then
        try server.close() catch case _: Throwable => ()
        try Files.deleteIfExists(socketPath) catch case _: Throwable => ()
        exitFuture.complete(())

  private object MockMpvServer:
    val nextPid = new AtomicLong(500000L)

  test("MpvConfig, seek/volume parsers and buildCommandArgs validate defaults and bounds") {
    assertEquals(ConfigLoader.parseSection("", MpvModule.config), Right(MpvConfig()))
    assert(ConfigLoader.parseSection("mpv { defaultVolume = 200 }", MpvModule.config).isLeft)
    assert(ConfigLoader.parseSection("""mpv { ipcTimeout = "bad" }""", MpvModule.config).isLeft)

    assertEquals(MpvValidation.parseSeek("-15"), Right(MpvValidation.SeekSpec.Relative(-15.0)))
    assertEquals(MpvValidation.parseSeek("+30.5"), Right(MpvValidation.SeekSpec.Relative(30.5)))
    assertEquals(MpvValidation.parseSeek("-01:30"), Right(MpvValidation.SeekSpec.Relative(-90.0)))
    assertEquals(MpvValidation.parseSeek("0"), Right(MpvValidation.SeekSpec.Absolute(0.0)))
    assertEquals(MpvValidation.parseSeek("02:30"), Right(MpvValidation.SeekSpec.Absolute(150.0)))
    assertEquals(MpvValidation.parseSeek("01:02:03"), Right(MpvValidation.SeekSpec.Absolute(3723.0)))
    assert(MpvValidation.parseSeek("invalid").isLeft)

    assertEquals(MpvValidation.parseVolume("80"), Right(MpvValidation.VolumeSpec.Absolute(80.0)))
    assertEquals(MpvValidation.parseVolume("+10"), Right(MpvValidation.VolumeSpec.Relative(10.0)))
    assertEquals(MpvValidation.parseVolume("-15"), Right(MpvValidation.VolumeSpec.Relative(-15.0)))
    assert(MpvValidation.parseVolume("180").isLeft)

    val videoArgs = MpvService.buildCommandArgs("/usr/bin/mpv", "cast", Path.of("/tmp/cast.sock"), video = true, ytdl = false, initialVolume = 85)
    assert(videoArgs.contains("--wayland-app-id=groot-mpv-cast"))
    assert(videoArgs.contains("--x11-name=groot-mpv-cast"))
    assert(videoArgs.contains("--ytdl=no"))
    assert(videoArgs.contains("--force-window=immediate"))

    val audioArgs = MpvService.buildCommandArgs("/usr/bin/mpv", "music", Path.of("/tmp/music.sock"), video = false, ytdl = true, initialVolume = 70)
    assert(audioArgs.contains("--vid=no"))
    assert(audioArgs.contains("--vo=null"))
    assert(!audioArgs.exists(_.startsWith("--wayland-app-id=")))
  }

  test("play accepts items list, reuses running instance without window recreation, supports combined control options, status, list, ipc and stop") {
    tempDir.use { dir =>
      val servers = new CopyOnWriteArrayList[MockMpvServer]()
      val mockLauncher = new MpvProcessLauncher:
        override def start(cmd: Vector[String], envOverrides: Map[String, String]): MpvProcessHandle =
          val sockArg = cmd.find(_.startsWith("--input-ipc-server=")).get.stripPrefix("--input-ipc-server=")
          val srv = new MockMpvServer(Path.of(sockArg))
          servers.add(srv)
          srv.start()

      val cfg = MpvConfig(
        swaySocketPath = dir.resolve("no-sway.sock").toString,
        waylandDisplay = "wayland-9",
        x11Display = ":99"
      )
      MpvService.resource(dir, IO.pure(cfg), mockLauncher).use { svc =>
        val sdk = GraalCommandSdk(httpApp { MpvModule.routes(svc) })
        for
          // Missing or empty items list rejected with 400
          missingPlay <- sdk.call("mpv.play", Json.obj())
          _ = assertEquals(missingPlay.hcursor.get[Int]("status"), Right(400))
          badPlay <- sdk.call("mpv.play", Json.obj("items" -> Json.arr()))
          _ = assertEquals(badPlay.hcursor.get[Int]("status"), Right(400))

          // Play multi-item list on video instance (plain items with default ytdl=true emit 3-arg loadfile)
          played <- svc.play(
            MpvPlayRequest(
              name = "anime",
              items = Vector(
                MpvPlayItem("https://cdn.example/ep1.mp4"),
                MpvPlayItem("https://cdn.example/ep2.mp4")
              ),
              video = true,
              ytdl = true,
              title = Some("Episode 1"),
              headers = Map("Referer" -> "https://www.bilibili.com/"),
              waitWindowMs = 0
            )
          )
          _ = assertEquals(played.windowClass, Some("groot-mpv-anime"))
          _ = assertEquals(played.playlistCount, 2)
          _ = assertEquals(servers.size(), 1)
          firstLoadCmd = servers.get(0).commands.asScala.toVector.filter(_.headOption.flatMap(_.asString).contains("loadfile")).head
          _ = assertEquals(firstLoadCmd.size, 3)
          firstPid = played.pid

          // Reusing same instance name keeps exact same process PID (zero window recreation!) and clears stale headers
          reused <- svc.play(
            MpvPlayRequest(
              name = "anime",
              items = Vector(MpvPlayItem("https://qq.example/movie.m3u8")),
              video = true,
              ytdl = false,
              waitWindowMs = 0
            )
          )
          _ = assertEquals(reused.pid, firstPid)
          _ = assertEquals(servers.size(), 1)

          // Per-item configured entries (items with title and 32-hex CENC decryptionKey) send 5-arg loadfile options
          cencPlayed <- svc.play(
            MpvPlayRequest(
              name = "anime",
              items = Vector(
                MpvPlayItem(
                  url = "https://cdn.example/cenc-lossless.mp4",
                  title = Some("我还想她 - 林俊杰"),
                  decryptionKey = Some("0123456789abcdef0123456789abcdef"),
                  ytdl = Some(false)
                )
              ),
              video = true,
              ytdl = false,
              waitWindowMs = 0
            )
          )
          _ = assertEquals(cencPlayed.playlistCount, 1)
          lastLoadCmd = servers.get(0).commands.asScala.toVector.filter(_.headOption.flatMap(_.asString).contains("loadfile")).last
          _ = assertEquals(lastLoadCmd.size, 5)
          _ = assertEquals(lastLoadCmd(4).hcursor.get[String]("force-media-title"), Right("我还想她 - 林俊杰"))
          _ = assertEquals(lastLoadCmd(4).hcursor.get[String]("demuxer-lavf-o"), Right("decryption_key=0123456789abcdef0123456789abcdef"))
          _ = assertEquals(lastLoadCmd(4).hcursor.get[String]("ytdl"), Right("no"))

          // Empty control call returns 400
          emptyCtrl <- sdk.call("mpv.control", Json.obj("name" -> Json.fromString("anime")))
          _ = assertEquals(emptyCtrl.hcursor.get[Int]("status"), Right(400))

          // Combined control call: relative volume +10, relative seek -5, speed 1.5, paused true, OSD text
          controlled <- svc.control(
            MpvControlOptions(
              name = "anime",
              paused = Some(true),
              volume = Some("+10"),
              speed = Some(1.5),
              seek = Some("-5"),
              osdText = Some("Paused +10% vol")
            )
          )
          _ = assertEquals(controlled.paused, true)
          _ = assertEquals(controlled.volume, 95.0)
          _ = assertEquals(controlled.speed, 1.5)

          // Status with tracks and playlist + list + raw ipc
          detail <- svc.status("anime", includeTracks = true, includePlaylist = true)
          _ = assertEquals(detail.tracks.map(_.size), Some(2))
          _ = assertEquals(detail.playlist.map(_.map(_.filename)), Some(Vector("https://cdn.example/cenc-lossless.mp4")))

          listed <- svc.list()
          _ = assertEquals(listed.map(_.name), Vector("anime"))

          ipcRes <- svc.ipc("anime", MpvIpcRequest(Vector(Json.fromString("get_property"), Json.fromString("volume"))))
          _ = assertEquals(ipcRes.error, "success")
          _ = assertEquals(ipcRes.data.asNumber.map(_.toDouble), Some(95.0))

          stopped <- svc.stop("anime")
          _ = assertEquals(stopped.state, "exited")
          afterStop <- svc.list()
          _ = assertEquals(afterStop, Vector.empty)
        yield ()
      }.guarantee(IO.blocking(servers.iterator().asScala.foreach(_.shutdown())))
    }
  }
