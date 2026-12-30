package groot.gamescope

import cats.effect.{IO, Resource}
import framework.model.JsonModel
import framework.rpcDsl.*
import groot.core.config.ConfigLoader
import groot.core.graaljs.GraalCommandSdk
import io.circe.Json
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import munit.CatsEffectSuite
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

class GamescopeSuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory(Path.of("/tmp"), "groot-gamescope-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  test("GamescopeConfig and GamescopeStartRequest validate defaults and reject bad inputs") {
    assertEquals(ConfigLoader.parseSection("", GamescopeModule.config), Right(GamescopeConfig()))
    assert(ConfigLoader.parseSection("""gamescope { defaultOutputWidth = 10 }""", GamescopeModule.config).isLeft)
    assert(ConfigLoader.parseSection("""gamescope { stopTimeout = "invalid" }""", GamescopeModule.config).isLeft)

    val args = GamescopeService.buildCommandArgs(
      "/usr/games/gamescope",
      GamescopeStartRequest(
        name = "botw",
        command = "/opt/cemu/Cemu",
        args = Vector("-g", "/roms/botw.wua"),
        innerWidth = Some(1280),
        innerHeight = Some(720),
        filter = GamescopeFilter.fsr,
        sharpness = Some(5),
        fpsLimit = Some(60),
        exposeWayland = true
      ),
      outW = 1920,
      outH = 1080,
      hideCursorMs = 1500
    )
    assertEquals(
      args,
      Vector(
        "/usr/games/gamescope",
        "-W", "1920", "-H", "1080",
        "-w", "1280", "-h", "720",
        "-S", "auto", "-F", "fsr",
        "--sharpness", "5",
        "-r", "60",
        "-C", "1500",
        "--expose-wayland",
        "--force-windows-fullscreen",
        "-b",
        "--backend", "sdl",
        "--",
        "/opt/cemu/Cemu", "-g", "/roms/botw.wua"
      )
    )
  }

  test("start stamps groot-gamescope-<name> windowClass, supports freeze/resume/replace/stop, hides exited by default and surfaces fast crash logs") {
    tempDir.use { dir =>
      val mockBin = dir.resolve("mock-gamescope.sh")
      val script =
        """#!/bin/sh
          |set -eu
          |# Skip gamescope flags until '--'
          |while [ $# -gt 0 ]; do
          |  if [ "$1" = "--" ]; then shift; break; fi
          |  shift
          |done
          |printf 'WMCLASS=%s|GROOT_CLASS=%s|VIDEODRIVER=%s\n' "${SDL_VIDEO_X11_WMCLASS:-}" "${GROOT_WINDOW_CLASS:-}" "${SDL_VIDEODRIVER:-}"
          |exec "$@"
          |""".stripMargin
      for
        _ <- IO.blocking {
          Files.writeString(mockBin, script, UTF_8)
          Files.setPosixFilePermissions(mockBin, PosixFilePermissions.fromString("rwxr-xr-x"))
        }
        cfg = GamescopeConfig(
          binary = mockBin.toString,
          x11Display = ":99",
          waylandDisplay = "wayland-9"
        )
        _ <- GamescopeService.resource(IO.pure(cfg)).use { svc =>
          val sdk = GraalCommandSdk(httpApp { GamescopeModule.routes(svc) })
          for
            // Invalid name rejected by Validator with 400
            bad <- sdk.call("gamescope.start", Json.obj("name" -> Json.fromString("../bad"), "command" -> Json.fromString("sleep")))
            _ = assertEquals(bad.hcursor.get[Int]("status"), Right(400))

            // Fast crash surfaces 502 with captured stderr log lines
            crashed <- svc.start(
              GamescopeStartRequest(
                name = "crasher",
                command = "/bin/sh",
                args = Vector("-c", "echo 'vulkan init failed' >&2; exit 42"),
                waitWindowMs = 0
              )
            ).attempt
            _ = assert(crashed.left.exists {
              case e: GamescopeFailure => e.code == "gamescope_start_failed" && e.message.contains("vulkan init failed")
              case _                   => false
            })

            // Exited crasher is hidden from default list() and visible with includeExited=true
            activeEmpty <- svc.list()
            _ = assertEquals(activeEmpty, Vector.empty)
            withExited <- svc.list(includeExited = true)
            _ = assertEquals(withExited.map(i => (i.name, i.state, i.exitCode)), Vector(("crasher", "exited", Some(42))))

            // Start long-lived child process inside mock gamescope
            started <- svc.start(
              GamescopeStartRequest(
                name = "botw",
                command = "/bin/sh",
                args = Vector("-c", "sleep 30 & wait"),
                waitWindowMs = 0
              )
            )
            _ = assertEquals(started.windowClass, "groot-gamescope-botw")
            _ = assertEquals(started.state, "running")
            _ = assert(started.pid.nonEmpty)

            // Wait briefly for first stdout line to reach log buffer
            _ <- IO.sleep(80.millis)
            listedWithLogs <- svc.list(includeLogs = true)
            _ = assertEquals(listedWithLogs.map(_.name), Vector("botw"))
            logs = listedWithLogs.head.recentLogs.getOrElse(Vector.empty).mkString("\n")
            _ = assert(logs.contains("WMCLASS=groot-gamescope-botw|GROOT_CLASS=groot-gamescope-botw|VIDEODRIVER=x11"), logs)

            // Duplicate start without replace=true returns 409
            dup <- svc.start(GamescopeStartRequest(name = "botw", command = "sleep", args = Vector("10"), waitWindowMs = 0)).attempt
            _ = assert(dup.left.exists { case e: GamescopeFailure => e.code == "gamescope_conflict"; case _ => false })

            // Freeze -> Resume -> Replace -> Stop
            frozen <- svc.signal("botw", GamescopeSignalAction.freeze)
            _ = assertEquals(frozen.state, "frozen")
            resumed <- svc.signal("botw", GamescopeSignalAction.resume)
            _ = assertEquals(resumed.state, "running")

            oldPid = started.pid.get
            replaced <- svc.start(
              GamescopeStartRequest(
                name = "botw",
                command = "sleep",
                args = Vector("30"),
                replace = true,
                waitWindowMs = 0
              )
            )
            _ = assert(replaced.pid.nonEmpty && replaced.pid != Some(oldPid))
            _ = assert(!ProcessHandle.of(oldPid).isPresent || !ProcessHandle.of(oldPid).get().isAlive)

            stopped <- svc.stop("botw")
            _ = assertEquals(stopped.state, "exited")
            afterStop <- svc.list()
            _ = assertEquals(afterStop, Vector.empty)
          yield ()
        }
      yield ()
    }
  }

  test("start with waitWindowMs resolves conId via Sway IPC window subscription") {
    tempDir.use { dir =>
      val sockPath = dir.resolve("sway-gs.sock")
      val server = java.nio.channels.ServerSocketChannel.open(java.net.StandardProtocolFamily.UNIX)
      server.bind(java.net.UnixDomainSocketAddress.of(sockPath))
      @volatile var windowVisible = false
      val t = new Thread(() => {
        while server.isOpen do
          try
            val ch = server.accept()
            val worker = new Thread(() => {
              try
                var alive = true
                while alive && ch.isOpen do
                  val hdr = java.nio.ByteBuffer.allocate(14).order(java.nio.ByteOrder.LITTLE_ENDIAN)
                  var ok = true
                  while hdr.hasRemaining && ok do if ch.read(hdr) < 0 then ok = false
                  if !ok then alive = false
                  else
                    hdr.flip()
                    hdr.position(6)
                    val len = hdr.getInt()
                    val msgType = hdr.getInt()
                    val body = java.nio.ByteBuffer.allocate(len)
                    while body.hasRemaining && ok do if ch.read(body) < 0 then ok = false
                    if msgType == groot.sway.SwayIpc.MsgSubscribe then
                      val ack = """{"success":true}""".getBytes(UTF_8)
                      val out = java.nio.ByteBuffer.allocate(14 + ack.length).order(java.nio.ByteOrder.LITTLE_ENDIAN)
                      out.put(groot.sway.SwayIpc.Magic).putInt(ack.length).putInt(msgType).put(ack).flip()
                      while out.hasRemaining do ch.write(out)
                      Thread.sleep(60)
                      windowVisible = true
                      val ev = """{"change":"new"}""".getBytes(UTF_8)
                      val evBuf = java.nio.ByteBuffer.allocate(14 + ev.length).order(java.nio.ByteOrder.LITTLE_ENDIAN)
                      evBuf.put(groot.sway.SwayIpc.Magic).putInt(ev.length).putInt(0x80000003).put(ev).flip()
                      while evBuf.hasRemaining do ch.write(evBuf)
                    else
                      val tree =
                        if !windowVisible then """{"id":1,"type":"root","nodes":[],"floating_nodes":[]}"""
                        else """{"id":1,"type":"root","nodes":[{"id":2,"type":"output","name":"HDMI-A-1","nodes":[{"id":3,"type":"workspace","name":"backstage","nodes":[{"id":77,"type":"con","name":"Ocarina","pid":999999,"window_properties":{"class":"groot-gamescope-ocarina"},"rect":{"x":0,"y":0,"width":1920,"height":1080},"nodes":[],"floating_nodes":[]}],"floating_nodes":[]}],"floating_nodes":[]}],"floating_nodes":[]}"""
                      val bytes = tree.getBytes(UTF_8)
                      val out = java.nio.ByteBuffer.allocate(14 + bytes.length).order(java.nio.ByteOrder.LITTLE_ENDIAN)
                      out.put(groot.sway.SwayIpc.Magic).putInt(bytes.length).putInt(msgType).put(bytes).flip()
                      while out.hasRemaining do ch.write(out)
              catch case _: Throwable => ()
              finally try ch.close() catch case _: Throwable => ()
            })
            worker.setDaemon(true)
            worker.start()
          catch case _: Throwable => ()
      })
      t.setDaemon(true)
      t.start()

      val mockBin = dir.resolve("mock-gs.sh")
      val cfg = GamescopeConfig(
        binary = mockBin.toString,
        swaySocketPath = sockPath.toString,
        x11Display = ":99"
      )
      (for
        _ <- IO.blocking {
          Files.writeString(mockBin, "#!/bin/sh\nexec sleep 30\n", UTF_8)
          Files.setPosixFilePermissions(mockBin, PosixFilePermissions.fromString("rwxr-xr-x"))
        }
        _ <- GamescopeService.resource(IO.pure(cfg)).use { svc =>
          for
            inst <- svc.start(GamescopeStartRequest(name = "ocarina", command = "triforce", waitWindowMs = 3000))
            _ = assertEquals(inst.windowClass, "groot-gamescope-ocarina")
            _ = assertEquals(inst.conId, Some(77L))
            _ <- svc.stop("ocarina")
          yield ()
        }
      yield ()).guarantee(IO.blocking { try server.close() catch case _: Throwable => () })
    }
  }

