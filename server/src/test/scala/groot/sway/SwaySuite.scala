package groot.sway

import cats.effect.{IO, Resource}
import framework.model.JsonModel
import framework.rpcDsl.*
import groot.core.config.ConfigLoader
import groot.core.graaljs.GraalCommandSdk
import io.circe.Json
import java.net.{StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.channels.{ServerSocketChannel, SocketChannel}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import munit.CatsEffectSuite
import scala.collection.mutable
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

class SwaySuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory(Path.of("/tmp"), "groot-sway-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private final class FakeSwayServer(val socketPath: Path):
    final case class WinState(
        conId: Long,
        pid: Long,
        windowClass: Option[String],
        appId: Option[String],
        title: String,
        var workspace: String = "backstage",
        var floating: Boolean = false,
        var sticky: Boolean = false,
        var fullscreen: Boolean = false,
        var focused: Boolean = false,
        var marks: Vector[String] = Vector.empty,
        var x: Int = 0,
        var y: Int = 0,
        var width: Int = 1920,
        var height: Int = 1080
    )

    @volatile var currentWorkspace: String = "stage"
    @volatile var outputActive: Boolean = true
    val windows: mutable.ArrayBuffer[WinState] = mutable.ArrayBuffer.empty
    val executedCommands: mutable.ArrayBuffer[String] = mutable.ArrayBuffer.empty

    private val server = ServerSocketChannel.open(StandardProtocolFamily.UNIX)
    server.bind(UnixDomainSocketAddress.of(socketPath))

    private val acceptThread = new Thread(() => {
      while server.isOpen do
        try
          val client = server.accept()
          handleClient(client)
        catch case _: Throwable => ()
    }, "fake-sway-ipc")
    acceptThread.setDaemon(true)
    acceptThread.start()

    def close(): Unit =
      try server.close() catch case _: Throwable => ()
      try Files.deleteIfExists(socketPath) catch case _: Throwable => ()

    private def readFully(ch: SocketChannel, buf: ByteBuffer): Boolean =
      while buf.hasRemaining do
        val n = ch.read(buf)
        if n < 0 then return false
      true

    private def writeFrame(ch: SocketChannel, msgType: Int, payload: String): Unit =
      val body = payload.getBytes(UTF_8)
      val buf = ByteBuffer.allocate(14 + body.length).order(ByteOrder.LITTLE_ENDIAN)
      buf.put(SwayIpc.Magic)
      buf.putInt(body.length)
      buf.putInt(msgType)
      buf.put(body)
      buf.flip()
      while buf.hasRemaining do ch.write(buf)

    private def handleClient(ch: SocketChannel): Unit =
      try
        var keepReading = true
        while keepReading && ch.isOpen do
          val hdr = ByteBuffer.allocate(14).order(ByteOrder.LITTLE_ENDIAN)
          if !readFully(ch, hdr) then keepReading = false
          else
            hdr.flip()
            val magic = new Array[Byte](6)
            hdr.get(magic)
            val len = hdr.getInt()
            val msgType = hdr.getInt()
            val bodyBuf = ByteBuffer.allocate(len)
            if !readFully(ch, bodyBuf) then keepReading = false
            else
              val payload = new String(bodyBuf.array(), UTF_8)
              val reply = synchronized {
                msgType match
                  case SwayIpc.MsgGetOutputs  => renderOutputsJson()
                  case SwayIpc.MsgGetTree     => renderTreeJson()
                  case SwayIpc.MsgRunCommand  => applyCommand(payload)
                  case SwayIpc.MsgSubscribe   => """{"success":true}"""
                  case _                      => """{}"""
              }
              writeFrame(ch, msgType, reply)
      finally
        try ch.close() catch case _: Throwable => ()

    private def applyCommand(cmd: String): String =
      executedCommands += cmd
      if cmd.contains("fail-command") then
        """[{"success":false,"parse_error":false,"error":"simulated failure"}]"""
      else
        val conIdRegex = """^\[con_id=(\d+)\]\s*(.+)$""".r
        val wsRegex = """^workspace\s+"?([^"]+)"?$""".r
        cmd match
          case wsRegex(ws) =>
            currentWorkspace = ws
          case conIdRegex(idStr, actionsStr) =>
            val id = idStr.toLong
            windows.find(_.conId == id).foreach { w =>
              actionsStr.split(",").map(_.trim).foreach {
                case "kill" =>
                  windows -= w
                case "fullscreen enable" =>
                  w.fullscreen = true
                case "fullscreen disable" =>
                  w.fullscreen = false
                case "floating enable" =>
                  w.floating = true
                case "floating disable" =>
                  w.floating = false
                case "sticky enable" =>
                  w.sticky = true
                case "sticky disable" =>
                  w.sticky = false
                case "focus" =>
                  windows.foreach(_.focused = false)
                  w.focused = true
                case s if s.startsWith("move container to workspace ") =>
                  val targetWs = s.stripPrefix("move container to workspace ").trim.stripPrefix("\"").stripSuffix("\"")
                  w.workspace = targetWs
                case s if s.startsWith("mark --add ") =>
                  val m = s.stripPrefix("mark --add ").trim.stripPrefix("\"").stripSuffix("\"")
                  if !w.marks.contains(m) then w.marks = w.marks :+ m
                case s if s.startsWith("resize set width ") && s.contains(" height ") =>
                  val nums = "\\d+".r.findAllIn(s).map(_.toInt).toVector
                  if nums.size >= 2 then
                    w.width = nums(0)
                    w.height = nums(1)
                case s if s.startsWith("resize set width ") && s.endsWith(" ppt") =>
                  val pct = "\\d+".r.findFirstIn(s).map(_.toInt).getOrElse(50)
                  w.width = 1920 * pct / 100
                case s if s.startsWith("move absolute position ") =>
                  val nums = "-?\\d+".r.findAllIn(s).map(_.toInt).toVector
                  if nums.size >= 2 then
                    w.x = nums(0)
                    w.y = nums(1)
                case _ => ()
              }
            }
          case _ => ()
        """[{"success":true}]"""

    private def renderOutputsJson(): String =
      Json.arr(
        Json.obj(
          "name" -> Json.fromString("HDMI-A-1"),
          "make" -> Json.fromString("XMD"),
          "model" -> Json.fromString("Mi TV"),
          "active" -> Json.fromBoolean(outputActive),
          "power" -> Json.True,
          "scale" -> Json.fromDoubleOrNull(1.0),
          "current_workspace" -> Json.fromString(currentWorkspace),
          "rect" -> Json.obj("x" -> Json.fromInt(0), "y" -> Json.fromInt(0), "width" -> Json.fromInt(1920), "height" -> Json.fromInt(1080)),
          "current_mode" -> Json.obj("width" -> Json.fromInt(1920), "height" -> Json.fromInt(1080), "refresh" -> Json.fromLong(60000L))
        )
      ).noSpaces

    private def renderWinNode(w: WinState): Json =
      Json.obj(
        "id" -> Json.fromLong(w.conId),
        "type" -> Json.fromString(if w.floating then "floating_con" else "con"),
        "name" -> Json.fromString(w.title),
        "pid" -> Json.fromLong(w.pid),
        "app_id" -> w.appId.fold(Json.Null)(Json.fromString),
        "window_properties" -> w.windowClass.fold(Json.Null)(c => Json.obj("class" -> Json.fromString(c))),
        "sticky" -> Json.fromBoolean(w.sticky),
        "fullscreen_mode" -> Json.fromInt(if w.fullscreen then 1 else 0),
        "visible" -> Json.fromBoolean(w.workspace == currentWorkspace || (w.floating && w.sticky)),
        "focused" -> Json.fromBoolean(w.focused),
        "marks" -> Json.fromValues(w.marks.map(Json.fromString)),
        "rect" -> Json.obj(
          "x" -> Json.fromInt(w.x),
          "y" -> Json.fromInt(w.y),
          "width" -> Json.fromInt(w.width),
          "height" -> Json.fromInt(w.height)
        ),
        "nodes" -> Json.arr(),
        "floating_nodes" -> Json.arr()
      )

    private def renderTreeJson(): String =
      val grouped = windows.toVector.groupBy(_.workspace)
      val wsNames = (Vector("stage", "backstage") ++ grouped.keys.toVector).distinct
      val wsNodes = wsNames.map { ws =>
        val wins = grouped.getOrElse(ws, Vector.empty)
        val (floats, tiled) = wins.partition(_.floating)
        Json.obj(
          "id" -> Json.fromLong(1000L + math.abs(ws.hashCode % 500)),
          "type" -> Json.fromString("workspace"),
          "name" -> Json.fromString(ws),
          "nodes" -> Json.fromValues(tiled.map(renderWinNode)),
          "floating_nodes" -> Json.fromValues(floats.map(renderWinNode))
        )
      }
      Json.obj(
        "id" -> Json.fromLong(1L),
        "type" -> Json.fromString("root"),
        "nodes" -> Json.arr(
          Json.obj(
            "id" -> Json.fromLong(2L),
            "type" -> Json.fromString("output"),
            "name" -> Json.fromString("HDMI-A-1"),
            "nodes" -> Json.fromValues(wsNodes),
            "floating_nodes" -> Json.arr()
          )
        ),
        "floating_nodes" -> Json.arr()
      ).noSpaces

  private def withFakeSway(dir: Path): Resource[IO, FakeSwayServer] =
    Resource.make(IO.blocking(new FakeSwayServer(dir.resolve("sway-test.sock"))))(s => IO.blocking(s.close()))

  test("SwayConfig parses defaults and enforces validation invariants") {
    assertEquals(ConfigLoader.parseSection("", SwayModule.config), Right(SwayConfig()))
    assert(ConfigLoader.parseSection("""sway { stageWorkspace = "same", backstageWorkspace = "same" }""", SwayModule.config).isLeft)
    assert(ConfigLoader.parseSection("""sway { timeout = "bad" }""", SwayModule.config).isLeft)
    assert(ConfigLoader.parseSection("""sway { maxScreenshotBytes = 100 }""", SwayModule.config).isLeft)
  }

  test("status reports offline cleanly without throwing, and present/dismiss/command work across fullscreen, split and PiP") {
    tempDir.use { dir =>
      val offlineCfg = SwayConfig(socketPath = dir.resolve("missing.sock").toString)
      for
        offlineStatus <- new SwayService(dir, IO.pure(offlineCfg)).status()
        _ = assert(!offlineStatus.connected)
        _ = assert(!offlineStatus.healthy)
        _ <- withFakeSway(dir).use { fake =>
          fake.windows += fake.WinState(11L, 2001L, Some("groot-chrome-bilibili"), None, "Bilibili", workspace = "backstage")
          fake.windows += fake.WinState(12L, 2002L, Some("groot-gamescope-botw"), Some("gamescope"), "Zelda BOTW", workspace = "backstage")
          fake.windows += fake.WinState(13L, 2003L, None, Some("groot-mpv-cam"), "Doorbell Cam", workspace = "backstage")
          // Duplicate class to test ambiguity 409
          fake.windows += fake.WinState(14L, 2004L, Some("dup-app"), None, "Dup 1", workspace = "backstage")
          fake.windows += fake.WinState(15L, 2005L, Some("dup-app"), None, "Dup 2", workspace = "backstage")

          val cfg = SwayConfig(socketPath = fake.socketPath.toString)
          SwayService.resource(dir, IO.pure(cfg)).use { svc =>
            val sdk = GraalCommandSdk(httpApp { SwayModule.routes(svc) })
            for
              st0 <- svc.status()
              _ = assert(st0.connected && st0.healthy)
              _ = assertEquals(st0.stageWindows.size, 0)
              _ = assertEquals(st0.backstageWindows.size, 5)

              // Unhealthy when HDMI-A-1 loses active state
              _ <- IO { fake.outputActive = false }
              unhealthy <- svc.status()
              _ = assert(unhealthy.connected && !unhealthy.healthy)
              _ <- IO { fake.outputActive = true }

              // Ambiguous class selector returns 409, missing returns 404
              amb <- sdk.call("sway.present", Json.obj("target" -> Json.fromString("dup-app")))
              _ = assertEquals(amb.hcursor.get[Int]("status"), Right(409))
              miss <- sdk.call("sway.present", Json.obj("target" -> Json.fromString("no-such-window")))
              _ = assertEquals(miss.hcursor.get[Int]("status"), Right(404))

              // 1. Bare class selector presents Zelda fullscreen onto stage
              p1 <- svc.present(target = "groot-gamescope-botw", mark = Some("active-game"))
              _ = assertEquals(p1.presentedConIds, Vector(12L))
              _ = assertEquals(p1.stageWindows.map(_.conId), Vector(12L))
              _ = assert(p1.stageWindows.head.fullscreen)
              _ = assertEquals(p1.stageWindows.head.marks, Vector("active-game"))

              // 2. Presenting Bilibili fullscreen automatically displaces Zelda back to backstage
              p2 <- svc.present(target = "class:groot-chrome-bilibili")
              _ = assertEquals(p2.stageWindows.map(_.conId), Vector(11L))
              stAfterSwap <- svc.status()
              _ = assert(stAfterSwap.backstageWindows.exists(_.conId == 12L))

              // 3. Split mode places Zelda (65%) + Bilibili (35%) side-by-side on stage
              pSplit <- svc.present(
                target = "mark:active-game",
                mode = PresentMode.split,
                secondaryTarget = Some("pid:2001"),
                ratio = 0.65
              )
              _ = assertEquals(pSplit.stageWindows.map(_.conId).sorted, Vector(11L, 12L))
              _ = assertEquals(pSplit.stageWindows.find(_.conId == 12L).get.rect.width, 1248)
              _ = assert(pSplit.stageWindows.forall(!_.fullscreen))

              // 4. PiP overlays Doorbell Cam in bottom-right corner without evicting split windows
              pPip <- svc.present(
                target = "groot-mpv-cam",
                mode = PresentMode.pip,
                corner = PipCorner.bottom_right,
                pipWidth = 480,
                pipHeight = 270,
                pipMargin = 20
              )
              pipWin = pPip.stageWindows.find(_.conId == 13L).get
              _ = assert(pipWin.floating && pipWin.sticky)
              _ = assertEquals((pipWin.rect.x, pipWin.rect.y, pipWin.rect.width, pipWin.rect.height), (1920 - 480 - 20, 1080 - 270 - 20, 480, 270))

              // 5. Dismiss only the PiP window back to backstage, then clear entire stage
              dPip <- svc.dismiss(target = Some("con:13"), close = false)
              _ = assertEquals(dPip.dismissedConIds, Vector(13L))
              _ = assertEquals(dPip.stageWindows.map(_.conId).sorted, Vector(11L, 12L))

              dAll <- svc.dismiss()
              _ = assertEquals(dAll.dismissedConIds.sorted, Vector(11L, 12L))
              _ = assertEquals(dAll.stageWindows, Vector.empty)

              // 6. Dismiss with close=true kills window
              dKill <- svc.dismiss(target = Some("15"), close = true)
              _ = assertEquals(dKill.dismissedConIds, Vector(15L))
              stFinal <- svc.status()
              _ = assert(!stFinal.backstageWindows.exists(_.conId == 15L))

              // 7. Raw command escape hatch and upstream failure mapping
              cmdOk <- svc.command("output HDMI-A-1 scale 1.0")
              _ = assertEquals(cmdOk.map(_.success), Vector(true))
              cmdFail <- sdk.call("sway.command", Json.obj("command" -> Json.fromString("fail-command")))
              _ = assertEquals(cmdFail.hcursor.get[Int]("status"), Right(502))
            yield ()
          }
        }
      yield ()
    }
  }

  test("screenshot invokes grim with output or window geometry, parses PNG/JPEG headers and enforces inline size limits") {
    tempDir.use { dir =>
      val mockGrim = dir.resolve("mock-grim.sh")
      val script =
        """#!/bin/sh
          |set -eu
          |fmt="png"
          |geom=""
          |out=""
          |while [ $# -gt 1 ]; do
          |  case "$1" in
          |    -t) fmt="$2"; shift 2 ;;
          |    -g) geom="$2"; shift 2 ;;
          |    -o) out="$2"; shift 2 ;;
          |    -q|-s) shift 2 ;;
          |    *) shift ;;
          |  esac
          |done
          |dest="$1"
          |printf '%s|%s|%s|%s' "$fmt" "$geom" "$out" "${WAYLAND_DISPLAY:-}" > "$dest.meta"
          |if [ "$fmt" = "png" ]; then
          |  # 25-byte PNG header for 960x540 (0x03c0 x 0x021c)
          |  printf '\211PNG\r\n\032\n\000\000\000\rIHDR\000\000\003\300\000\000\002\034\010\006\000\000\000' > "$dest"
          |else
          |  # Minimal JPEG SOI + SOF0 for 640x360 (0x0280 x 0x0168) + EOI
          |  printf '\377\330\377\300\000\013\010\001\150\002\200\003\001\021\000\002\021\000\003\021\000\377\331' > "$dest"
          |fi
          |""".stripMargin
      for
        _ <- IO.blocking {
          Files.writeString(mockGrim, script, UTF_8)
          Files.setPosixFilePermissions(mockGrim, PosixFilePermissions.fromString("rwxr-xr-x"))
          Files.writeString(dir.resolve("wayland-1"), "", UTF_8)
        }
        _ <- withFakeSway(dir).use { fake =>
          fake.windows += fake.WinState(21L, 3001L, Some("groot-chrome-test"), None, "Test", workspace = "stage", x = 100, y = 50, width = 960, height = 540)
          val cfg = SwayConfig(
            socketPath = fake.socketPath.toString,
            grimBinary = mockGrim.toString,
            maxInlineBytes = 4096
          )
          val svc = new SwayService(dir, IO.pure(cfg))
          for
            pngShot <- svc.screenshot(includeBase64 = true)
            _ = assertEquals((pngShot.mimeType, pngShot.width, pngShot.height), ("image/png", 960, 540))
            _ = assert(pngShot.base64.nonEmpty)
            meta1 <- IO.blocking(Files.readString(Path.of(pngShot.path + ".meta"), UTF_8))
            _ = assertEquals(meta1, "png||HDMI-A-1|wayland-1")

            jpgShot <- svc.screenshot(target = Some("groot-chrome-test"), format = ScreenshotFormat.jpeg, quality = 75)
            _ = assertEquals((jpgShot.mimeType, jpgShot.width, jpgShot.height), ("image/jpeg", 640, 360))
            meta2 <- IO.blocking(Files.readString(Path.of(jpgShot.path + ".meta"), UTF_8))
            _ = assertEquals(meta2, "jpeg|100,50 960x540||wayland-1")
          yield ()
        }
      yield ()
    }
  }
