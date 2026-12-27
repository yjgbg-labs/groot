package groot.gamepad

import cats.effect.{Deferred, IO}
import cats.effect.std.Queue
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.core.config.ConfigLoader
import groot.core.graaljs.{GraalCommandSdk, GraalJsConfig, GraalManager}
import groot.core.graaljs.GraalTestSupport.*
import groot.core.kv.KvService
import java.io.{InputStream, PipedInputStream, PipedOutputStream}
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentHashMap
import scala.collection.mutable.ArrayBuffer
import scala.concurrent.duration.*
import munit.CatsEffectSuite

class GamepadSuite extends CatsEffectSuite:

  private def encodeEvdevFrame(evType: Int, evCode: Int, evVal: Int): Array[Byte] =
    val buf = ByteBuffer.allocate(24).order(ByteOrder.LITTLE_ENDIAN)
    buf.putLong(0L)
    buf.putLong(0L)
    buf.putShort(evType.toShort)
    buf.putShort(evCode.toShort)
    buf.putInt(evVal)
    buf.array()

  test("GamepadConfig and GamepadButton normalize aliases and sort modifiers before face buttons") {
    assertEquals(ConfigLoader.parseSection("", GamepadModule.config), Right(GamepadConfig()))
    assert(ConfigLoader.parseSection("gamepad { defaultCooldownMs = -1 }", GamepadModule.config).isLeft)
    assert(ConfigLoader.parseSection("""gamepad { defaultTimeout = "bad" }""", GamepadModule.config).isLeft)

    assertEquals(
      GamepadButton.normalizeSet(Vector("a", "home", "a")),
      Right(Vector(GamepadButton.GUIDE, GamepadButton.A))
    )
    assertEquals(
      GamepadButton.normalizeSet(Vector("right", "l1", "r2")),
      Right(Vector(GamepadButton.LB, GamepadButton.RT, GamepadButton.DPAD_RIGHT))
    )
    assert(GamepadButton.normalizeSet(Vector.empty).isLeft)
    assert(GamepadButton.normalizeSet(Vector("NO_SUCH_BTN")).isLeft)
  }

  test("GamepadChordEngine coexists cleanly across GUIDE short-press, GUIDE long-hold, and GUIDE+DPAD/button modifier chords") {
    var scheduledTask: Option[() => Unit] = None
    val fakeTimer = new HoldTimerScheduler:
      override def schedule(delayMs: Long)(task: => Unit): () => Unit =
        val fn = () => task
        scheduledTask = Some(fn)
        () => {
          if scheduledTask.contains(fn) then scheduledTask = None
        }

    val fired = ArrayBuffer.empty[(String, Int)]
    val engine = new GamepadChordEngine(
      timer = fakeTimer,
      onFire = (fc, _, _) => fired += ((fc.name, fc.holdMs))
    )

    engine.setBindings(
      Vector(
        ChordSpec("guide-tap", Set(GamepadButton.GUIDE), Vector(GamepadButton.GUIDE), holdMs = 0, cooldownMs = 100),
        ChordSpec("guide-hold", Set(GamepadButton.GUIDE), Vector(GamepadButton.GUIDE), holdMs = 850, cooldownMs = 100),
        ChordSpec(
          "seek-fwd",
          Set(GamepadButton.GUIDE, GamepadButton.DPAD_RIGHT),
          Vector(GamepadButton.GUIDE, GamepadButton.DPAD_RIGHT),
          holdMs = 0,
          cooldownMs = 50
        ),
        ChordSpec(
          "lt-a",
          Set(GamepadButton.LT, GamepadButton.A),
          Vector(GamepadButton.LT, GamepadButton.A),
          holdMs = 0,
          cooldownMs = 50
        )
      )
    )

    // 1. Hold GUIDE, tap DPAD_RIGHT twice via EV_ABS ABS_HAT0X, then release GUIDE -> only seek-fwd x2, zero guide-tap misfire!
    engine.processInputEvent(EvdevCodes.EvKey, 0x13c, 1, 1000L, "8BitDo", "/dev/input/event14")
    assert(scheduledTask.isDefined, "Expected long-hold timer armed on GUIDE down")
    assertEquals(fired.toVector, Vector.empty)

    engine.processInputEvent(EvdevCodes.EvAbs, EvdevCodes.AbsHat0X, 1, 1100L, "8BitDo", "/dev/input/event14")
    assert(scheduledTask.isEmpty, "Pressing chord button must cancel single-key GUIDE hold timer")
    assertEquals(fired.toVector, Vector(("seek-fwd", 0)))

    engine.processInputEvent(EvdevCodes.EvAbs, EvdevCodes.AbsHat0X, 0, 1150L, "8BitDo", "/dev/input/event14")
    engine.processInputEvent(EvdevCodes.EvAbs, EvdevCodes.AbsHat0X, 1, 1250L, "8BitDo", "/dev/input/event14")
    engine.processInputEvent(EvdevCodes.EvAbs, EvdevCodes.AbsHat0X, 0, 1300L, "8BitDo", "/dev/input/event14")
    engine.processInputEvent(EvdevCodes.EvKey, 0x13c, 0, 1350L, "8BitDo", "/dev/input/event14")
    assertEquals(fired.toVector, Vector(("seek-fwd", 0), ("seek-fwd", 0)))

    // 2. Clean short tap on GUIDE (< 850ms) -> fires guide-tap on release
    fired.clear()
    engine.processInputEvent(EvdevCodes.EvKey, 0x13c, 1, 2000L, "8BitDo", "/dev/input/event14")
    engine.processInputEvent(EvdevCodes.EvKey, 0x13c, 0, 2200L, "8BitDo", "/dev/input/event14")
    assertEquals(fired.toVector, Vector(("guide-tap", 0)))

    // 3. Long hold on GUIDE (>= 850ms) -> fires guide-hold on timer and does NOT fire guide-tap on release
    fired.clear()
    engine.processInputEvent(EvdevCodes.EvKey, 0x13c, 1, 3000L, "8BitDo", "/dev/input/event14")
    assert(scheduledTask.isDefined)
    scheduledTask.get.apply()
    assertEquals(fired.toVector, Vector(("guide-hold", 850)))
    engine.processInputEvent(EvdevCodes.EvKey, 0x13c, 0, 4100L, "8BitDo", "/dev/input/event14")
    assertEquals(fired.toVector, Vector(("guide-hold", 850)))

    // 4. Analog LT (ABS_Z) + A button chord
    fired.clear()
    engine.processInputEvent(EvdevCodes.EvAbs, EvdevCodes.AbsZ, 220, 5000L, "8BitDo", "/dev/input/event14")
    engine.processInputEvent(EvdevCodes.EvKey, 0x130, 1, 5050L, "8BitDo", "/dev/input/event14")
    assertEquals(fired.toVector, Vector(("lt-a", 0)))
  }

  test("GamepadService reads 24-byte evdev stream without grabbing, dispatches cached GraalJS handlers for chords and 8BitDo dock/connect, and persists in KV") {
    temporary.use { home =>
      val inputDir = home.resolve("dev-input")
      val sysClassDir = home.resolve("sys-class-input")
      val sysUsbDir = home.resolve("sys-usb")
      val pipes = new ConcurrentHashMap[Path, PipedOutputStream]()

      val mockOpener = new EvdevStreamOpener:
        override def openReadOnly(path: Path): InputStream =
          val out = new PipedOutputStream()
          val in = new PipedInputStream(out, 4096)
          pipes.put(path, out)
          in

      def createControllerFiles(evName: String, devName: String): IO[Path] = IO.blocking {
        Files.createDirectories(inputDir)
        val evFile = inputDir.resolve(evName)
        Files.writeString(evFile, "", UTF_8)
        val sysDev = sysClassDir.resolve(evName).resolve("device")
        Files.createDirectories(sysDev.resolve("js0"))
        Files.writeString(sysDev.resolve("name"), devName, UTF_8)
        evFile
      }

      val cfg = GamepadConfig(
        enabled = true,
        inputDir = inputDir.toString,
        sysClassInputDir = sysClassDir.toString,
        sysUsbDir = sysUsbDir.toString,
        pollInterval = "10s",
        defaultCooldownMs = 50
      )

      for
        evPath <- createControllerFiles("event0", "8BitDo Ultimate Wireless Controller")
        _ <- IO.blocking(Files.createDirectories(sysUsbDir))
        sdkRef <- Deferred[IO, GraalCommandSdk]
        eventsQueue <- Queue.unbounded[IO, String]
        kv = KvService.forHome(home)
        _ <- GraalManager.resource(home.resolve("graaljs"), sdkRef.get, Signal.constant(GraalJsConfig())).use { graaljs =>
          GamepadService.resource(kv, graaljs, IO.pure(cfg), mockOpener).use { svc =>
            val app = httpApp {
              GamepadModule.routes(svc)
              command[Unit]("record") {
                val msg = param[String]("msg", "msg")
                handle { eventsQueue.offer(msg.value) }
              }
            }
            for
              _ <- sdkRef.complete(GraalCommandSdk(app))
              st0 <- svc.status
              _ = assert(st0.connected)
              _ = assertEquals(st0.devices.map(_.name), Vector("8BitDo Ultimate Wireless Controller"))

              // Bind GUIDE + A chord
              info <- svc.add(
                name = "open-wiliwili",
                enabled = true,
                description = Some("Launch or focus wiliwili"),
                req = GamepadAddRequest(
                  buttons = Some(Vector("guide", "a")),
                  code = """await tools.record({ msg: event.binding + ":" + event.buttons.join("+") + ":" + event.deviceName });"""
                )
              )
              _ = assertEquals(info.trigger, "GUIDE+A")

              // Duplicate trigger rejected with 409
              dup <- svc.add(
                "conflict-bind",
                true,
                None,
                GamepadAddRequest(buttons = Some(Vector("A", "HOME")), code = "return 1;")
              ).attempt
              _ = assert(dup.left.exists { case e: GamepadFailure => e.code == "trigger_conflict"; case _ => false })

              // Bind dock & connect lifecycle triggers
              _ <- svc.add(
                name = "on-dock",
                enabled = true,
                description = Some("Sleep TV on charging dock"),
                req = GamepadAddRequest(
                  lifecycle = Some(GamepadLifecycleTrigger.dock),
                  code = """await tools.record({ msg: "docked:" + event.docked });"""
                )
              )
              _ <- svc.add(
                name = "on-pickup",
                enabled = true,
                description = Some("Wake TV on controller pickup"),
                req = GamepadAddRequest(
                  lifecycle = Some(GamepadLifecycleTrigger.connect),
                  code = """await tools.record({ msg: "pickup:" + event.lifecycle });"""
                )
              )

              // Feed real 24-byte Linux evdev GUIDE down + A down + A up + GUIDE up frames
              _ <- IO.blocking {
                val out = pipes.get(evPath)
                assert(out != null, "Expected event0 stream opened")
                out.write(encodeEvdevFrame(EvdevCodes.EvKey, 0x13c, 1))
                out.write(encodeEvdevFrame(EvdevCodes.EvKey, 0x130, 1))
                out.write(encodeEvdevFrame(EvdevCodes.EvSyn, 0, 0))
                out.write(encodeEvdevFrame(EvdevCodes.EvKey, 0x130, 0))
                out.write(encodeEvdevFrame(EvdevCodes.EvKey, 0x13c, 0))
                out.flush()
              }
              ev1 <- eventsQueue.take.timeout(10.seconds)
              _ = assertEquals(ev1, "open-wiliwili:GUIDE+A:8BitDo Ultimate Wireless Controller")
              _ <- awaitUntil(svc.list)(_.exists(b => b.name == "open-wiliwili" && b.succeeded == 1L))

              // Simulate placing controller on 8BitDo charging dock (2dc8:3109 IDLE) + USB disconnect
              _ <- IO.blocking {
                val usbDock = sysUsbDir.resolve("1-4")
                Files.createDirectories(usbDock)
                Files.writeString(usbDock.resolve("idVendor"), "2dc8\n", UTF_8)
                Files.writeString(usbDock.resolve("idProduct"), "3109\n", UTF_8)
                Files.deleteIfExists(evPath)
                Option(pipes.remove(evPath)).foreach(_.close())
              }
              evDock <- eventsQueue.take.timeout(10.seconds)
              _ = assertEquals(evDock, "docked:true")

              // Simulate picking controller back up off dock -> hotplug connect
              _ <- IO.blocking {
                Files.deleteIfExists(sysUsbDir.resolve("1-4").resolve("idProduct"))
                Files.writeString(evPath, "", UTF_8)
                svc.scanDevicesOnce(cfg)
              }
              evPickup <- eventsQueue.take.timeout(10.seconds)
              _ = assertEquals(evPickup, "pickup:connect")
            yield ()
          } *>
            GamepadService.resource(kv, graaljs, IO.pure(cfg.copy(enabled = false)), mockOpener).use { restarted =>
              for
                listed <- restarted.list
                _ = assertEquals(listed.map(_.name), Vector("on-dock", "on-pickup", "open-wiliwili"))
                got <- restarted.get("open-wiliwili")
                _ = assert(got.code.contains("tools.record"))
                _ <- restarted.remove("open-wiliwili")
                afterRm <- restarted.list
                _ = assertEquals(afterRm.map(_.name), Vector("on-dock", "on-pickup"))
              yield ()
            }
        }
      yield ()
    }.timeout(45.seconds)
  }
