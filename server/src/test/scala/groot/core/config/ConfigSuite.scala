package groot.core.config

import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import framework.http.ServerConfig
import framework.model.JsonModel
import framework.rpc.{CommandsScope, PlainText}
import framework.rpcDsl.*
import framework.runtime.DynamicServer
import framework.validation.*
import groot.{Configured, DynamicOverlayRegistry, GrootHome, GrootModule, Main, ModuleMacros}
import groot.fs.{FsConfig, FsLimit, FsModule, FsService, WriteResult}
import groot.fxtwitter.FxTwitterModule
import groot.graaljs.GraalJsModule
import groot.http.HttpModule
import groot.kv.KvService
import groot.kv.KvModule
import groot.notify.NotifyModule
import groot.sqlite.SqliteModule
import groot.telegram.TelegramModule
import java.net.{InetAddress, ServerSocket}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption}
import munit.CatsEffectSuite
import org.http4s.{Header, Headers, Method, Request, Uri}
import groot.http.JdkHttp
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

class ConfigSuite extends CatsEffectSuite:

  final class evenInt extends contract[Int](_ % 2 == 0, "must be even")

  @contract[SampleQuota](q => q.minItems <= q.maxItems, "minItems must not exceed maxItems")
  final case class SampleQuota(
      @min(0) minItems: Int = 0,
      @min(1) @max(100) @evenInt maxItems: Int = 10,
      @nonBlank tags: Vector[String] = Vector.empty
  ) derives JsonModel, Validator

  private val tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory("groot-config-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private def freePort(): Int =
    Using.resource(new ServerSocket(0, 50, InetAddress.getByName("127.0.0.1")))(_.getLocalPort)

  private def waitUntil(check: IO[Boolean], timeout: FiniteDuration = 5.seconds): IO[Unit] =
    def loop: IO[Unit] = check.flatMap(ok => if ok then IO.unit else IO.sleep(40.millis) *> loop)
    loop.timeout(timeout)

  test("ModuleMacros.discover finds all 36 GrootModule implementations, unique config sections, and mounts full OpenAPI app") {
    assertEquals(Main.modules.size, 36)
    val keys = Main.configSections.map(_.key)
    assertEquals(keys.distinct.size, keys.size)
    assert(keys.contains("server"))
    assert(keys.contains("log"))
    assert(keys.contains("fxTwitter"))
    assert(keys.contains("bilibili"))
    assert(keys.contains("decide"))
    assert(keys.contains("qishui"))
    assert(keys.contains("mgtv"))
    assert(keys.contains("command"))
    assert(keys.contains("notifications"))
    assert(keys.contains("okx"))
    assert(keys.contains("webhook"))
    assert(keys.contains("resend"))
    assert(keys.contains("sway"))
    assert(keys.contains("gamescope"))
    assert(keys.contains("mpv"))
    assert(keys.contains("cast"))
    assert(keys.contains("gamepad"))
    assert(keys.contains("singbox"))
    assert(keys.contains("vod"))

    tempDir.use { dir =>
      (for
        _ <- Resource.eval(IO.blocking(Files.writeString(dir.resolve("application.conf"), "webhook { enabled = false }\ncast { enabled = false }\ngamepad { enabled = false }\n")))
        configs <- ConfigLoader.sectionsResource(
          resolvePath = IO.pure(ApplicationConfig.resolveConfigFile(dir)),
          sections = Main.configSections
        )
        given ConfigRegistry = configs
        dynamicOverlay <- Resource.eval(DynamicOverlayRegistry.create)
        registrars <- ModuleMacros.assemble((GrootHome(dir), dynamicOverlay))
      yield (configs, dynamicOverlay, registrars)).use { (configs, dynamicOverlay, registrars) =>
        val app = httpApp {
          openapi {
            endpoint("/openapi.json")
            info {
              title("Groot")
              version("1.0.0")
            }
          }
          registrars.foreach(_(using summon))
          command[PlainText]("health") {
            handle { IO.pure(PlainText("ok")) }
          }
        }
        val appSignal = dynamicOverlay.bind(app)
        val http = DynamicServer.httpApp(appSignal, configs.signal(ApplicationConfig.ServerSection).map(_.toSettings))
        for
          _ <- dynamicOverlay.sdk(configs.get(ApplicationConfig.ServerSection).map(_.toSettings))
          req = Request[IO](Method.GET, Uri.unsafeFromString("/openapi.json"))
          specText <- http.run(req).flatMap(_.bodyText.compile.string)
          parsed = new io.swagger.v3.parser.OpenAPIV3Parser().readContents(specText, null, null)
          _ = assert(parsed.getOpenAPI != null, s"OpenAPI parse errors: ${parsed.getMessages}")
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/okx/profile/list"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/schedule/list"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/notify/send"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/fxTwitter/status"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/sway/status"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/sway/present"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/gamescope/start"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/gamescope/list"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/mpv/play"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/mpv/control"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/cast/status"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/cast/receiver"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/gamepad/status"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/gamepad/add"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/qishui/search"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/qishui/stream"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/qishui/play"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/mgtv/search"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/mgtv/stream"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/mgtv/play"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/bilibili/play"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/vod/status"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/vod/probe"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/vod/categories"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/vod/sync"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/command/list"))
          _ = assert(parsed.getOpenAPI.getPaths.containsKey("/http"))
        yield ()
      }
    }
  }

  test("@contract and subclass annotations (@min, @max, custom extends contract[Int]) validate fields and class invariants") {
    assertEquals(Validator[SampleQuota].validate(SampleQuota(2, 10, Vector("a"))), Right(SampleQuota(2, 10, Vector("a"))))

    val fieldErrors = Validator[SampleQuota].validateIssues(
      SampleQuota(-1, 3, Vector("ok", "  "))
    )
    assertEquals(fieldErrors.map(_.path), Vector("minItems", "maxItems", "tags[1]"))

    val crossField = Validator[SampleQuota].validateIssues(SampleQuota(minItems = 20, maxItems = 10))
    assertEquals(crossField.map(_.path), Vector(""))
    assert(crossField.head.message.contains("minItems must not exceed maxItems"))
  }

  test("parseSections merges partial HOCON overrides, byte units, and comments across discovered module sections") {
    val hocon =
      """# Groot HOCON config
        |server.host = "127.0.0.1"
        |server.port = 19090
        |server.maxBodyBytes = 4MiB
        |server.accessLog = false
        |""".stripMargin +
      """
        |// Nested block + byte units
        |graaljs {
        |  engineBytes = 128MiB
        |  maxConcurrent = 24
        |  taskBytes = 8MiB
        |  resources {
        |    adb = 2
        |    cpu = 150.5
        |  }
        |}
        |
        |http {
        |  timeout = 45s
        |  maxBytes = 2MiB
        |}
        |
        |notifications {
        |  deliveryTimeout = 10s
        |  maxActiveTriggers = 128
        |}
        |
        |kv {
        |  file = "data/custom-kv.jsonl"
        |}
        |""".stripMargin

    val parsed = ConfigLoader.parseSections(hocon, Main.configSections)
    assert(parsed.isRight, s"Expected Right, got $parsed")
    val snap = parsed.toOption.get
    assert(ServerConfig().accessLog)
    val serverCfg = snap(ApplicationConfig.ServerSection)
    val graalCfg = snap(GraalJsModule.config)
    val httpCfg = snap(HttpModule.config)
    val notifyCfg = snap(NotifyModule.config)
    val kvCfg = snap(KvModule.config)
    assertEquals(serverCfg.host, "127.0.0.1")
    assertEquals(serverCfg.port, 19090)
    assertEquals(serverCfg.maxBodyBytes, 4L * 1024 * 1024)
    assertEquals(serverCfg.accessLog, false)
    assertEquals(serverCfg.toSettings.accessLog, false)
    assertEquals(graalCfg.engineBytes, 128L * 1024 * 1024)
    assertEquals(graalCfg.maxConcurrent, 24)
    assertEquals(graalCfg.taskBytes, 8L * 1024 * 1024)
    assertEquals(graalCfg.isolateBytes, (128L + 24L * 8L) * 1024 * 1024)
    assertEquals(graalCfg.resources, Map("adb" -> 2d, "cpu" -> 150.5d))
    assertEquals(httpCfg.timeout, "45s")
    assertEquals(httpCfg.maxBytes, 2 * 1024 * 1024)
    assertEquals(notifyCfg.deliveryTimeout, "10s")
    assertEquals(notifyCfg.maxActiveTriggers, 128)
    assertEquals(kvCfg.file, "data/custom-kv.jsonl")
    assertEquals(snap(SqliteModule.config).maxRows, 10000)
    assertEquals(snap(FxTwitterModule.config).baseUrl, "https://api.fxtwitter.com")
    assertEquals(snap(TelegramModule.config).apiBase, "https://api.telegram.org")
  }

  test("parseSections rejects unknown top-level/nested fields and aggregates annotation contract violations across sections") {
    val unknownTop = ConfigLoader.parseSections("noSuchSection.option = 1", Main.configSections)
    assert(unknownTop.isLeft)
    assert(unknownTop.swap.toOption.get.contains("Unknown config field 'noSuchSection'"))

    val unknown = ConfigLoader.parseSections("http.noSuchOption = 42", Main.configSections)
    assert(unknown.isLeft)
    assert(unknown.swap.toOption.get.contains("Unknown config field 'http.noSuchOption'"))

    val badMulti = ConfigLoader.parseSections(
      """server.port = 70000
        |notifications.deliveryRetry.backoff = 0.5
        |""".stripMargin,
      Main.configSections
    )
    assert(badMulti.isLeft)
    val msg = badMulti.swap.toOption.get
    assert(msg.contains("server.port"), msg)
    assert(msg.contains("notifications.deliveryRetry.backoff"), msg)

    val badBudget = ConfigLoader.parseSections(
      s"graaljs { engineBytes = 64MiB, maxConcurrent = 1024, taskBytes = ${Long.MaxValue / 512} }",
      Main.configSections
    )
    assert(badBudget.isLeft)
    assert(badBudget.swap.toOption.get.contains("engineBytes + maxConcurrent * taskBytes"))

    val badResources = ConfigLoader.parseSections(
      "graaljs.resources.adb = -1",
      Main.configSections
    )
    assert(badResources.isLeft)
    assert(badResources.swap.toOption.get.contains("graaljs.resources"))

    val badKv = ConfigLoader.parseSections(
      """kv.file = "   " """,
      Main.configSections
    )
    assert(badKv.isLeft)
    assert(badKv.swap.toOption.get.contains("kv.file"))
  }

  test("sectionsResource hot-reloads per-section Signal[IO, C] without spurious emissions on unrelated section changes") {
    tempDir.use { dir =>
      val confPath = dir.resolve("application.conf")
      val extraPath = dir.resolve("extra.conf")
      IO.blocking(Files.writeString(extraPath, "fs.maxEntries = 42\n", UTF_8)) *>
        ConfigLoader.sectionsResource(
          resolvePath = IO.pure(confPath),
          sections = Main.configSections,
          pollInterval = 100.millis
        ).use { registry =>
          val fsSignal = registry.signal(FsModule.config)
          val httpSignal = registry.signal(HttpModule.config)
          val fsSvc = new FsService(fsSignal.get)
          val sampleFile = dir.resolve("payload.txt")
          Ref.of[IO, Vector[FsConfig]](Vector.empty).flatMap { fsEventsRef =>
            fsSignal.discrete.evalMap(c => fsEventsRef.update(_ :+ c)).compile.drain.background.use { _ =>
              for
                init <- fsSignal.get
                _ = assertEquals(init, FsConfig())
                _ <- waitUntil(fsEventsRef.get.map(_.size == 1))

                // Unrelated section change (`http.timeout`) must NOT trigger `fsSignal.discrete`
                _ <- IO.blocking(Files.writeString(confPath, "http.timeout = 22s\n", UTF_8))
                _ <- waitUntil(httpSignal.get.map(_.timeout == "22s"))
                _ <- IO.sleep(150.millis)
                eventsAfterHttp <- fsEventsRef.get
                _ = assertEquals(eventsAfterHttp.size, 1)

                _ <- IO.blocking(
                  Files.writeString(
                    confPath,
                    """include "extra.conf"
                      |http.timeout = 22s
                      |fs.maxBytes = 16
                      |""".stripMargin,
                    UTF_8
                  )
                )
                _ <- waitUntil(fsSignal.get.map(c => c.maxBytes == 16 && c.maxEntries == 42))
                _ <- waitUntil(fsEventsRef.get.map(_.size == 2))
                tooBig <- fsSvc.write(sampleFile.toString, "0123456789abcdef_overflow").attempt
                _ = assert(tooBig.left.exists(_.isInstanceOf[FsLimit]))

                _ <- IO.blocking(Files.writeString(confPath, "fs { maxBytes = -5 }", UTF_8))
                _ <- IO.sleep(250.millis)
                afterInvalid <- fsSignal.get
                _ = assertEquals(afterInvalid.maxBytes, 16)

                tmp = dir.resolve("application.conf.tmp")
                _ <- IO.blocking {
                  Files.writeString(tmp, "fs.maxBytes = 1KiB\n", UTF_8)
                  Files.move(tmp, confPath, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
                }
                _ <- waitUntil(fsSignal.get.map(_.maxBytes == 1024))
                okWrite <- fsSvc.write(sampleFile.toString, "0123456789abcdef_overflow")
                _ = assertEquals(okWrite, WriteResult(25))

                _ <- IO.blocking(Files.deleteIfExists(confPath))
                _ <- waitUntil(fsSignal.get.map(_ == FsConfig()))
              yield ()
            }
          }
        }
    }
  }

  test("server.host, server.port, server.cors and server.maxBodyBytes hot-rebind live without restart") {
    tempDir.use { dir =>
      val confPath = dir.resolve("application.conf")
      val portA = freePort()
      val portB = freePort()
      IO.blocking(
        Files.writeString(
          confPath,
          s"""server {
             |  host = "127.0.0.1"
             |  port = $portA
             |  maxBodyBytes = 32
             |  cors.allowOrigins = "https://alpha.example"
             |}
             |""".stripMargin,
          UTF_8
        )
      ) *>
        (for
          registry <- ConfigLoader.sectionsResource(
            resolvePath = IO.pure(confPath),
            sections = Main.configSections,
            pollInterval = 100.millis
          )
          serverSig = registry.signal(ApplicationConfig.ServerSection)
          initServer <- Resource.eval(serverSig.get)
          app = httpApp {
            server {
              host(initServer.host)
              port(initServer.port)
              maxBodyBytes(initServer.maxBodyBytes)
            }
            command[PlainText]("health") {
              handle { IO.pure(PlainText("ok")) }
            }
            command[PlainText]("echo") {
              val text = body.text("payload")
              handle { IO.pure(PlainText(text.value)) }
            }
          }
          addrSig <- DynamicServer.resource(app, serverSig.map(_.toSettings))
          client <- JdkHttp.http4sClientResource(requestTimeout = Some(java.time.Duration.ofSeconds(3)))
        yield (addrSig, client)).use { (addrSig, client) =>
          def getHealth(port: Int, origin: String): IO[(Int, Option[String], String)] =
            val req = Request[IO](
              method = Method.GET,
              uri = Uri.unsafeFromString(s"http://127.0.0.1:$port/health"),
              headers = Headers(Header.Raw(CIString("Origin"), origin))
            )
            client.run(req).use { resp =>
              resp.bodyText.compile.string.map { text =>
                val allowOrigin = resp.headers.get(CIString("Access-Control-Allow-Origin")).map(_.head.value)
                (resp.status.code, allowOrigin, text)
              }
            }

          def postEcho(port: Int, payload: String): IO[Int] =
            val req = Request[IO](
              method = Method.POST,
              uri = Uri.unsafeFromString(s"http://127.0.0.1:$port/echo")
            ).withEntity(payload).putHeaders(Header.Raw(CIString("Content-Type"), "text/plain"))
            client.run(req).use(resp => IO.pure(resp.status.code))

          for
            initAddr <- addrSig.get
            _ = assertEquals(initAddr.getPort, portA)
            resA <- getHealth(portA, "https://alpha.example")
            _ = assertEquals(resA, (200, Some("https://alpha.example"), "ok"))
            statusTooLarge <- postEcho(portA, "x" * 64)
            _ = assertEquals(statusTooLarge, 413)

            _ <- IO.blocking(
              Files.writeString(
                confPath,
                s"""server {
                   |  host = "127.0.0.1"
                   |  port = $portB
                   |  maxBodyBytes = 1KiB
                   |  cors.allowOrigins = "https://beta.example"
                   |}
                   |""".stripMargin,
                UTF_8
              )
            )
            _ <- waitUntil(addrSig.get.map(_.getPort == portB))
            resB <- getHealth(portB, "https://beta.example")
            _ = assertEquals(resB, (200, Some("https://beta.example"), "ok"))
            statusOk <- postEcho(portB, "x" * 64)
            _ = assertEquals(statusOk, 200)

            oldPortAttempt <- getHealth(portA, "https://alpha.example").attempt
            _ = assert(oldPortAttempt.isLeft, "Expected old port listener to be closed after rebind")
          yield ()
        }
    }
  }

  test("kv.file defaults to kv.jsonl next to application.conf and hot-reloads on config change") {
    tempDir.use { dir =>
      val confPath = dir.resolve("application.conf")
      val customPath = dir.resolve("custom/store.jsonl")
      ConfigLoader.sectionsResource(
        resolvePath = IO.pure(confPath),
        sections = Main.configSections,
        pollInterval = 100.millis
      ).use { registry =>
        val kvSig = registry.signal(KvModule.config)
        KvService.resource(dir, kvSig.get).use { kv =>
          for
            _ <- kv.set("k", "from-default")
            _ = assert(Files.isRegularFile(dir.resolve("kv.jsonl")))
            _ <- IO.blocking(Files.writeString(confPath, s"""kv.file = "${customPath.toString}"\n""", UTF_8))
            _ <- waitUntil(kvSig.get.map(_.file == customPath.toString))
            missingInCustom <- kv.get("k")
            _ = assertEquals(missingInCustom, None)
            _ <- kv.set("k", "from-custom")
            _ = assert(Files.isRegularFile(customPath))
            _ <- IO.blocking(Files.deleteIfExists(confPath))
            _ <- waitUntil(kvSig.get.map(_.file.isEmpty))
            backToDefault <- kv.get("k")
            _ = assertEquals(backToDefault, Some("from-default"))
          yield ()
        }
      }
    }
  }

  final case class DagAlphaCfg(@nonBlank prefix: String = "alpha") derives JsonModel, Validator
  final case class DagSeed(log: Ref[IO, Vector[String]])
  final case class AlphaOut(value: String)
  final case class BetaOut(num: Int)
  final case class GammaExtra(tag: String)
  final case class DeltaOut(summary: String)

  object DagConsumerMod extends GrootModule[(AlphaOut, BetaOut, GammaExtra), DeltaOut]:
    override def service(in: (AlphaOut, BetaOut, GammaExtra)): ConfigRegistry ?=> Resource[IO, DeltaOut] =
      val (a, b, g) = in
      Resource.pure(DeltaOut(s"${a.value}:${b.num}:${g.tag}"))

    override def routes(svc: DeltaOut): CommandsScope ?=> Unit =
      command[PlainText]("dagSummary") {
        handle { IO.pure(PlainText(svc.summary)) }
      }

  object DagTupleOutMod extends GrootModule[(DagSeed, AlphaOut), (BetaOut, GammaExtra)]:
    override def service(in: (DagSeed, AlphaOut)): ConfigRegistry ?=> Resource[IO, (BetaOut, GammaExtra)] =
      val (seed, alpha) = in
      Resource.make(
        seed.log.update(_ :+ "acquire:tuple").as((BetaOut(alpha.value.length), GammaExtra("extra")))
      )(_ => seed.log.update(_ :+ "release:tuple"))

  object DagAlphaMod extends GrootModule[DagSeed, AlphaOut], Configured["dagAlpha", DagAlphaCfg]:
    override def service(seed: DagSeed): ConfigRegistry ?=> Resource[IO, AlphaOut] =
      Resource.make(
        currentConfig.flatMap(cfg => seed.log.update(_ :+ s"acquire:${cfg.prefix}").as(AlphaOut(cfg.prefix)))
      )(_ => seed.log.update(_ :+ "release:alpha"))

  object DagNoOpUnitMod extends GrootModule[Unit, Unit]:
    override def service(in: Unit): ConfigRegistry ?=> Resource[IO, Unit] =
      Resource.unit

  test("GrootModule[In, Out] + Configured[K, C] wires tuple dependencies in topological order, tears down in reverse order, and rejects invalid graphs at compile time") {
    tempDir.use { dir =>
      val confPath = dir.resolve("application.conf")
      for
        _ <- IO.blocking(Files.writeString(confPath, """dagAlpha { prefix = "configured-ok" }""", UTF_8))
        eventsRef <- Ref.of[IO, Vector[String]](Vector.empty)
        _ <- ConfigLoader.sectionsResource(
          resolvePath = IO.pure(confPath),
          sections = Vector(DagAlphaMod.config)
        ).use { registry =>
          given ConfigRegistry = registry
          // Deliberately pass modules in reverse dependency order to verify topological sorting
          ModuleMacros
            .wire((DagConsumerMod, DagTupleOutMod, DagAlphaMod, DagNoOpUnitMod), DagSeed(eventsRef))
            .use { registrars =>
              val app = httpApp {
                registrars.foreach(_(using summon))
              }
              val req = Request[IO](Method.GET, Uri.unsafeFromString("/dagSummary"))
              for
                during <- eventsRef.get
                _ = assertEquals(during, Vector("acquire:configured-ok", "acquire:tuple"))
                body <- app.httpApp.run(req).flatMap(_.bodyText.compile.string)
                _ = assertEquals(body, "configured-ok:13:extra")
              yield ()
            }
        }
        afterRelease <- eventsRef.get
        _ = assertEquals(
          afterRelease,
          Vector("acquire:configured-ok", "acquire:tuple", "release:tuple", "release:alpha")
        )
      yield ()
    }
  }

  test("ModuleMacros.wire rejects missing providers, duplicate providers, duplicate Configured keys, and dependency cycles at compile time") {
    val missingErr = compileErrors("""
      object MissingMod extends GrootModule[AlphaOut, BetaOut]:
        override def service(in: AlphaOut): ConfigRegistry ?=> Resource[IO, BetaOut] = Resource.pure(BetaOut(1))
      def runMissing(using ConfigRegistry) = ModuleMacros.wire((MissingMod, DagNoOpUnitMod), ())
    """)
    assert(missingErr.contains("Missing dependency"), missingErr)

    val dupProviderErr = compileErrors("""
      object DupA extends GrootModule[Unit, AlphaOut]:
        override def service(in: Unit): ConfigRegistry ?=> Resource[IO, AlphaOut] = Resource.pure(AlphaOut("a"))
      object DupB extends GrootModule[Unit, AlphaOut]:
        override def service(in: Unit): ConfigRegistry ?=> Resource[IO, AlphaOut] = Resource.pure(AlphaOut("b"))
      def runDup(using ConfigRegistry) = ModuleMacros.wire((DupA, DupB), ())
    """)
    assert(dupProviderErr.contains("Duplicate dependency provider"), dupProviderErr)

    val dupKeyErr = compileErrors("""
      object KeyA extends GrootModule[Unit, AlphaOut], Configured["sameKey", DagAlphaCfg]:
        override def service(in: Unit): ConfigRegistry ?=> Resource[IO, AlphaOut] = Resource.pure(AlphaOut("a"))
      object KeyB extends GrootModule[Unit, BetaOut], Configured["sameKey", DagAlphaCfg]:
        override def service(in: Unit): ConfigRegistry ?=> Resource[IO, BetaOut] = Resource.pure(BetaOut(2))
      def runDupKey(using ConfigRegistry) = ModuleMacros.wire((KeyA, KeyB), ())
    """)
    assert(dupKeyErr.contains("Duplicate Configured section key"), dupKeyErr)

    val cycleErr = compileErrors("""
      object Cycle1 extends GrootModule[BetaOut, AlphaOut]:
        override def service(in: BetaOut): ConfigRegistry ?=> Resource[IO, AlphaOut] = Resource.pure(AlphaOut("c1"))
      object Cycle2 extends GrootModule[AlphaOut, BetaOut]:
        override def service(in: AlphaOut): ConfigRegistry ?=> Resource[IO, BetaOut] = Resource.pure(BetaOut(2))
      def runCycle(using ConfigRegistry) = ModuleMacros.wire((Cycle1, Cycle2), ())
    """)
    assert(cycleErr.contains("Circular GrootModule dependency detected"), cycleErr)
  }

