package groot.decide

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import framework.model.JsonModel
import framework.rpcDsl.*
import framework.validation.Validator
import groot.core.config.ConfigLoader
import groot.core.graaljs.GraalCommandSdk
import io.circe.Json
import io.circe.parser.parse
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.CopyOnWriteArrayList
import munit.CatsEffectSuite
import scala.jdk.CollectionConverters.*
import scala.util.Using

class DecideSuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory("groot-decide-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private def respondJson(ex: HttpExchange, status: Int, body: String): Unit =
    val bytes = body.getBytes(UTF_8)
    ex.getResponseHeaders.add("Content-Type", "application/json; charset=utf-8")
    ex.sendResponseHeaders(status, bytes.length)
    Using.resource(ex.getResponseBody)(_.write(bytes))
    ex.close()

  test("DecideConfig parses HOCON, validates constraints, and normalizes Qwen3 1.7B / 4B model IDs identically") {
    val hocon =
      """decide {
        |  apiBaseUrl = "http://127.0.0.1:18082/v1"
        |  model = "qwen3-4b"
        |  modelsDir = "~/models"
        |  timeout = "20s"
        |  topLogprobs = 15
        |  useGrammar = true
        |}
        |""".stripMargin
    val loaded = ConfigLoader.parseSection(hocon, DecideModule.config).fold(e => fail(e), identity)
    assertEquals(loaded.model, "qwen3-4b")
    assertEquals(loaded.topLogprobs, 15)
    assertEquals(DecideService.normalizeModelId("qwen3-1.7b"), "Qwen3-1.7B-Q8_0")
    assertEquals(DecideService.normalizeModelId("Qwen3-1.7B-Q8_0.gguf"), "Qwen3-1.7B-Q8_0")
    assertEquals(DecideService.normalizeModelId("qwen3-4b"), "Qwen3-4B-Q4_K_M")
    assertEquals(DecideService.normalizeModelId("qwen3_4b"), "Qwen3-4B-Q4_K_M")
    assertEquals(DecideService.normalizeModelId("Qwen3-4B-Q4_K_M.gguf"), "Qwen3-4B-Q4_K_M")

    assert(Validator[DecideConfig].validate(DecideConfig(apiBaseUrl = "bad-url")).isLeft)
    assert(Validator[DecideConfig].validate(DecideConfig(model = "   ")).isLeft)
    assert(Validator[DecideConfig].validate(DecideConfig(topLogprobs = 0)).isLeft)
  }

  test("decide.choice, decide.binary, decide.status and decide.pull work end-to-end across 1.7B and 4B models") {
    val seenModels = new CopyOnWriteArrayList[String]()
    val seenGrammars = new CopyOnWriteArrayList[String]()

    val mockServer = Resource.make(IO.blocking {
      val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
      server.createContext("/v1/models", ex => {
        respondJson(ex, 200, """{"object":"list","data":[{"id":"Qwen3-1.7B-Q8_0"},{"id":"Qwen3-4B-Q4_K_M"}]}""")
      })
      server.createContext("/v1/chat/completions", ex => {
        val bodyStr = new String(Using.resource(ex.getRequestBody)(_.readAllBytes()), UTF_8)
        val reqJson = parse(bodyStr).fold(throw _, identity)
        val c = reqJson.hcursor
        val mdl = c.get[String]("model").getOrElse("")
        seenModels.add(mdl)
        c.get[String]("grammar").toOption.foreach(seenGrammars.add)

        val userText = c.downField("messages").focus.flatMap(_.asArray).getOrElse(Vector.empty)
          .lastOption.flatMap(_.hcursor.get[String]("content").toOption).getOrElse("")

        if mdl == "Missing-Model" then
          respondJson(ex, 400, """{"error":{"message":"model not found: Missing-Model"}}""")
        else if mdl == "StrictOpenAI" && c.downField("grammar").succeeded then
          respondJson(ex, 400, """{"error":{"message":"Unrecognized request argument supplied: grammar"}}""")
        else if userText.contains("满足标准输出 Y") then
          respondJson(
            ex,
            200,
            s"""{"model":"$mdl","choices":[{"index":0,"message":{"role":"assistant","content":"Y"},"logprobs":{"content":[{"token":"Y","logprob":-0.10536,"top_logprobs":[{"token":"Y","logprob":-0.10536},{"token":"N","logprob":-2.30258}]}]}}]}"""
          )
        else if userText.contains("全部垃圾引流") then
          respondJson(
            ex,
            200,
            s"""{"model":"$mdl","choices":[{"index":0,"message":{"role":"assistant","content":"0"},"logprobs":{"content":[{"token":"0","logprob":-0.05,"top_logprobs":[{"token":"0","logprob":-0.05},{"token":"A","logprob":-3.5}]}]}}]}"""
          )
        else
          respondJson(
            ex,
            200,
            s"""{"model":"$mdl","choices":[{"index":0,"message":{"role":"assistant","content":"B"},"logprobs":{"content":[{"token":"B","logprob":-0.08,"top_logprobs":[{"token":"B","logprob":-0.08},{"token":"A","logprob":-2.8},{"token":"0","logprob":-4.1}]}]}}]}"""
          )
      })
      server.createContext("/mirror/Qwen/Qwen3-4B-GGUF/resolve/main/Qwen3-4B-Q4_K_M.gguf", ex => {
        val fakeGguf = Array.fill[Byte](8192)('G'.toByte)
        ex.getResponseHeaders.add("Content-Type", "application/octet-stream")
        ex.sendResponseHeaders(200, fakeGguf.length)
        Using.resource(ex.getResponseBody)(_.write(fakeGguf))
        ex.close()
      })
      server.start()
      (server, s"http://127.0.0.1:${server.getAddress.getPort}")
    }) { (server, _) => IO.blocking(server.stop(0)) }

    (tempDir, mockServer).tupled.use { case (home, (_, baseUrl)) =>
      val modelsDir = home.resolve("models")
      val cfg = DecideConfig(
        apiBaseUrl = s"$baseUrl/v1",
        model = "qwen3-1.7b",
        modelsDir = modelsDir.toString,
        modelMirrorUrl = s"$baseUrl/mirror"
      )
      DecideService.resource(grootHome = home, config = IO.pure(cfg)).use { svc =>
        val sdk = GraalCommandSdk(httpApp { DecideModule.routes(svc) })
        for
          // 1. Pull Qwen3-4B preset and verify status lists both remote and local models
          pullRes <- sdk.call("decide.pull", Json.obj("preset" -> Json.fromString("qwen3_4b")))
          _ = assertEquals(pullRes.hcursor.get[Int]("status"), Right(200), pullRes.noSpaces)
          pulled <- IO.fromEither(pullRes.hcursor.downField("body").as[DecidePullResult](using JsonModel[DecidePullResult].decoder))
          _ = assert(pulled.downloaded)
          _ = assertEquals(pulled.modelId, "Qwen3-4B-Q4_K_M")

          stRes <- sdk.call("decide.status", Json.obj())
          st <- IO.fromEither(stRes.hcursor.downField("body").as[DecideStatus](using JsonModel[DecideStatus].decoder))
          _ = assert(st.online)
          _ = assertEquals(st.configuredModel, "Qwen3-1.7B-Q8_0")
          _ = assertEquals(st.localModels.map(_.modelId), Vector("Qwen3-4B-Q4_K_M"))

          // 2. Multi-choice with default Qwen3-1.7B AND per-call override to Qwen3-4B (identical parameters!)
          choiceBody = Json.obj(
            "question" -> Json.fromString("选出官方正版剧集"),
            "context" -> Json.fromString("美剧 洛基"),
            "options" -> Json.arr(
              Json.obj("id" -> Json.fromString("BV_recap"), "label" -> Json.fromString("一口气看完洛基")),
              Json.obj("id" -> Json.fromString("ss340526"), "label" -> Json.fromString("[官方正版影视] 洛基 第一季"))
            )
          )
          c1Res <- sdk.call("decide.choice", choiceBody)
          c1 <- IO.fromEither(c1Res.hcursor.downField("body").as[DecideChoiceResult](using JsonModel[DecideChoiceResult].decoder))
          _ = assertEquals(c1.selectedId, Some("ss340526"))
          _ = assertEquals(c1.selectedIndex, Some(1))
          _ = assert(c1.confidence > 0.9)
          _ = assertEquals(c1.model, "Qwen3-1.7B-Q8_0")

          c4bRes <- sdk.call("decide.choice", choiceBody.deepMerge(Json.obj("model" -> Json.fromString("qwen3-4b"))))
          c4b <- IO.fromEither(c4bRes.hcursor.downField("body").as[DecideChoiceResult](using JsonModel[DecideChoiceResult].decoder))
          _ = assertEquals(c4b.selectedId, Some("ss340526"))
          _ = assertEquals(c4b.model, "Qwen3-4B-Q4_K_M")

          // 3. NONE rejection when all candidates are spam
          noneRes <- sdk.call(
            "decide.choice",
            Json.obj(
              "question" -> Json.fromString("选出正片"),
              "context" -> Json.fromString("全部垃圾引流"),
              "options" -> Json.arr(Json.obj("id" -> Json.fromString("spam1"), "label" -> Json.fromString("12秒需要自取")))
            )
          )
          noneBody <- IO.fromEither(noneRes.hcursor.downField("body").as[DecideChoiceResult](using JsonModel[DecideChoiceResult].decoder))
          _ = assertEquals(noneBody.selectedId, None)
          _ = assert(noneBody.noneProbability > 0.9)

          // 4. Standard OpenAI fallback when upstream rejects 'grammar'
          fallbackRes <- sdk.call("decide.choice", choiceBody.deepMerge(Json.obj("model" -> Json.fromString("StrictOpenAI"))))
          _ = assertEquals(fallbackRes.hcursor.get[Int]("status"), Right(200))

          // 5. Missing model returns 404 decide_not_found
          missingRes <- sdk.call("decide.choice", choiceBody.deepMerge(Json.obj("model" -> Json.fromString("Missing-Model"))))
          _ = assertEquals(missingRes.hcursor.get[Int]("status"), Right(404))

          // 6. Binary Yes/No judgment
          binRes <- sdk.call(
            "decide.binary",
            Json.obj(
              "question" -> Json.fromString("是否为重大紧急告警？"),
              "context" -> Json.fromString("生产集群主库连接池耗尽"),
              "threshold" -> Json.fromDoubleOrNull(0.8)
            )
          )
          binBody <- IO.fromEither(binRes.hcursor.downField("body").as[DecideBinaryResult](using JsonModel[DecideBinaryResult].decoder))
          _ = assert(binBody.answer)
          _ = assert(binBody.yesProbability > 0.85)
        yield ()
      }
    }
  }
