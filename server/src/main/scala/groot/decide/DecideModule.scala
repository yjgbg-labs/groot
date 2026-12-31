package groot.decide

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry
import java.net.http.HttpClient

object DecideModule extends GrootModule[(GrootHome, HttpClient), DecideService], Configured["decide", DecideConfig]:
  override def service(in: (GrootHome, HttpClient)): ConfigRegistry ?=> Resource[IO, DecideService] =
    val (home, http) = in
    DecideService.resource(
      grootHome = home.path,
      config = currentConfig,
      httpClient = Some(http)
    )

  override def routes(service: DecideService): CommandsScope ?=> Unit = commands("decide") {
    description("Non-generative System-1 typed decision engine (multi-choice & binary yes/no with normalized probabilities) backed by configurable local GGUF / OpenAI-compatible models (e.g. Qwen3-1.7B, Qwen3-4B)")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid decision options, threshold or model preset") }
    val missing = response.json[ErrorBody](404) { description("Requested decision model is not installed") }
    val large = response.json[ErrorBody](413) { description("Decision response exceeds configured size limit") }
    val upstream = response.json[ErrorBody](502) { description("Decision inference server returned an error") }
    val unavailable = response.json[ErrorBody](503) { description("Local decision inference server is offline or unavailable") }
    val timedOut = response.json[ErrorBody](504) { description("Decision inference timed out") }

    recover { case e: DecideFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_decide"     => invalid(b)
        case "decide_not_found"   => missing(b)
        case "decide_limit"       => large(b)
        case "decide_unavailable" => unavailable(b)
        case "decide_timeout"     => timedOut(b)
        case _                    => upstream(b)
    }

    command[DecideStatus]("status") {
      description("Inspect decision server connectivity, active configured model, loaded remote models and local downloaded GGUF files")
      handle { service.status }
    }

    command[DecideChoiceResult]("choice") {
      description("Select the best matching option across 1..26 candidates in a single non-generative token step, returning normalized probabilities and optional NONE rejection")
      val input = body[DecideChoiceRequest]("Decision question, optional context, candidate options (1..26), allowNone, minConfidence and optional model override")
      handle { service.choice(input.value) }
    }

    command[DecideBinaryResult]("binary") {
      description("Evaluate a strict Yes/No condition on a piece of context in a single non-generative token step with calibrated yes/no probabilities and threshold")
      val input = body[DecideBinaryRequest]("Decision question, context text, probability threshold (default 0.5) and optional model override")
      handle { service.binary(input.value) }
    }

    command[DecidePullResult]("pull") {
      description("Download a GGUF decision model (e.g. preset qwen3_1_7b or qwen3_4b, or custom repo + filename) into decide.modelsDir")
      val preset = param[Option[DecideModelPreset]]("preset", "Built-in Qwen3 GGUF preset: qwen3_0_6b, qwen3_1_7b, qwen3_4b or qwen3_4b_q8")
      val repo = param[Option[String]]("repo", "Custom model repository '<org>/<repo>' when preset is omitted")
      val filename = param[Option[String]]("filename", "Custom GGUF filename '<name>.gguf' when preset is omitted")
      val force = param[Boolean]("force", "Re-download even if the GGUF file already exists locally") { default(false) }
      handle { service.pull(preset.value, repo.value, filename.value, force.value) }
    }
  }
