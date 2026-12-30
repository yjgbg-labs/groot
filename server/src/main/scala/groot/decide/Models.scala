package groot.decide

import framework.model.JsonModel
import framework.validation.*

final case class DecideConfig(
    @httpUrl apiBaseUrl: String = "http://127.0.0.1:18082/v1",
    @contract[String](
      s => !s.contains('\u0000') && !s.contains('\r') && !s.contains('\n'),
      "must not contain control characters"
    )
    apiKey: String = "",
    @nonBlank model: String = "Qwen3-1.7B-Q8_0",
    @nonBlank modelsDir: String = "~/.local/share/llama-cpp/models",
    @httpUrl modelMirrorUrl: String = "https://modelscope.cn/models",
    @duration timeout: String = "30s",
    @range(1, 50) topLogprobs: Int = 20,
    useGrammar: Boolean = true,
    @range(4096, 16777216) maxResponseBytes: Int = 1024 * 1024
) derives JsonModel, Validator

final case class DecideFailure(code: String, message: String) extends RuntimeException(message)

enum DecideModelPreset derives JsonModel:
  case qwen3_0_6b, qwen3_1_7b, qwen3_4b, qwen3_4b_q8

  def repoAndFile: (String, String) = this match
    case DecideModelPreset.qwen3_0_6b   => ("Qwen/Qwen3-0.6B-GGUF", "Qwen3-0.6B-Q8_0.gguf")
    case DecideModelPreset.qwen3_1_7b   => ("Qwen/Qwen3-1.7B-GGUF", "Qwen3-1.7B-Q8_0.gguf")
    case DecideModelPreset.qwen3_4b     => ("Qwen/Qwen3-4B-GGUF", "Qwen3-4B-Q4_K_M.gguf")
    case DecideModelPreset.qwen3_4b_q8  => ("Qwen/Qwen3-4B-GGUF", "Qwen3-4B-Q8_0.gguf")

final case class DecideOption(
    @nonBlank id: String,
    @nonBlank label: String
) derives JsonModel, Validator

final case class DecideChoiceRequest(
    @nonBlank question: String,
    @contract[Option[String]](_.forall(!_.contains('\u0000')), "must not contain NUL")
    context: Option[String] = None,
    @contract[Vector[DecideOption]](
      opts =>
        opts.nonEmpty &&
          opts.size <= 26 &&
          opts.forall(o => o != null && Contracts.nonBlank(o.id) && Contracts.nonBlank(o.label)) &&
          opts.map(_.id.trim).distinct.size == opts.size,
      "options must contain 1..26 entries with non-blank unique ids and labels"
    )
    options: Vector[DecideOption],
    allowNone: Boolean = true,
    @contract[Double](d => d.isFinite && d >= 0.0 && d <= 1.0, "minConfidence must be in 0.0..1.0")
    minConfidence: Double = 0.0,
    @nonBlank model: Option[String] = None
) derives JsonModel, Validator

final case class DecideOptionScore(
    id: String,
    probability: Double
) derives JsonModel

final case class DecideChoiceResult(
    selectedId: Option[String],
    selectedIndex: Option[Int],
    confidence: Double,
    noneProbability: Double,
    scores: Vector[DecideOptionScore],
    model: String,
    durationMs: Long
) derives JsonModel

final case class DecideBinaryRequest(
    @nonBlank question: String,
    @nonBlank context: String,
    @contract[Double](d => d.isFinite && d >= 0.0 && d <= 1.0, "threshold must be in 0.0..1.0")
    threshold: Double = 0.5,
    @nonBlank model: Option[String] = None
) derives JsonModel, Validator

final case class DecideBinaryResult(
    answer: Boolean,
    yesProbability: Double,
    noProbability: Double,
    confidence: Double,
    threshold: Double,
    model: String,
    durationMs: Long
) derives JsonModel

final case class DecideLocalModel(
    modelId: String,
    filename: String,
    path: String,
    sizeBytes: Long
) derives JsonModel

final case class DecideStatus(
    online: Boolean,
    apiBaseUrl: String,
    configuredModel: String,
    remoteModels: Vector[String],
    localModels: Vector[DecideLocalModel],
    error: Option[String] = None
) derives JsonModel

final case class DecidePullResult(
    modelId: String,
    repo: String,
    filename: String,
    savedPath: String,
    sizeBytes: Long,
    downloaded: Boolean,
    downloadUrl: String
) derives JsonModel
