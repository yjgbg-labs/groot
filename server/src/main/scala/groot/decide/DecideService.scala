package groot.decide

import cats.effect.{IO, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import framework.validation.Contracts
import fs2.compression.{Compression, InflateParams}
import groot.core.http.JdkHttp
import io.circe.{ACursor, Json}
import io.circe.parser.parse
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, LinkOption, Path, StandardCopyOption}
import java.util.{Locale, UUID}
import java.util.concurrent.ConcurrentHashMap
import org.http4s.{Header, Headers, Method, Request, Response, Uri}
import org.http4s.client.Client
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

final class DecideService private (
    grootHome: Path,
    jdkClient: HttpClient,
    http: Client[IO],
    pullGate: Semaphore[IO],
    config: IO[DecideConfig]
):
  import DecideService.*

  def status: IO[DecideStatus] =
    for
      cfg <- config
      local <- listLocalModels(cfg)
      remoteAttempt <- fetchRemoteModels(cfg).attempt
    yield remoteAttempt match
      case Right(models) =>
        DecideStatus(
          online = true,
          apiBaseUrl = cfg.apiBaseUrl.trim,
          configuredModel = normalizeModelId(cfg.model),
          remoteModels = models,
          localModels = local,
          error = None
        )
      case Left(err) =>
        DecideStatus(
          online = false,
          apiBaseUrl = cfg.apiBaseUrl.trim,
          configuredModel = normalizeModelId(cfg.model),
          remoteModels = Vector.empty,
          localModels = local,
          error = Some(Option(err.getMessage).getOrElse(err.getClass.getSimpleName))
        )

  def choice(req: DecideChoiceRequest): IO[DecideChoiceResult] =
    for
      cfg <- config
      startedNs <- IO(System.nanoTime())
      optionKeys = req.options.indices.map(i => ('A' + i).toChar.toString).toVector
      validKeys = if req.allowNone then optionKeys :+ "0" else optionKeys
      effectiveModel = normalizeModelId(req.model.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.model.trim))
      prompt = buildChoiceUserPrompt(req, optionKeys)
      out <- runSingleTokenDecision(
        cfg = cfg,
        modelName = effectiveModel,
        systemPrompt = ChoiceSystemPrompt,
        userPrompt = prompt,
        validKeys = validKeys
      )
      (probs, actualModel) = out
      elapsedMs <- IO(math.max(1L, (System.nanoTime() - startedNs) / 1000000L))
    yield
      val noneProb = if req.allowNone then round6(probs.getOrElse("0", 0.0)) else 0.0
      val bestKey = validKeys.maxBy(k => probs.getOrElse(k, 0.0))
      val bestProb = round6(probs.getOrElse(bestKey, 0.0))
      val scores = req.options.zip(optionKeys).map { (opt, k) =>
        DecideOptionScore(opt.id.trim, round6(probs.getOrElse(k, 0.0)))
      }.sortBy(s => -s.probability)

      if bestKey == "0" || bestProb < req.minConfidence then
        DecideChoiceResult(
          selectedId = None,
          selectedIndex = None,
          confidence = bestProb,
          noneProbability = noneProb,
          scores = scores,
          model = actualModel,
          durationMs = elapsedMs
        )
      else
        val idx = bestKey.charAt(0) - 'A'
        DecideChoiceResult(
          selectedId = Some(req.options(idx).id.trim),
          selectedIndex = Some(idx),
          confidence = bestProb,
          noneProbability = noneProb,
          scores = scores,
          model = actualModel,
          durationMs = elapsedMs
        )

  def binary(req: DecideBinaryRequest): IO[DecideBinaryResult] =
    for
      cfg <- config
      startedNs <- IO(System.nanoTime())
      effectiveModel = normalizeModelId(req.model.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.model.trim))
      validKeys = Vector("Y", "N")
      prompt = buildBinaryUserPrompt(req)
      out <- runSingleTokenDecision(
        cfg = cfg,
        modelName = effectiveModel,
        systemPrompt = BinarySystemPrompt,
        userPrompt = prompt,
        validKeys = validKeys
      )
      (probs, actualModel) = out
      elapsedMs <- IO(math.max(1L, (System.nanoTime() - startedNs) / 1000000L))
    yield
      val yesP = round6(probs.getOrElse("Y", 0.0))
      val noP = round6(probs.getOrElse("N", math.max(0.0, 1.0 - yesP)))
      val ans = yesP >= req.threshold
      val conf = if ans then yesP else noP
      DecideBinaryResult(
        answer = ans,
        yesProbability = yesP,
        noProbability = noP,
        confidence = conf,
        threshold = req.threshold,
        model = actualModel,
        durationMs = elapsedMs
      )

  def pull(
      preset: Option[DecideModelPreset],
      repo: Option[String],
      filename: Option[String],
      force: Boolean
  ): IO[DecidePullResult] =
    val resolvedTargetEither: Either[DecideFailure, (String, String)] = (preset, repo.map(_.trim).filter(_.nonEmpty), filename.map(_.trim).filter(_.nonEmpty)) match
      case (Some(p), None, None) => Right(p.repoAndFile)
      case (None, Some(r), Some(f)) =>
        if !r.matches("^[A-Za-z0-9][A-Za-z0-9_.-]*/[A-Za-z0-9][A-Za-z0-9_.-]*$") then
          Left(DecideFailure("invalid_decide", s"Invalid model repo '$r': expected '<org>/<repo>'"))
        else if !f.matches("^[A-Za-z0-9][A-Za-z0-9_.-]*\\.gguf$") then
          Left(DecideFailure("invalid_decide", s"Invalid GGUF filename '$f': expected '<name>.gguf' without path separators"))
        else Right((r, f))
      case (Some(_), _, _) =>
        Left(DecideFailure("invalid_decide", "Provide either preset OR (repo and filename), not both"))
      case _ =>
        Left(DecideFailure("invalid_decide", "Provide preset (e.g. qwen3_1_7b, qwen3_4b) or both repo and filename"))

    IO.fromEither(resolvedTargetEither).flatMap { (targetRepo, targetFile) =>
      pullGate.permit.use { _ =>
        config.flatMap { cfg =>
          IO.blocking {
            val dir = resolveModelsDir(cfg, grootHome)
            Files.createDirectories(dir)
            val dest = dir.resolve(targetFile).normalize()
            if !dest.startsWith(dir) then
              throw DecideFailure("invalid_decide", s"Unsafe model destination path: $targetFile")

            val downloadUrl = buildModelDownloadUrl(cfg.modelMirrorUrl.trim, targetRepo, targetFile)
            val modelId = stripGgufSuffix(targetFile)
            if !force && Files.isRegularFile(dest) && Files.size(dest) > 1024L * 1024L then
              DecidePullResult(
                modelId = modelId,
                repo = targetRepo,
                filename = targetFile,
                savedPath = dest.toString,
                sizeBytes = Files.size(dest),
                downloaded = false,
                downloadUrl = downloadUrl
              )
            else
              val part = dir.resolve(s".download-$targetFile-${UUID.randomUUID()}.part")
              try
                val dlRes = sendGetFollowingRedirects(
                  jdkClient,
                  URI.create(downloadUrl),
                  java.time.Duration.ofMinutes(30),
                  HttpResponse.BodyHandlers.ofFile(part)
                )
                if dlRes.statusCode() != 200 then
                  throw DecideFailure("decide_upstream", s"Failed to download GGUF model ($downloadUrl): HTTP ${dlRes.statusCode()}")
                val bytes = Files.size(part)
                if bytes < 4096L then
                  throw DecideFailure("decide_upstream", s"Downloaded GGUF archive is unexpectedly small ($bytes bytes)")
                Files.move(part, dest, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
                DecidePullResult(
                  modelId = modelId,
                  repo = targetRepo,
                  filename = targetFile,
                  savedPath = dest.toString,
                  sizeBytes = bytes,
                  downloaded = true,
                  downloadUrl = downloadUrl
                )
              finally
                try Files.deleteIfExists(part) catch case _: Throwable => ()
          }
        }
      }
    }

  private def listLocalModels(cfg: DecideConfig): IO[Vector[DecideLocalModel]] = IO.blocking {
    val dir = resolveModelsDir(cfg, grootHome)
    if !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS) then Vector.empty
    else
      Using.resource(Files.list(dir)) { stream =>
        stream
          .iterator()
          .asScala
          .toVector
          .filter(p => Files.isRegularFile(p) && p.getFileName.toString.toLowerCase(Locale.ROOT).endsWith(".gguf"))
          .map { p =>
            val fn = p.getFileName.toString
            DecideLocalModel(stripGgufSuffix(fn), fn, p.toAbsolutePath.normalize().toString, Files.size(p))
          }
          .sortBy(_.filename)
      }
  }

  private def fetchRemoteModels(cfg: DecideConfig): IO[Vector[String]] =
    val timeout = Contracts.parseDuration(cfg.timeout).min(5.seconds)
    IO.defer {
      val url = cfg.apiBaseUrl.trim.stripSuffix("/") + "/models"
      val uri = Uri.fromString(url).fold(e => throw DecideFailure("invalid_decide", e.message), identity)
      val req = Request[IO](
        method = Method.GET,
        uri = uri,
        headers = buildHeaders(cfg)
      )
      http.run(req).use { resp =>
        readDecoded(resp, cfg.maxResponseBytes).flatMap { bytes =>
          if resp.status.code >= 400 then
            IO.raiseError(DecideFailure("decide_unavailable", s"HTTP ${resp.status.code} from $url"))
          else
            parse(new String(bytes, UTF_8)) match
              case Left(err) =>
                IO.raiseError(DecideFailure("decide_upstream", s"Invalid /models JSON: ${err.message}"))
              case Right(json) =>
                val dataArr = json.hcursor.downField("data").focus.flatMap(_.asArray).getOrElse(Vector.empty)
                val ids = dataArr.flatMap(j => j.hcursor.get[String]("id").toOption.map(_.trim).filter(_.nonEmpty)).distinct
                IO.pure(ids)
        }
      }
    }.timeoutTo(timeout, IO.raiseError(DecideFailure("decide_timeout", s"Timed out probing ${cfg.apiBaseUrl}/models")))

  private def runSingleTokenDecision(
      cfg: DecideConfig,
      modelName: String,
      systemPrompt: String,
      userPrompt: String,
      validKeys: Vector[String]
  ): IO[(Map[String, Double], String)] =
    def attemptCall(includeLlamaExtensions: Boolean): IO[(Map[String, Double], String)] =
      val timeout = Contracts.parseDuration(cfg.timeout)
      val grammarStr = buildSingleTokenGrammar(validKeys)
      val baseFields = Vector(
        "model" -> Json.fromString(modelName),
        "messages" -> Json.arr(
          Json.obj("role" -> Json.fromString("system"), "content" -> Json.fromString(systemPrompt)),
          Json.obj("role" -> Json.fromString("user"), "content" -> Json.fromString(userPrompt))
        ),
        "temperature" -> Json.fromDoubleOrNull(0.0),
        "max_tokens" -> Json.fromInt(1),
        "logprobs" -> Json.True,
        "top_logprobs" -> Json.fromInt(cfg.topLogprobs)
      )
      val extFields =
        if includeLlamaExtensions then
          Vector(
            "n_probs" -> Json.fromInt(cfg.topLogprobs),
            "chat_template_kwargs" -> Json.obj("enable_thinking" -> Json.False)
          ) ++ (if cfg.useGrammar then Vector("grammar" -> Json.fromString(grammarStr)) else Vector.empty)
        else Vector.empty

      val payloadBytes = Json.obj((baseFields ++ extFields)*).noSpaces.getBytes(UTF_8)
      IO.defer {
        val url = cfg.apiBaseUrl.trim.stripSuffix("/") + "/chat/completions"
        val uri = Uri.fromString(url).fold(e => throw DecideFailure("invalid_decide", e.message), identity)
        val req = Request[IO](
          method = Method.POST,
          uri = uri,
          headers = buildHeaders(cfg, isJsonPost = true),
          body = fs2.Stream.chunk(fs2.Chunk.array(payloadBytes))
        )
        http.run(req).use { resp =>
          readDecoded(resp, cfg.maxResponseBytes).flatMap { bytes =>
            val text = new String(bytes, UTF_8)
            val lowerText = text.toLowerCase(Locale.ROOT)
            if (resp.status.code == 400 || resp.status.code == 404) &&
              (lowerText.contains("model not found") || lowerText.contains("invalid model"))
            then
              IO.raiseError(
                DecideFailure(
                  "decide_not_found",
                  s"Decision model '$modelName' is not available on ${cfg.apiBaseUrl}; pull it via decide.pull first"
                )
              )
            else if (resp.status.code == 400 || resp.status.code == 422) && includeLlamaExtensions then
              IO.raiseError(DecideFailure("decide_retry_standard_openai", text.take(240)))
            else if resp.status.code == 503 || resp.status.code == 502 then
              IO.raiseError(DecideFailure("decide_unavailable", s"Decision model server unavailable (HTTP ${resp.status.code}): ${text.trim.take(240)}"))
            else if resp.status.code >= 400 then
              IO.raiseError(DecideFailure("decide_upstream", s"Decision model HTTP ${resp.status.code}: ${text.trim.take(240)}"))
            else
              parse(text) match
                case Left(err) =>
                  IO.raiseError(DecideFailure("decide_upstream", s"Invalid JSON from decision model: ${err.message}"))
                case Right(json) =>
                  IO.fromEither(extractNormalizedProbabilities(json, validKeys, modelName))
          }
        }
      }.timeoutTo(timeout, IO.raiseError(DecideFailure("decide_timeout", s"Decision inference timed out after $timeout")))
        .adaptError {
          case e: DecideFailure => e
          case e: java.net.ConnectException =>
            DecideFailure(
              "decide_unavailable",
              s"Cannot connect to local decision server at ${cfg.apiBaseUrl}: ${Option(e.getMessage).getOrElse("connection refused")}"
            )
          case e =>
            val msg = Option(e.getMessage).getOrElse(e.getClass.getSimpleName)
            if msg.toLowerCase(Locale.ROOT).contains("connection refused") then
              DecideFailure("decide_unavailable", s"Cannot connect to decision server at ${cfg.apiBaseUrl}: $msg")
            else DecideFailure("decide_upstream", s"Decision request failed: $msg")
        }

    attemptCall(includeLlamaExtensions = true).redeemWith(
      {
        case e: DecideFailure if e.code == "decide_retry_standard_openai" =>
          attemptCall(includeLlamaExtensions = false)
        case other => IO.raiseError(other)
      },
      IO.pure
    )

  private def buildHeaders(cfg: DecideConfig, isJsonPost: Boolean = false): Headers =
    val base = Vector(
      Header.Raw(CIString("Accept"), "application/json"),
      Header.Raw(CIString("Accept-Encoding"), "gzip, deflate")
    ) ++
      (if isJsonPost then Vector(Header.Raw(CIString("Content-Type"), "application/json; charset=utf-8")) else Vector.empty) ++
      Option(cfg.apiKey).map(_.trim).filter(_.nonEmpty).map(k => Header.Raw(CIString("Authorization"), s"Bearer $k")).toVector
    Headers(base)

object DecideService:
  private val registry = new ConcurrentHashMap[Path, DecideService]()

  private[groot] def lookup(grootHome: Path): Option[DecideService] =
    Option(registry.get(grootHome.toAbsolutePath.normalize()))

  private val ChoiceSystemPrompt =
    "你是严谨的System-1结构化决策引擎。请通盘横向对比全部候选项，仅输出最符合要求的单个选项代号字符，严禁输出任何思考过程、标点或解释。\n/no_think"

  private val BinarySystemPrompt =
    "你是严谨的System-1二元判定引擎。满足条件仅输出 Y，不满足条件仅输出 N，严禁输出任何思考过程、标点或解释。\n/no_think"

  def resource(
      grootHome: Path = groot.core.config.ApplicationConfig.defaultHome,
      config: IO[DecideConfig] = IO.pure(DecideConfig()),
      httpClient: Option[HttpClient] = None,
      registerGlobal: Boolean = false
  ): Resource[IO, DecideService] =
    val key = grootHome.toAbsolutePath.normalize()
    for
      jdk <- JdkHttp.sharedOrManaged(httpClient)
      pullGate <- Resource.eval(Semaphore[IO](1))
      svc <- Resource.make(
        IO {
          val instance = new DecideService(key, jdk, JdkHttp.fromJdkClient(jdk), pullGate, config)
          if registerGlobal then registry.put(key, instance)
          instance
        }
      )(instance =>
        IO {
          if registerGlobal then registry.remove(key, instance)
          ()
        }
      )
    yield svc

  private[decide] def stripGgufSuffix(name: String): String =
    val t = Option(name).map(_.trim).getOrElse("")
    if t.toLowerCase(Locale.ROOT).endsWith(".gguf") && t.length > 5 then t.dropRight(5) else t

  /** Normalizes preset aliases ('qwen3-1.7b', 'qwen3_4b', etc.) and '.gguf' filenames into router model IDs. */
  private[decide] def normalizeModelId(raw: String): String =
    val t = stripGgufSuffix(raw)
    t.toLowerCase(Locale.ROOT).replace('-', '_') match
      case "qwen3_0_6b" | "qwen3_0.6b" => stripGgufSuffix(DecideModelPreset.qwen3_0_6b.repoAndFile._2)
      case "qwen3_1_7b" | "qwen3_1.7b" => stripGgufSuffix(DecideModelPreset.qwen3_1_7b.repoAndFile._2)
      case "qwen3_4b"                  => stripGgufSuffix(DecideModelPreset.qwen3_4b.repoAndFile._2)
      case "qwen3_4b_q8"               => stripGgufSuffix(DecideModelPreset.qwen3_4b_q8.repoAndFile._2)
      case _                           => t

  private[decide] def resolveModelsDir(cfg: DecideConfig, grootHome: Path): Path =
    val userHome = System.getProperty("user.home", "")
    val raw = cfg.modelsDir.trim
    if raw == "~" then Path.of(userHome).toAbsolutePath.normalize()
    else if raw.startsWith("~/") then Path.of(userHome, raw.drop(2)).toAbsolutePath.normalize()
    else
      val p = Path.of(raw)
      (if p.isAbsolute then p else grootHome.resolve(p)).toAbsolutePath.normalize()

  private[decide] def buildModelDownloadUrl(mirrorBase: String, repo: String, filename: String): String =
    val cleanBase = mirrorBase.stripSuffix("/")
    if cleanBase.contains("modelscope.cn") then
      s"$cleanBase/$repo/resolve/master/$filename"
    else
      s"$cleanBase/$repo/resolve/main/$filename"

  private[decide] def buildSingleTokenGrammar(validKeys: Vector[String]): String =
    val alts = validKeys.map(k => s"\"$k\"").mkString(" | ")
    s"root ::= $alts\n"

  private[decide] def buildChoiceUserPrompt(req: DecideChoiceRequest, optionKeys: Vector[String]): String =
    val sb = new StringBuilder(512)
    sb.append("【判定任务】\n").append(req.question.trim).append("\n\n")
    req.context.map(_.trim).filter(_.nonEmpty).foreach { ctx =>
      sb.append("【上下文】\n").append(ctx).append("\n\n")
    }
    sb.append("【候选列表】\n")
    req.options.zip(optionKeys).foreach { (opt, k) =>
      sb.append(k).append(": ").append(opt.label.trim.replace('\n', ' ')).append('\n')
    }
    if req.allowNone then
      sb.append("0: 以上所有候选均不符合要求（全部排除）\n")
    val rangeHint =
      if req.options.size == 1 then "A"
      else s"A-${optionKeys.last}"
    val hint = if req.allowNone then s"$rangeHint 或 0" else rangeHint
    sb.append("\n仅输出唯一代号（").append(hint).append("）：")
    sb.toString

  private[decide] def buildBinaryUserPrompt(req: DecideBinaryRequest): String =
    s"【判定标准】\n${req.question.trim}\n\n【待判内容】\n${req.context.trim}\n\n满足标准输出 Y，不满足输出 N："

  private[decide] def extractNormalizedProbabilities(
      json: Json,
      validKeys: Vector[String],
      fallbackModel: String
  ): Either[DecideFailure, (Map[String, Double], String)] =
    val root = json.hcursor
    val actualModel = root.get[String]("model").toOption.map(_.trim).filter(_.nonEmpty).getOrElse(fallbackModel)
    val choices = root.downField("choices").focus.flatMap(_.asArray).getOrElse(Vector.empty)
    choices.headOption match
      case None =>
        Left(DecideFailure("decide_upstream", "Decision response did not contain any choices"))
      case Some(choiceJson) =>
        val cc = choiceJson.hcursor
        val rawContent = cc.downField("message").get[String]("content").toOption
          .orElse(cc.get[String]("text").toOption)
          .getOrElse("")
        val strippedContent = rawContent.replaceAll("(?s)<think>.*?</think>", "").trim.toUpperCase(Locale.ROOT)
        val validSet = validKeys.toSet

        // Collect (key -> logprob) pairs from OpenAI logprobs.content[*].top_logprobs or llama.cpp completion_probabilities
        val collectedLogprobs = collectTopLogprobs(cc, validSet)

        if collectedLogprobs.nonEmpty then
          val maxLp = collectedLogprobs.map(_._2).max
          val mass = scala.collection.mutable.Map.empty[String, Double].withDefaultValue(0.0)
          collectedLogprobs.foreach { (k, lp) =>
            mass(k) = mass(k) + math.exp(lp - maxLp)
          }
          val sum = mass.values.sum
          if sum > 0.0 && sum.isFinite then
            val normalized = validKeys.map(k => k -> (mass(k) / sum)).toMap
            Right((normalized, actualModel))
          else fallbackFromContent(strippedContent, validKeys, actualModel)
        else
          fallbackFromContent(strippedContent, validKeys, actualModel)

  private def collectTopLogprobs(choiceCursor: ACursor, validSet: Set[String]): Vector[(String, Double)] =
    val contentEntries = choiceCursor.downField("logprobs").downField("content").focus.flatMap(_.asArray).getOrElse(Vector.empty)
    // Pick the first token position whose top_logprobs or token intersects validSet (skips any empty/<think> prefix tokens)
    val fromOpenAi = contentEntries.view.map { entry =>
      val ec = entry.hcursor
      val topArr = ec.downField("top_logprobs").focus.flatMap(_.asArray).getOrElse(Vector.empty)
      val pairs = topArr.flatMap { item =>
        val ic = item.hcursor
        for
          tok <- ic.get[String]("token").toOption.map(_.trim.toUpperCase(Locale.ROOT))
          if validSet.contains(tok)
          lp <- ic.get[Double]("logprob").toOption
          if lp.isFinite
        yield tok -> lp
      }
      if pairs.nonEmpty then pairs
      else
        (for
          tok <- ec.get[String]("token").toOption.map(_.trim.toUpperCase(Locale.ROOT))
          if validSet.contains(tok)
          lp <- ec.get[Double]("logprob").toOption
          if lp.isFinite
        yield Vector(tok -> lp)).getOrElse(Vector.empty)
    }.find(_.nonEmpty).getOrElse(Vector.empty)

    if fromOpenAi.nonEmpty then fromOpenAi
    else
      val llamaProbs = choiceCursor.downField("completion_probabilities").focus.flatMap(_.asArray).getOrElse(Vector.empty)
      llamaProbs.view.map { entry =>
        val ec = entry.hcursor
        val probsArr = ec.downField("top_logprobs").focus.flatMap(_.asArray)
          .orElse(ec.downField("probs").focus.flatMap(_.asArray))
          .getOrElse(Vector.empty)
        probsArr.flatMap { item =>
          val ic = item.hcursor
          val tokOpt = ic.get[String]("token").toOption.orElse(ic.get[String]("tok_str").toOption).map(_.trim.toUpperCase(Locale.ROOT))
          val lpOpt = ic.get[Double]("logprob").toOption.orElse(
            ic.get[Double]("prob").toOption.filter(_ > 0.0).map(math.log)
          )
          for
            tok <- tokOpt if validSet.contains(tok)
            lp <- lpOpt if lp.isFinite
          yield tok -> lp
        }
      }.find(_.nonEmpty).getOrElse(Vector.empty)

  private def fallbackFromContent(
      strippedContent: String,
      validKeys: Vector[String],
      actualModel: String
  ): Either[DecideFailure, (Map[String, Double], String)] =
    val firstCharOpt = strippedContent.headOption.map(_.toString).filter(validKeys.contains)
    firstCharOpt match
      case Some(winner) =>
        val map = validKeys.map(k => k -> (if k == winner then 1.0 else 0.0)).toMap
        Right((map, actualModel))
      case None =>
        Left(
          DecideFailure(
            "decide_upstream",
            s"Model returned unexpected token '${strippedContent.take(32)}' outside valid set [${validKeys.mkString(", ")}]"
          )
        )

  private def sendGetFollowingRedirects[T](
      client: HttpClient,
      uri: URI,
      timeout: java.time.Duration,
      handler: HttpResponse.BodyHandler[T],
      remaining: Int = 6
  ): HttpResponse[T] =
    val req = HttpRequest
      .newBuilder(uri)
      .timeout(timeout)
      .header("User-Agent", "groot-http/1.0")
      .GET()
      .build()
    val res = client.send(req, handler)
    val loc = res.headers().firstValue("Location").orElse("")
    if remaining > 0 && Set(301, 302, 303, 307, 308).contains(res.statusCode()) && loc.nonEmpty then
      sendGetFollowingRedirects(client, uri.resolve(loc), timeout, handler, remaining - 1)
    else res

  private def readDecoded(resp: Response[IO], cap: Int): IO[Array[Byte]] =
    if Set(204, 205, 304)(resp.status.code) then IO.pure(Array.emptyByteArray)
    else
      val encs = resp.headers.headers
        .filter(_.name == CIString("Content-Encoding"))
        .flatMap(_.value.split(",").toList.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty))
      val stream =
        if encs.forall(Set("gzip", "x-gzip", "deflate", "identity")) then
          encs.reverse.foldLeft(resp.body) {
            case (s, "gzip" | "x-gzip") => s.through(Compression[IO].gunzip()).flatMap(_.content)
            case (s, "deflate")         => s.through(Compression[IO].inflate(InflateParams()))
            case (s, _)                 => s
          }
        else resp.body
      stream.take(cap.toLong + 1L).compile.to(Array).flatMap { raw =>
        if raw.length > cap then
          IO.raiseError(DecideFailure("decide_limit", s"Decision response exceeds ${cap / 1024} KiB limit"))
        else IO.pure(raw)
      }

  private def round6(v: Double): Double =
    if !v.isFinite || v <= 0.0 then 0.0
    else if v >= 1.0 then 1.0
    else math.rint(v * 1000000.0) / 1000000.0
