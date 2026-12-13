package groot.autobot

import cats.effect.{IO, Resource}
import io.circe.{HCursor, Json}
import io.circe.parser.parse
import java.io.IOException
import java.net.http.HttpClient
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.Duration as JDuration
import scala.jdk.CollectionConverters.*
import scala.util.Using

final class AutobotService private[autobot] (
    client: AutobotClient,
    config: IO[AutobotConfig]
):
  def status: IO[AutobotStatusResult] =
    config.flatMap { cfg =>
      IO.blocking {
        val dDir = AutobotService.resolveDaemonDir(cfg.daemonDir)
        val bDir = AutobotService.resolveBrainDir(cfg.brainDir)
        val daemons = client.discoverDaemons(dDir)
        val active = daemons.headOption
        AutobotStatusResult(
          online = active.isDefined,
          daemonCount = daemons.size,
          activePid = active.map(_.pid).filter(_ > 0L),
          activePort = active.map(_.httpPort),
          daemonDir = dDir.toString,
          brainDir = bDir.toString,
          defaultProjectId = Option.when(cfg.defaultProjectId.trim.nonEmpty)(cfg.defaultProjectId.trim),
          defaultModel = Option.when(cfg.defaultModel.trim.nonEmpty)(cfg.defaultModel.trim),
          daemons = daemons.map(_.toPublic)
        )
      }
    }

  def create(req: CreateAutobotRequest): IO[AutobotConversation] =
    config.flatMap { cfg =>
      IO.blocking {
        val dDir = AutobotService.resolveDaemonDir(cfg.daemonDir)
        val bDir = AutobotService.resolveBrainDir(cfg.brainDir)

        val resolvedProject = req.projectId match
          case Some(explicit) => Option.when(explicit.trim.nonEmpty)(explicit.trim)
          case None           => Option.when(cfg.defaultProjectId.trim.nonEmpty)(cfg.defaultProjectId.trim)

        val envOpt = req.environmentId.map(_.trim).filter(_.nonEmpty)
        if envOpt.isDefined && resolvedProject.isEmpty then
          throw AutobotFailure("invalid_autobot", "projectId is required when environmentId is set")

        val resolvedModel = req.model.map(_.trim).filter(_.nonEmpty)
          .orElse(Option.when(cfg.defaultModel.trim.nonEmpty)(cfg.defaultModel.trim))

        val promptTexts: Vector[String] =
          val single = req.prompt.map(_.trim).filter(_.nonEmpty).toVector
          val multi = req.prompts.getOrElse(Vector.empty).map(_.trim).filter(_.nonEmpty)
          single ++ multi

        promptTexts.foreach { p =>
          if p.getBytes(UTF_8).length > AutobotService.maxMessageBytes then
            throw AutobotFailure("autobot_limit", s"Prompt exceeds ${AutobotService.maxMessageBytes} UTF-8 bytes")
        }

        val fields = Vector.newBuilder[(String, Json)]
        resolvedProject.foreach(p => fields += ("projectId" -> Json.fromString(p)))
        envOpt.foreach(e => fields += ("environmentId" -> Json.fromString(e)))
        req.title.map(_.trim).filter(_.nonEmpty).foreach(t => fields += ("title" -> Json.fromString(t)))
        resolvedModel.foreach(m => fields += ("model" -> Json.fromString(m)))
        req.tags.map(_.map(_.trim).filter(_.nonEmpty)).filter(_.nonEmpty).foreach { ts =>
          fields += ("tags" -> Json.fromValues(ts.map(Json.fromString)))
        }
        if promptTexts.nonEmpty then
          fields += ("prompt" -> Json.fromValues(promptTexts.map(txt => Json.obj("text" -> Json.fromString(txt)))))

        val createdJson = client.callConversationRpc(cfg, dDir, "CreateConversation", Json.obj(fields.result()*))
        val created = AutobotService.decodeConversation(createdJson, bDir)

        val needsPostAnnotations =
          req.pinned.isDefined || req.starred.isDefined || req.conversationGroupId.isDefined
        if !needsPostAnnotations then created
        else
          updateSync(
            cfg,
            dDir,
            bDir,
            UpdateAutobotRequest(
              id = created.id,
              pinned = req.pinned,
              starred = req.starred,
              conversationGroupId = req.conversationGroupId
            )
          )
      }
    }

  def list(
      pageSize: Int = 20,
      pageToken: Option[String] = None,
      projectId: Option[String] = None,
      parentConversationId: Option[String] = None,
      tag: Option[String] = None,
      includeArchived: Boolean = false,
      runState: Option[String] = None
  ): IO[AutobotListResult] =
    config.flatMap { cfg =>
      IO.blocking {
        if pageSize < 1 || pageSize > 100 then
          throw AutobotFailure("invalid_autobot", s"pageSize must be between 1 and 100 (got $pageSize)")
        val dDir = AutobotService.resolveDaemonDir(cfg.daemonDir)
        val bDir = AutobotService.resolveBrainDir(cfg.brainDir)

        val fields = Vector.newBuilder[(String, Json)]
        fields += ("pageSize" -> Json.fromInt(pageSize))
        fields += ("includeArchived" -> Json.fromBoolean(includeArchived))
        pageToken.map(_.trim).filter(_.nonEmpty).foreach(t => fields += ("pageToken" -> Json.fromString(t)))
        projectId.map(_.trim).filter(_.nonEmpty).foreach(p => fields += ("projectId" -> Json.fromString(p)))
        parentConversationId.foreach(parent => fields += ("parentConversationId" -> Json.fromString(parent.trim)))

        val parsedTags = tag
          .map(_.split(",").iterator.map(_.trim).filter(_.nonEmpty).toVector)
          .getOrElse(Vector.empty)
        if parsedTags.nonEmpty then
          fields += ("tags" -> Json.fromValues(parsedTags.map(Json.fromString)))

        val resp = client.callConversationRpc(cfg, dDir, "ListConversations", Json.obj(fields.result()*))
        val c = resp.hcursor
        val rawItems = c.downField("conversations").as[Vector[Json]].getOrElse(Vector.empty)
        val nextTok = c.get[String]("nextPageToken").toOption.map(_.trim).filter(_.nonEmpty)

        val mapped = rawItems.map(j => AutobotService.decodeConversation(j, bDir))
        val filtered = runState.map(_.trim).filter(_.nonEmpty) match
          case None => mapped
          case Some(wantedRaw) =>
            val normalized = AutobotService.normalizeRunStateFilter(wantedRaw)
            mapped.filter(_.runState.equalsIgnoreCase(normalized))

        AutobotListResult(conversations = filtered, nextPageToken = nextTok)
      }
    }

  def get(id: String): IO[AutobotConversation] =
    config.flatMap { cfg =>
      IO.blocking {
        val cleanId = AutobotService.validateConversationId(id)
        val dDir = AutobotService.resolveDaemonDir(cfg.daemonDir)
        val bDir = AutobotService.resolveBrainDir(cfg.brainDir)
        val resp = client.callConversationRpc(
          cfg,
          dDir,
          "GetConversation",
          Json.obj("conversationId" -> Json.fromString(cleanId))
        )
        AutobotService.decodeConversation(resp, bDir)
      }
    }

  def update(req: UpdateAutobotRequest): IO[AutobotConversation] =
    config.flatMap { cfg =>
      IO.blocking {
        val dDir = AutobotService.resolveDaemonDir(cfg.daemonDir)
        val bDir = AutobotService.resolveBrainDir(cfg.brainDir)
        updateSync(cfg, dDir, bDir, req)
      }
    }

  def archive(id: String, archived: Boolean = true): IO[AutobotConversation] =
    update(UpdateAutobotRequest(id = id, archived = Some(archived)))

  def send(req: SendAutobotRequest): IO[SendAutobotResult] =
    config.flatMap { cfg =>
      IO.blocking {
        val cleanId = AutobotService.validateConversationId(req.id)
        val msg = Option(req.message).getOrElse("")
        if msg.trim.isEmpty then
          throw AutobotFailure("invalid_autobot", "message must not be empty")
        if msg.getBytes(UTF_8).length > AutobotService.maxMessageBytes then
          throw AutobotFailure("autobot_limit", s"message exceeds ${AutobotService.maxMessageBytes} UTF-8 bytes")

        val dDir = AutobotService.resolveDaemonDir(cfg.daemonDir)
        val bDir = AutobotService.resolveBrainDir(cfg.brainDir)
        val port = client.sendAgentMessage(cfg, dDir, cleanId, msg, req.title)
        val latestOpt = scala.util.Try {
          val j = client.callConversationRpc(
            cfg,
            dDir,
            "GetConversation",
            Json.obj("conversationId" -> Json.fromString(cleanId))
          )
          AutobotService.decodeConversation(j, bDir)
        }.toOption

        SendAutobotResult(
          id = cleanId,
          ok = true,
          daemonPort = port,
          conversation = latestOpt
        )
      }
    }

  def messages(
      id: String,
      limit: Int = 20,
      includeThinking: Boolean = false,
      maxContentChars: Int = 4000
  ): IO[AutobotMessagesResult] =
    config.flatMap { cfg =>
      IO.blocking {
        val cleanId = AutobotService.validateConversationId(id)
        if limit < 1 || limit > 200 then
          throw AutobotFailure("invalid_autobot", s"limit must be between 1 and 200 (got $limit)")
        if maxContentChars < 64 || maxContentChars > 65536 then
          throw AutobotFailure("invalid_autobot", s"maxContentChars must be between 64 and 65536 (got $maxContentChars)")

        val bDir = AutobotService.resolveBrainDir(cfg.brainDir)
        val logFile = bDir.resolve(cleanId).resolve(".system_generated/logs/transcript.jsonl").normalize()
        if !logFile.startsWith(bDir) || !Files.isRegularFile(logFile) then
          throw AutobotFailure("autobot_not_found", s"Transcript log not found for conversation '$cleanId'")

        val turns = Vector.newBuilder[AutobotTurnMessage]
        try
          Using.resource(Files.lines(logFile, UTF_8)) { stream =>
            stream.iterator().asScala.foreach { line =>
              val trimmed = line.trim
              if trimmed.nonEmpty then
                parse(trimmed).toOption.foreach { json =>
                  AutobotService.extractTurnMessage(json.hcursor, includeThinking, maxContentChars).foreach(turns += _)
                }
            }
          }
        catch
          case err: IOException =>
            throw AutobotFailure("autobot_upstream", s"Failed to read transcript for '$cleanId': ${err.getMessage}")

        val all = turns.result()
        AutobotMessagesResult(
          id = cleanId,
          totalMatchedTurns = all.size,
          messages = all.takeRight(limit)
        )
      }
    }

  def delete(id: String): IO[AutobotActionResult] =
    config.flatMap { cfg =>
      IO.blocking {
        val cleanId = AutobotService.validateConversationId(id)
        val dDir = AutobotService.resolveDaemonDir(cfg.daemonDir)
        client.callConversationRpc(
          cfg,
          dDir,
          "DeleteConversation",
          Json.obj("conversationId" -> Json.fromString(cleanId))
        )
        AutobotActionResult(id = cleanId, ok = true, message = s"Deleted autobot conversation $cleanId")
      }
    }

  private def updateSync(
      cfg: AutobotConfig,
      dDir: Path,
      bDir: Path,
      req: UpdateAutobotRequest
  ): AutobotConversation =
    val cleanId = AutobotService.validateConversationId(req.id)
    val ann = Vector.newBuilder[(String, Json)]
    req.title.foreach(t => ann += ("title" -> Json.fromString(t.trim)))
    req.archived.foreach(a => ann += ("archived" -> Json.fromBoolean(a)))
    req.pinned.foreach(p => ann += ("pinned" -> Json.fromBoolean(p)))
    req.starred.foreach(s => ann += ("starred" -> Json.fromBoolean(s)))
    req.tags.foreach(ts => ann += ("tags" -> Json.fromValues(ts.map(_.trim).filter(_.nonEmpty).map(Json.fromString))))
    req.conversationGroupId.foreach(g => ann += ("conversationGroupId" -> Json.fromString(g.trim)))

    val annFields = ann.result()
    if annFields.isEmpty then
      throw AutobotFailure("invalid_autobot", "At least one annotation field (title, archived, pinned, starred, tags, conversationGroupId) must be provided")

    val payload = Json.obj(
      "conversationId" -> Json.fromString(cleanId),
      "annotations" -> Json.obj(annFields*)
    )
    val resp = client.callConversationRpc(cfg, dDir, "UpdateConversation", payload)
    AutobotService.decodeConversation(resp, bDir)

object AutobotService:
  val maxMessageBytes: Int = 64 * 1024
  private val safeIdPattern = "^[A-Za-z0-9_-]{1,128}$".r
  private val userRequestBlockPattern = "(?s).*?<USER_REQUEST>\\s*(.*?)\\s*</USER_REQUEST>.*".r

  def resource(
      config: IO[AutobotConfig] = IO.pure(AutobotConfig()),
      isProcessAlive: Long => Boolean = AutobotClient.defaultIsProcessAlive
  ): Resource[IO, AutobotService] =
    Resource.eval(
      IO {
        val httpClient = HttpClient
          .newBuilder()
          .connectTimeout(JDuration.ofSeconds(5))
          .followRedirects(HttpClient.Redirect.NEVER)
          .build()
        new AutobotService(new AutobotClient(httpClient, isProcessAlive), config)
      }
    )

  def validateConversationId(raw: String): String =
    val trimmed = Option(raw).map(_.trim).getOrElse("")
    if !safeIdPattern.matches(trimmed) then
      throw AutobotFailure("invalid_autobot", s"Invalid conversation ID: '$trimmed'")
    trimmed

  def resolveDaemonDir(configured: String): Path =
    val trimmed = Option(configured).map(_.trim).getOrElse("")
    if trimmed.nonEmpty then Path.of(trimmed).toAbsolutePath.normalize()
    else Path.of(sys.props.getOrElse("user.home", "")).resolve(".gemini/antigravity/daemon").toAbsolutePath.normalize()

  def resolveBrainDir(configured: String): Path =
    val trimmed = Option(configured).map(_.trim).getOrElse("")
    if trimmed.nonEmpty then Path.of(trimmed).toAbsolutePath.normalize()
    else Path.of(sys.props.getOrElse("user.home", "")).resolve(".gemini/antigravity/brain").toAbsolutePath.normalize()

  def normalizeRunStateFilter(raw: String): String =
    raw.trim.toUpperCase match
      case "IDLE"       => "RUN_STATE_IDLE"
      case "RUNNING"    => "RUN_STATE_RUNNING"
      case "CANCELLING" => "RUN_STATE_CANCELLING"
      case other        => other

  def decodeConversation(raw: Json, brainDir: Path): AutobotConversation =
    val unwrapped = raw.hcursor.downField("conversation").focus.getOrElse(raw)
    val c = unwrapped.hcursor
    val id = c.get[String]("id").toOption.map(_.trim).filter(_.nonEmpty).getOrElse(
      throw AutobotFailure("autobot_upstream", s"Antigravity Conversation response missing 'id': ${raw.noSpaces.take(200)}")
    )
    val meta = c.downField("metadata")
    val ann = c.downField("annotations")
    val st = c.downField("state")

    val metaTags = meta.get[Vector[String]]("tags").toOption.getOrElse(Vector.empty).map(_.trim).filter(_.nonEmpty)
    val annTags = ann.get[Vector[String]]("tags").toOption.getOrElse(Vector.empty).map(_.trim).filter(_.nonEmpty)
    val effectiveTags = if annTags.nonEmpty then annTags else metaTags

    val runState = st.get[String]("runState").toOption.map(_.trim).filter(_.nonEmpty).getOrElse("RUN_STATE_UNKNOWN")
    val transcriptCandidate = brainDir.resolve(id).resolve(".system_generated/logs/transcript.jsonl").normalize()
    val transcriptOpt =
      if transcriptCandidate.startsWith(brainDir) && Files.isRegularFile(transcriptCandidate) then
        Some(transcriptCandidate.toString)
      else None

    AutobotConversation(
      id = id,
      title = ann.get[String]("title").toOption.map(_.trim).filter(_.nonEmpty),
      summary = st.get[String]("summary").toOption.map(_.trim).filter(_.nonEmpty),
      runState = runState,
      running = runState == "RUN_STATE_RUNNING",
      projectId = meta.get[String]("projectId").toOption.map(_.trim).filter(_.nonEmpty),
      environmentId = meta.get[String]("environmentId").toOption.map(_.trim).filter(_.nonEmpty),
      parentConversationId = meta.get[String]("parentConversationId").toOption.map(_.trim).filter(_.nonEmpty),
      rootConversationId = meta.get[String]("rootConversationId").toOption.map(_.trim).filter(_.nonEmpty),
      createTime = meta.get[String]("createTime").toOption.map(_.trim).filter(_.nonEmpty),
      updateTime = st.get[String]("updateTime").toOption.map(_.trim).filter(_.nonEmpty),
      tags = effectiveTags,
      metadataTags = metaTags,
      archived = ann.get[Boolean]("archived").toOption.getOrElse(false),
      pinned = ann.get[Boolean]("pinned").toOption.getOrElse(false),
      starred = ann.get[Boolean]("starred").toOption.getOrElse(false),
      conversationGroupId = ann.get[String]("conversationGroupId").toOption.map(_.trim).filter(_.nonEmpty),
      transcriptPath = transcriptOpt
    )

  private[autobot] def extractTurnMessage(
      c: HCursor,
      includeThinking: Boolean,
      maxChars: Int
  ): Option[AutobotTurnMessage] =
    val stepIdx = c.get[Int]("step_index").toOption.getOrElse(0)
    val kind = c.get[String]("type").toOption.getOrElse("")
    val createdAt = c.get[String]("created_at").toOption.filter(_.nonEmpty)
    val model = c.get[String]("model").toOption.filter(_.nonEmpty)

    def clip(text: String): (String, Boolean) =
      if text.length <= maxChars then (text, false)
      else (text.take(maxChars) + "…", true)

    kind match
      case "USER_INPUT" =>
        val rawContent = c.get[String]("content").toOption.getOrElse("").trim
        if rawContent.isEmpty then None
        else
          val unwrapped = rawContent match
            case userRequestBlockPattern(inner) => inner.trim
            case other                          => other
          val (text, trunc) = clip(unwrapped)
          Some(
            AutobotTurnMessage(
              stepIndex = stepIdx,
              role = "user",
              kind = kind,
              createdAt = createdAt,
              content = text,
              truncated = trunc
            )
          )
      case "PLANNER_RESPONSE" =>
        val rawContent = c.get[String]("content").toOption.getOrElse("").trim
        val rawThinking = if includeThinking then c.get[String]("thinking").toOption.map(_.trim).filter(_.nonEmpty) else None
        if rawContent.isEmpty && rawThinking.isEmpty then None
        else
          val (text, trunc1) = clip(rawContent)
          val thinkClipped = rawThinking.map(clip)
          Some(
            AutobotTurnMessage(
              stepIndex = stepIdx,
              role = "assistant",
              kind = kind,
              createdAt = createdAt,
              model = model,
              content = text,
              thinking = thinkClipped.map(_._1),
              truncated = trunc1 || thinkClipped.exists(_._2)
            )
          )
      case _ => None
