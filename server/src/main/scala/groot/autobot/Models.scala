package groot.autobot

import framework.model.JsonModel
import framework.validation.*

final case class AutobotConfig(
    daemonDir: String = "",
    brainDir: String = "",
    defaultProjectId: String = "default-cli-project",
    defaultModel: String = "",
    @duration timeout: String = "30s",
    @range(1024L, 67108864L) maxResponseBytes: Int = 4 * 1024 * 1024
) derives JsonModel, Validator

final case class AutobotFailure(code: String, message: String) extends RuntimeException(message)

final case class AutobotDaemonInfo(
    pid: Long,
    httpPort: Int,
    modifiedAt: String
) derives JsonModel

final case class AutobotStatusResult(
    online: Boolean,
    daemonCount: Int,
    activePid: Option[Long] = None,
    activePort: Option[Int] = None,
    daemonDir: String,
    brainDir: String,
    defaultProjectId: Option[String] = None,
    defaultModel: Option[String] = None,
    daemons: Vector[AutobotDaemonInfo] = Vector.empty
) derives JsonModel

final case class AutobotConversation(
    id: String,
    title: Option[String] = None,
    summary: Option[String] = None,
    runState: String = "RUN_STATE_UNKNOWN",
    running: Boolean = false,
    projectId: Option[String] = None,
    environmentId: Option[String] = None,
    parentConversationId: Option[String] = None,
    rootConversationId: Option[String] = None,
    createTime: Option[String] = None,
    updateTime: Option[String] = None,
    tags: Vector[String] = Vector.empty,
    metadataTags: Vector[String] = Vector.empty,
    archived: Boolean = false,
    pinned: Boolean = false,
    starred: Boolean = false,
    conversationGroupId: Option[String] = None,
    transcriptPath: Option[String] = None
) derives JsonModel

final case class CreateAutobotRequest(
    title: Option[String] = None,
    prompt: Option[String] = None,
    prompts: Option[Vector[String]] = None,
    model: Option[String] = None,
    projectId: Option[String] = None,
    environmentId: Option[String] = None,
    tags: Option[Vector[String]] = None,
    pinned: Option[Boolean] = None,
    starred: Option[Boolean] = None,
    conversationGroupId: Option[String] = None
) derives JsonModel

final case class AutobotListResult(
    conversations: Vector[AutobotConversation],
    nextPageToken: Option[String] = None
) derives JsonModel

final case class UpdateAutobotRequest(
    id: String,
    title: Option[String] = None,
    archived: Option[Boolean] = None,
    pinned: Option[Boolean] = None,
    starred: Option[Boolean] = None,
    tags: Option[Vector[String]] = None,
    conversationGroupId: Option[String] = None
) derives JsonModel

final case class SendAutobotRequest(
    id: String,
    message: String,
    title: Option[String] = None
) derives JsonModel

final case class SendAutobotResult(
    id: String,
    ok: Boolean,
    daemonPort: Int,
    conversation: Option[AutobotConversation] = None
) derives JsonModel

final case class AutobotTurnMessage(
    stepIndex: Int,
    role: String,
    kind: String,
    createdAt: Option[String] = None,
    model: Option[String] = None,
    content: String,
    thinking: Option[String] = None,
    truncated: Boolean = false
) derives JsonModel

final case class AutobotMessagesResult(
    id: String,
    totalMatchedTurns: Int,
    messages: Vector[AutobotTurnMessage]
) derives JsonModel

final case class AutobotActionResult(
    id: String,
    ok: Boolean,
    message: String
) derives JsonModel
