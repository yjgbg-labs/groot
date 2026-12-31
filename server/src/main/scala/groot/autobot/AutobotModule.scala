package groot.autobot

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import java.net.http.HttpClient

object AutobotModule extends GrootModule[HttpClient, AutobotService], Configured["autobot", AutobotConfig]:
  override def service(http: HttpClient): ConfigRegistry ?=> Resource[IO, AutobotService] =
    AutobotService.resource(config = currentConfig, httpClient = Some(http))

  override def routes(service: AutobotService): CommandsScope ?=> Unit = commands("autobot") {
    description("Create, inspect, message, read transcripts of, archive and delete local Antigravity conversations (autobots) via Connect-RPC")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid autobot conversation ID, filter or request parameter") }
    val missing = response.json[ErrorBody](404) { description("Target autobot conversation or transcript not found") }
    val offline = response.json[ErrorBody](409) { description("Antigravity language_server daemon is offline or unreachable") }
    val large = response.json[ErrorBody](413) { description("Prompt, message or upstream response exceeds byte limit") }
    val upstream = response.json[ErrorBody](502) { description("Antigravity Language Server Connect-RPC error") }
    val timedOut = response.json[ErrorBody](504) { description("Antigravity Language Server RPC timed out") }

    recover { case e: AutobotFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_autobot"   => invalid(b)
        case "autobot_not_found" => missing(b)
        case "autobot_offline"   => offline(b)
        case "autobot_limit"     => large(b)
        case "autobot_timeout"   => timedOut(b)
        case _                   => upstream(b)
    }

    command[AutobotStatusResult]("status") {
      description("Inspect live Antigravity language_server daemon discovery status, active PID/port and default project/model settings")
      handle { service.status }
    }

    command[AutobotConversation]("create") {
      description("Create a new Antigravity autobot conversation with optional title, model (pro/flash/flash_lite), projectId, tags and initial prompt")
      val input = body[CreateAutobotRequest]("Optional title, initial prompt (or prompts list), model, projectId, environmentId, tags and pinned/starred flags")
      handle { service.create(input.value) }
    }

    command[AutobotListResult]("list") {
      description("List Antigravity conversations ordered by most recently modified, with optional tag, projectId, archived and runState filters")
      val pageSize = param[Int]("pageSize", "Maximum conversations to return (1..100)") {
        default(20)
        minimum(1)
        maximum(100)
      }
      val pageToken = param[Option[String]]("pageToken", "Pagination token from a previous list call")
      val projectId = param[Option[String]]("projectId", "Optional filter by projectId (e.g. default-cli-project)")
      val parentConversationId = param[Option[String]]("parentConversationId", "Optional filter by parent conversation ID (or empty string for top-level only)")
      val tag = param[Option[String]]("tag", "Optional tag filter (single tag or comma-separated tags)")
      val includeArchived = param[Boolean]("includeArchived", "Include archived conversations") { default(false) }
      val runState = param[Option[String]]("runState", "Optional runState filter: running, idle, cancelling, or full RUN_STATE_*")
      handle {
        service.list(
          pageSize = pageSize.value,
          pageToken = pageToken.value,
          projectId = projectId.value,
          parentConversationId = parentConversationId.value,
          tag = tag.value,
          includeArchived = includeArchived.value,
          runState = runState.value
        )
      }
    }

    command[AutobotConversation]("get") {
      description("Read an autobot conversation's metadata, annotations, live runState (running/idle) and transcript path")
      val id = param[String]("id", "Target conversation UUID") { minLength(1) }
      handle { service.get(id.value) }
    }

    command[AutobotMessagesResult]("messages") {
      description("Read recent user inputs and assistant replies from an autobot conversation's local transcript.jsonl")
      val id = param[String]("id", "Target conversation UUID") { minLength(1) }
      val limit = param[Int]("limit", "Maximum dialogue turns to return from the end (1..200)") {
        default(20)
        minimum(1)
        maximum(200)
      }
      val includeThinking = param[Boolean]("includeThinking", "Include assistant thinking summaries when present") { default(false) }
      val maxContentChars = param[Int]("maxContentChars", "Truncate individual turn text beyond this character count (64..65536)") {
        default(4000)
        minimum(64)
        maximum(65536)
      }
      handle { service.messages(id.value, limit.value, includeThinking.value, maxContentChars.value) }
    }

    command[SendAutobotResult]("send") {
      description("Send a message/prompt into an existing autobot conversation via Connect-RPC SendAgentMessage (waking idle sessions or steering active ones)")
      val input = body[SendAutobotRequest]("Target conversation UUID, message text (<= 64 KiB) and optional notification title")
      handle { service.send(input.value) }
    }

    command[AutobotConversation]("update") {
      description("Update user-editable annotations on an autobot conversation (title, archived, pinned, starred, tags, conversationGroupId)")
      val input = body[UpdateAutobotRequest]("Target conversation UUID and partial annotations to update")
      handle { service.update(input.value) }
    }

    command[AutobotConversation]("archive") {
      description("Archive (or unarchive when archived=false) an autobot conversation while preserving its transcript")
      val id = param[String]("id", "Target conversation UUID") { minLength(1) }
      val archived = param[Boolean]("archived", "Set true to archive or false to unarchive") { default(true) }
      handle { service.archive(id.value, archived.value) }
    }

    command[AutobotActionResult]("delete") {
      description("Permanently delete an autobot conversation and all of its contents")
      val id = param[String]("id", "Target conversation UUID") { minLength(1) }
      handle { service.delete(id.value) }
    }
  }
