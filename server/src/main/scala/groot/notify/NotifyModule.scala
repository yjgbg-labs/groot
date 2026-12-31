package groot.notify

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import groot.{Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.graaljs.GraalManager
import groot.core.kv.KvService
import java.net.http.HttpClient

object NotifyModule
    extends GrootModule[(GrootHome, KvService, GraalManager, HttpClient), (NotifyService, NotifyTriggerManager)],
      Configured["notifications", NotifyConfig]:
  override def service(
      in: (GrootHome, KvService, GraalManager, HttpClient)
  ): ConfigRegistry ?=> Resource[IO, (NotifyService, NotifyTriggerManager)] =
    val (home, kv, graaljs, http) = in
    val cfg = currentConfig
    for
      notify <- NotifyService.resource(config = cfg, httpClient = Some(http))
      triggers <- NotifyTriggerManager.resource(notify, graaljs, home = home.path, config = cfg, kv = Some(kv))
    yield (notify, triggers)

  override def routes(svc: (NotifyService, NotifyTriggerManager)): CommandsScope ?=> Unit =
    val (service, manager) = svc
    commands("notify") {
      description("Session notification triggers (notify.when / notify.at) and direct server-side delivery to OpenCode and Antigravity sessions")
      val invalid = response.json[ErrorBody](400) { description("Invalid or unsupported session ID, trigger definition, or notification") }
      val notFound = response.json[ErrorBody](404) { description("Notify trigger or target session not found") }
      val offline = response.json[ErrorBody](409) { description("Target session runtime (OpenCode or Antigravity) is offline") }
      val large = response.json[ErrorBody](413) { description("Notification or script exceeds its UTF-8 size limit") }
      val busy = response.json[ErrorBody](429) { description("Active trigger capacity is full") }
      val badGateway = response.json[ErrorBody](502) { description("Upstream client runtime failed to accept notification") }
      val closed = response.json[ErrorBody](503) { description("Notification service is shutting down") }
      recover {
        case error: NotifyFailure =>
          val output = error.code match
            case "notify_not_found" => notFound
            case "notify_offline"   => offline
            case "notify_limit"     => large
            case "notify_busy"      => busy
            case "delivery_error"   => badGateway
            case "notify_closed"    => closed
            case _                  => invalid
          output(ErrorBody(error.code, error.getMessage))
      }
      command[NotifyReceipt]("send") {
        exposeOn(cli)
        description("Deliver a message directly to an OpenCode session (ses...) or Antigravity conversation (UUID) via PartialFunction routing")
        val input = body[NotifyRequest]("Target session ID and full message")
        handle { service.send(input.value) }
      }
      command[NotifyTrigger]("when") {
        description("Evaluate a GraalJS predicate periodically (after optional initial delay, default 0ms); when code returns a non-empty string, send that string to the caller session. Set once=true (default) for one-shot or once=false for repeated notifications.")
        val sessionId = param[String]("sessionId", "Target session ID (implicitly supplied by session-bound clients)") { minLength(1) }
        val cwd = param[Option[String]]("cwd", "Optional working directory inherited by predicate executions")
        val input = body[NotifyWhenRequest]("Predicate code returning a non-empty string when triggered, every interval (default 15s), initial delay (default 0ms), once flag (default true), and optional timeout") { logSkip() }
        handle { manager.when(sessionId.value, cwd.value, input.value) }
      }
      command[NotifyTrigger]("at") {
        description("Schedule a one-shot reminder at an ISO-8601 timestamp or relative duration (e.g. +10m), implemented as a delayed notify.when")
        val sessionId = param[String]("sessionId", "Target session ID (implicitly supplied by session-bound clients)") { minLength(1) }
        val at = param[String]("at", "Target ISO-8601 timestamp or relative duration (e.g. +10m)") {
          minLength(1)
          constraint("Must not be blank")(Contracts.nonBlank)
        }
        val message = param[String]("message", "Reminder message text") {
          minLength(1)
          constraint("Must not be blank")(Contracts.nonBlank)
        }
        handle { manager.at(sessionId.value, NotifyAtRequest(at.value, message.value)) }
      }
      command[List[NotifyTrigger]]("list") {
        description("List notify.when / notify.at triggers")
        val activeOnly = param[Option[Boolean]]("activeOnly", "Only return currently active triggers")
        handle { manager.list(activeOnly.value.getOrElse(false)) }
      }
      command[NotifyTrigger]("cancel") {
        description("Cancel an active notify.when / notify.at trigger by ID")
        val id = param[String]("id", "Trigger ID (ntf_...)") { minLength(1) }
        handle { manager.cancel(id.value) }
      }
    }
