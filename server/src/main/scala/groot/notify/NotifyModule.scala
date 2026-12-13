package groot.notify

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object NotifyModule extends GrootModule[(NotifyService, NotifyTriggerManager), NotifyConfig]("notifications", NotifyConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, NotifyConfig]): Resource[IO, (NotifyService, NotifyTriggerManager)] =
    for
      notify <- NotifyService.resource(config = cfg.get)
      triggers <- NotifyTriggerManager.resource(notify, ctx.graaljs, home = ctx.home, config = cfg.get, kv = Some(ctx.kv))
    yield (notify, triggers)

  override def routes(svc: (NotifyService, NotifyTriggerManager)): CommandsScope ?=> Unit =
    val (service, manager) = svc
    commands("notify") {
      description("Session notification triggers (notify.when / notify.at) and direct server-side delivery to OpenCode and Antigravity sessions")
      errorResponses(
        400 -> "Invalid or unsupported session ID, trigger definition, or notification",
        404 -> "Notify trigger or target session not found",
        409 -> "Target session runtime (OpenCode or Antigravity) is offline",
        413 -> "Notification or script exceeds its UTF-8 size limit",
        429 -> "Active trigger capacity is full",
        502 -> "Upstream client runtime failed to accept notification",
        503 -> "Notification service is shutting down"
      ) { case e: NotifyFailure => (statusByCode(e.code, 400), e.code, e.getMessage) }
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
        val input = body[NotifyAtRequest]("Target timestamp/relative duration and reminder message")
        handle { manager.at(sessionId.value, input.value) }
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
