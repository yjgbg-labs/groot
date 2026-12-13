package groot.graaljs

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.core.graaljs.*
import groot.{GrootModule, ServerContext}

object GraalJsModule extends GrootModule[GraalManager, GraalJsConfig](GraalJsConfig.Section):
  override def service(ctx: ServerContext, cfg: Signal[IO, GraalJsConfig]): Resource[IO, GraalManager] =
    Resource.pure(ctx.graaljs)

  override def routes(manager: GraalManager): CommandsScope ?=> Unit = commands("graaljs") {
    description("Run isolated JavaScript tasks with CPU, timeout and memory limits")
    errorResponses(
      400 -> "Invalid task, limits or JavaScript source",
      404 -> "Task not found",
      413 -> "JavaScript source exceeds 1 MiB",
      429 -> "Task queue is full",
      503 -> "Runner is stopping"
    ) {
      case e: InvalidGraalTask if e.getMessage == "JavaScript source exceeds 1 MiB" => (413, "graaljs_limit", e.getMessage)
      case e: InvalidGraalTask => (400, "invalid_graaljs_task", e.getMessage)
      case e: MissingGraalTask => (404, "not_found", e.getMessage)
      case e: GraalQueueFull   => (429, "queue_full", e.getMessage)
      case e: GraalStopping    => (503, "stopping", e.getMessage)
    }

    command[GraalTask]("submit") {
      description("Submit JavaScript source from the UTF-8 text body; queued when concurrency or declared resources are saturated")
      val source = body.text("JavaScript source code, sent directly as text/plain") { minLength(1); logSkip() }
      val cpu = param[String]("cpu", "Cumulative guest CPU time limit, e.g. 500ms or 2s") { minLength(1) }
      val timeout = param[String]("timeout", "Wall-clock execution timeout, excluding queue time, e.g. 30s") { minLength(1) }
      val resource = param[List[String]]("resource", "Optional logical resource claims in name=amount form, e.g. adb=1 or cpu=10")
      val sessionId = param[Option[String]]("sessionId", "Optional caller session ID; implicitly supplied to SDK commands declaring sessionId")
      val cwd = param[Option[String]]("cwd", "Optional caller working directory; implicitly supplied to SDK commands declaring cwd")
      handle {
        val ctx = List("sessionId" -> sessionId.value, "cwd" -> cwd.value).collect {
          case (k, Some(v)) if v.trim.nonEmpty => k -> v.trim
        }.toMap
        for
          resMap <- IO(Validation.parseResourcePairs(resource.value))
          src <- IO(JavaScript.source(source.value))
          task <- manager.submit(src, cpu.value, timeout.value, ctx, resMap)
        yield task
      }
    }

    command[List[GraalTask]]("list") {
      description("List queued, running and cancelling JavaScript tasks in submission order")
      handle { manager.list }
    }

    command[GraalTask]("status") {
      description("Read task state, limits, timestamps, CPU time, total elapsed time and failure details")
      val id = param[String]("id", "Task ID") { minLength(1) }
      handle { manager.status(id.value) }
    }

    command[GraalTaskResult]("result") {
      description("Read a task's JSON return value and terminal status; waits for completion when wait=true (default)")
      val id = param[String]("id", "Task ID") { minLength(1) }
      val waitForCompletion = param[Boolean]("wait", "Wait until the task reaches a terminal state before returning") { default(true) }
      handle { manager.result(id.value, waitForCompletion.value) }
    }

    command[GraalTask]("cancel") {
      description("Cancel a queued or running task; release its reservation only after Context cleanup")
      val id = param[String]("id", "Task ID") { minLength(1) }
      handle { manager.cancel(id.value) }
    }
  }
