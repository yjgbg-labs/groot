package groot.graaljs

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import groot.{Configured, DynamicOverlayRegistry, GrootHome, GrootModule}
import groot.core.config.{ApplicationConfig, ConfigRegistry}
import groot.core.graaljs.*

object GraalJsModule
    extends GrootModule[(GrootHome, DynamicOverlayRegistry), GraalManager],
      Configured["graaljs", GraalJsConfig]:
  override def service(in: (GrootHome, DynamicOverlayRegistry)): ConfigRegistry ?=> Resource[IO, GraalManager] =
    val (home, overlay) = in
    val serverSettings = summon[ConfigRegistry].get(ApplicationConfig.ServerSection).map(_.toSettings)
    GraalManager.resource(
      home.resolve("graaljs"),
      commands = overlay.sdk(serverSettings),
      config = configSignal
    )

  override def routes(manager: GraalManager): CommandsScope ?=> Unit = commands("graaljs") {
    description("Run isolated JavaScript tasks with CPU, timeout and memory limits")
    val invalid = response.json[ErrorBody](400) { description("Invalid task, limits or JavaScript source") }
    val missing = response.json[ErrorBody](404) { description("Task not found") }
    val tooLarge = response.json[ErrorBody](413) { description("JavaScript source exceeds 1 MiB") }
    val full = response.json[ErrorBody](429) { description("Task queue is full") }
    val stopping = response.json[ErrorBody](503) { description("Runner is stopping") }
    recover {
      case error: InvalidGraalTask if error.getMessage == "JavaScript source exceeds 1 MiB" =>
        tooLarge(ErrorBody("graaljs_limit", error.getMessage))
      case error: InvalidGraalTask => invalid(ErrorBody("invalid_graaljs_task", error.getMessage))
      case error: MissingGraalTask => missing(ErrorBody("not_found", error.getMessage))
      case error: GraalQueueFull => full(ErrorBody("queue_full", error.getMessage))
      case error: GraalStopping => stopping(ErrorBody("stopping", error.getMessage))
    }

    command[GraalTask]("submit") {
      description("Submit JavaScript source from the UTF-8 text body; queued when concurrency or declared resources are saturated")
      val source = body.text("JavaScript source code, sent directly as text/plain") { minLength(1); logSkip() }
      val cpu = param[String]("cpu", "Cumulative guest CPU time limit, e.g. 500ms or 2s") {
        constraint("Must be a positive duration (e.g. 500ms, 2s)")(Contracts.isDuration)
      }
      val timeout = param[String]("timeout", "Wall-clock execution timeout, excluding queue time, e.g. 30s") {
        constraint("Must be a positive duration (e.g. 30s, 2m)")(Contracts.isDuration)
      }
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
