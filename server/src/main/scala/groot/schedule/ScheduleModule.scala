package groot.schedule

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object ScheduleModule extends GrootModule[Scheduler, Unit]:
  override def service(ctx: ServerContext, cfg: Signal[IO, Unit]): Resource[IO, Scheduler] =
    Scheduler.resource(ctx.graaljs, home = ctx.home, kv = Some(ctx.kv))

  override def routes(scheduler: Scheduler): CommandsScope ?=> Unit = commands("schedule") {
    description("Event-driven scheduling of isolated GraalJS tasks with persistent retries")

    errorResponses(
      400 -> "Invalid schedule configuration",
      404 -> "Job not found"
    ) {
      case e: InvalidSchedule => (400, "invalid_schedule", e.getMessage)
      case e: MissingJob      => (404, "not_found", e.getMessage)
    }

    command[List[ScheduleEntry]]("list") {
      description("List scheduled jobs, their runtime state and queue status")
      handle { scheduler.list }
    }

    command[ScheduleJob]("new") {
      description("Schedule a JavaScript file; each execution and retry reads and SHA-256 hashes its contents, reusing the Source when unchanged")
      val name = param[String]("name", "Job name") { minLength(1) }
      val input = body[ScheduleJob]("script: absolute server-side JavaScript file path; interval, execution limits and retry policy")
      handle { scheduler.put(name.value, input.value) }
    }

    command[Unit]("delete") {
      description("Delete a job; existing execution may finish and current runtime state is cleared")
      val name = param[String]("name", "Job name") { minLength(1) }
      handle { scheduler.delete(name.value) }
    }

    command[JobState]("reset") {
      description("Clear runtime state so an enabled job becomes due without overlapping an active run")
      val name = param[String]("name", "Job name") { minLength(1) }
      handle { scheduler.reset(name.value) }
    }

    commands("config") {
      description("Manage scheduler configuration")

      command[ScheduleConfig]("read") {
        description("Read the scheduler's static configuration")
        handle { scheduler.config }
      }

      command[ScheduleConfig]("write") {
        description("Validate and atomically replace the full scheduler configuration, immediately waking the scheduler")
        val input = body[ScheduleConfig]("Complete scheduler configuration")
        handle { scheduler.writeConfig(input.value) }
      }
    }
  }
