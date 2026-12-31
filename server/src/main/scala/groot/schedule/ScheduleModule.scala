package groot.schedule

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{GrootHome, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.graaljs.GraalManager
import groot.core.kv.KvService

object ScheduleModule extends GrootModule[(GraalManager, GrootHome, KvService), Scheduler]:
  override def service(in: (GraalManager, GrootHome, KvService)): ConfigRegistry ?=> Resource[IO, Scheduler] =
    val (graaljs, home, kv) = in
    Scheduler.resource(graaljs, home = home.path, kv = Some(kv))

  override def routes(scheduler: Scheduler): CommandsScope ?=> Unit = commands("schedule") {
    description("Event-driven scheduling of isolated GraalJS tasks with persistent retries")

    val invalid = response.json[ErrorBody](400) { description("Invalid schedule configuration") }
    val missing = response.json[ErrorBody](404) { description("Job not found") }
    recover {
      case error: InvalidSchedule => invalid(ErrorBody("invalid_schedule", error.getMessage))
      case error: MissingJob => missing(ErrorBody("not_found", error.getMessage))
    }

    command[List[ScheduleEntry]]("list") {
      description("List scheduled jobs, their runtime state and queue status")
      handle { scheduler.list }
    }

    command[ScheduleJob]("new") {
      description("Schedule a JavaScript file; each execution and retry reads and SHA-256 hashes its contents, reusing the Source when unchanged")
      val name = param[String]("name", "Job name") {
        minLength(1); maxLength(200)
        constraint("Must be non-blank and contain no NUL")(Validation.isValidName)
      }
      val input = body[ScheduleJob]("script: absolute server-side JavaScript file path; interval, execution limits and retry policy")
      handle { scheduler.put(name.value, input.value) }
    }

    command[Unit]("delete") {
      description("Delete a job; existing execution may finish and current runtime state is cleared")
      val name = param[String]("name", "Job name") {
        minLength(1); maxLength(200)
        constraint("Must be non-blank and contain no NUL")(Validation.isValidName)
      }
      handle { scheduler.delete(name.value) }
    }

    command[JobState]("reset") {
      description("Clear runtime state so an enabled job becomes due without overlapping an active run")
      val name = param[String]("name", "Job name") {
        minLength(1); maxLength(200)
        constraint("Must be non-blank and contain no NUL")(Validation.isValidName)
      }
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
