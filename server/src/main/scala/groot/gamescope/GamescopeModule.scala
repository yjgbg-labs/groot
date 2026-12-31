package groot.gamescope

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{BlockingStreamPool, Configured, GrootModule}
import groot.core.config.ConfigRegistry

object GamescopeModule extends GrootModule[BlockingStreamPool, GamescopeService], Configured["gamescope", GamescopeConfig]:
  override def service(streams: BlockingStreamPool): ConfigRegistry ?=> Resource[IO, GamescopeService] =
    GamescopeService.resource(currentConfig, streams = streams)

  override def routes(service: GamescopeService): CommandsScope ?=> Unit = commands("gamescope") {
    description("Run GUI apps and games inside isolated single-window gamescope virtual screens with deterministic groot-gamescope-<name> window classes")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid gamescope instance name, cwd, env or display option") }
    val missing = response.json[ErrorBody](404) { description("Gamescope instance not found") }
    val conflict = response.json[ErrorBody](409) { description("Duplicate active instance name, exited target or instance limit reached") }
    val upstream = response.json[ErrorBody](502) { description("Gamescope container exited prematurely or signal command failed") }
    val unavailable = response.json[ErrorBody](503) { description("Gamescope binary or host graphical display unavailable") }

    recover { case e: GamescopeFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_gamescope"     => invalid(b)
        case "gamescope_not_found"   => missing(b)
        case "gamescope_conflict"    => conflict(b)
        case "gamescope_unavailable" => unavailable(b)
        case _                       => upstream(b)
    }

    def nameParam(desc: String)(using CommandsScope): Input[String] =
      param[String]("name", desc) { pattern(GamescopeValidation.NamePattern) }

    command[GamescopeInstance]("start") {
      description("Launch a named gamescope container (windowClass = groot-gamescope-<name>) that lands in Sway backstage and optionally waits for its window")
      val req = body[GamescopeStartRequest]("Instance name, inner command/args/cwd/env, virtual/output resolution, upscaler filter (linear/fsr/nis/...) and window readiness wait") {
        logSkip()
      }
      handle { service.start(req.value) }
    }

    command[Vector[GamescopeInstance]]("list") {
      description("List active managed gamescope containers (set includeExited=true to inspect recently exited instances)")
      val includeExited = param[Boolean]("includeExited", "Include exited instances retained in recent history") { default(false) }
      val includeLogs = param[Boolean]("includeLogs", "Include ring-buffered stdout/stderr lines for each instance") { default(false) }
      handle { service.list(includeExited.value, includeLogs.value) }
    }

    command[GamescopeInstance]("signal") {
      description("Freeze (SIGSTOP) or resume (SIGCONT) a running gamescope container and its entire child process tree")
      val name = nameParam("Running gamescope instance name")
      val action = param[GamescopeSignalAction]("action", "Process tree signal action: freeze or resume")
      handle { service.signal(name.value, action.value) }
    }

    command[GamescopeInstance]("stop") {
      description("Gracefully terminate (or force-kill) a gamescope container and all descendant processes")
      val name = nameParam("Gamescope instance name")
      val force = param[Boolean]("force", "Send SIGKILL immediately instead of SIGTERM first") { default(false) }
      handle { service.stop(name.value, force.value) }
    }
  }
