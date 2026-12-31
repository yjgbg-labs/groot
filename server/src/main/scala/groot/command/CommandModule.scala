package groot.command

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, DynamicOverlayRegistry, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.graaljs.GraalManager
import groot.core.kv.KvService

object CommandModule
    extends GrootModule[(KvService, GraalManager, DynamicOverlayRegistry), CommandService],
      Configured["command", CommandConfig]:
  override def service(
      in: (KvService, GraalManager, DynamicOverlayRegistry)
  ): ConfigRegistry ?=> Resource[IO, CommandService] =
    val (kv, graaljs, overlay) = in
    CommandService.resource(kv, graaljs, overlay, configSignal)

  override def routes(service: CommandService): CommandsScope ?=> Unit = commands("command") {
    description("Register, inspect, update, remove or reset dynamic GraalJS-backed OpenAPI commands (mounted live into /openapi.json, CLI, Code Mode and tools.*)")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid command ID, parameter schema or JavaScript source") }
    val missing = response.json[ErrorBody](404) { description("Dynamic command not found") }
    val conflict = response.json[ErrorBody](409) { description("Command ID conflicts with a compiled Groot module or reserved namespace") }
    val large = response.json[ErrorBody](413) { description("Command JavaScript source exceeds 1 MiB") }

    recover { case e: CommandFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "command_not_found" => missing(b)
        case "command_conflict"  => conflict(b)
        case "command_limit"     => large(b)
        case _                   => invalid(b)
    }

    command[CommandInfo]("add") {
      description("Create or update a dynamic OpenAPI command (idempotent upsert); compiles and caches `async (args) => { ... }` on GraalJS and live-mounts it into /openapi.json")
      val id = param[String]("id", "Namespaced command ID '<namespace>.<name>' (e.g. 'bilibili.play', 'qishui.play', 'tv.watch')") {
        minLength(3)
        maxLength(128)
        pattern("^[A-Za-z][A-Za-z0-9_-]*(\\.[A-Za-z][A-Za-z0-9_-]*)+$")
      }
      val enabled = param[Boolean]("enabled", "Whether this command is mounted in /openapi.json and HTTP routing") {
        default(true)
      }
      val req = body[CommandAddRequest]("Command description, optional groupDescription, typed params schema, GraalJS `args` handler body, exposeOn clients, and optional cpu/timeout/resource limits") {
        logSkip()
      }
      handle { service.add(id.value, enabled.value, req.value) }
    }

    command[Vector[CommandSummary]]("list") {
      description("List all registered dynamic commands (including built-ins such as bilibili.play, mgtv.play and qishui.play) with invocation metrics")
      val includeDisabled = param[Boolean]("includeDisabled", "Include disabled commands in the returned list") {
        default(true)
      }
      handle { service.list(includeDisabled.value) }
    }

    command[CommandInfo]("get") {
      description("Inspect a single dynamic command including its full parameter schema and GraalJS handler code")
      val id = param[String]("id", "Namespaced command ID (e.g. 'bilibili.play')") {
        minLength(3)
        maxLength(128)
      }
      handle { service.get(id.value) }
    }

    command[Unit]("remove") {
      description("Remove a dynamic command and immediately unmount it from /openapi.json (built-ins stay removed across restarts until command.reset)")
      val id = param[String]("id", "Namespaced command ID to remove") {
        minLength(3)
        maxLength(128)
      }
      handle { service.remove(id.value) }
    }

    command[Vector[CommandSummary]]("reset") {
      description("Restore one built-in dynamic command (when id is provided) or all built-in commands (bilibili.play, mgtv.play, qishui.play) back to factory GraalJS definitions")
      val id = param[Option[String]]("id", "Optional built-in command ID to reset (omit to reset all built-in commands)")
      handle { service.reset(id.value) }
    }
  }
