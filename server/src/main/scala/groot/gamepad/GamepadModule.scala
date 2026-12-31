package groot.gamepad

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import groot.{BlockingStreamPool, Configured, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.graaljs.GraalManager
import groot.core.kv.KvService

object GamepadModule
    extends GrootModule[(KvService, GraalManager, BlockingStreamPool), GamepadService],
      Configured["gamepad", GamepadConfig]:
  override def service(
      in: (KvService, GraalManager, BlockingStreamPool)
  ): ConfigRegistry ?=> Resource[IO, GamepadService] =
    val (kv, graaljs, streams) = in
    GamepadService.resource(kv, graaljs, currentConfig, streams = streams)

  override def routes(service: GamepadService): CommandsScope ?=> Unit = commands("gamepad") {
    description("Non-grabbing Linux evdev gamepad button-chord and charging-dock triggers with cached GraalJS handlers (zero interference with in-game controller input)")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid gamepad binding name, button name, holdMs or resource constraint") }
    val missing = response.json[ErrorBody](404) { description("Gamepad binding not found") }
    val conflict = response.json[ErrorBody](409) { description("Trigger is already bound to another gamepad binding") }
    val large = response.json[ErrorBody](413) { description("Gamepad JS source exceeds 1 MiB") }

    recover { case e: GamepadFailure =>
      val out = e.code match
        case "gamepad_not_found" => missing
        case "trigger_conflict"  => conflict
        case "gamepad_limit"     => large
        case _                   => invalid
      out(ErrorBody(e.code, e.getMessage))
    }

    command[GamepadStatus]("status") {
      description("Inspect connected gamepads (/dev/input/event*), charging-dock idle state, live pressed buttons and active binding counts")
      handle { service.status }
    }

    command[GamepadBindingInfo]("add") {
      description("Create or update a gamepad binding (idempotent upsert); binds a button chord (short press or holdMs) or lifecycle event (connect/dock/disconnect) to a cached GraalJS script receiving `event`")
      val name = param[String]("name", "Unique binding name (alphanumeric, '.', '_', '-')") {
        minLength(1); maxLength(128)
        constraint("Must not be blank")(Contracts.nonBlank)
      }
      val enabled = param[Boolean]("enabled", "Whether this binding actively listens for gamepad events") { default(true) }
      val descriptionText = param[Option[String]]("description", "Optional human-readable description")
      val request = body[GamepadAddRequest]("Either buttons (1..8 names, optional holdMs) or lifecycle (connect/dock/disconnect), cooldownMs, and GraalJS handler code") {
        logSkip()
      }
      handle { service.add(name.value, enabled.value, descriptionText.value, request.value) }
    }

    command[Vector[GamepadBindingSummary]]("list") {
      description("List all gamepad bindings and live execution metrics without JS source; use get to inspect code")
      handle { service.list }
    }

    command[GamepadBindingInfo]("get") {
      description("Inspect a single gamepad binding including its JS handler code")
      val name = param[String]("name", "Gamepad binding name") { minLength(1); maxLength(128) }
      handle { service.get(name.value) }
    }

    command[Unit]("remove") {
      description("Remove a gamepad binding definition")
      val name = param[String]("name", "Gamepad binding name") { minLength(1); maxLength(128) }
      handle { service.remove(name.value) }
    }
  }
