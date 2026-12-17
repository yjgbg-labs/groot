package groot.stream

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import io.circe.Json

object StreamModule extends GrootModule[StreamService, StreamConfig]("stream", StreamConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, StreamConfig]): Resource[IO, StreamService] =
    StreamService.resource(ctx.kv, ctx.graaljs, cfg.get)

  override def routes(service: StreamService): CommandsScope ?=> Unit = commands("stream") {
    description("Schema-validated event streams with push-based GraalJS listeners and concurrency backpressure")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid stream/listener definition or event schema violation") }
    val missing = response.json[ErrorBody](404) { description("Stream or listener not found") }
    val conflict = response.json[ErrorBody](409) { description("Stream has active listeners or listener already exists") }
    val large = response.json[ErrorBody](413) { description("Event payload or listener source exceeds size limit") }

    recover {
      case e: StreamFailure =>
        val out = e.code match
          case "stream_not_found" | "listener_not_found"     => missing
          case "stream_has_listeners" | "listener_exists"    => conflict
          case "stream_limit"                                => large
          case _                                             => invalid
        out(ErrorBody(e.code, e.getMessage))
    }

    command[StreamInfo]("add") {
      description("Add or update a named event stream with a JSON Schema for validating published events")
      val name = param[String]("name", "Unique stream name (alphanumeric, '.', '_', '-')") {
        minLength(1); maxLength(128)
        constraint("Must not be blank")(Contracts.nonBlank)
      }
      val definition = body[StreamDefineRequest]("Stream JSON Schema and optional description")
      handle { service.add(name.value, definition.value) }
    }

    command[List[StreamInfo]]("list") {
      description("List all defined streams, sorted by name")
      handle { service.list }
    }

    command[StreamInfo]("get") {
      description("Inspect a stream's schema, listener count and publish metrics")
      val name = param[String]("name", "Stream name") { minLength(1); maxLength(128) }
      handle { service.get(name.value) }
    }

    command[Unit]("remove") {
      description("Remove a stream definition; fails with 409 if listeners are attached unless force=true")
      val name = param[String]("name", "Stream name") { minLength(1); maxLength(128) }
      val force = param[Boolean]("force", "Also remove all listeners attached to this stream") { default(false) }
      handle { service.remove(name.value, force.value) }
    }

    command[PublishReceipt]("publish") {
      description("Validate a JSON event against the stream schema and push it to all enabled listeners; blocks when any listener is at full concurrency")
      val stream = param[String]("stream", "Target stream name") { minLength(1); maxLength(128) }
      val event = body[Json]("Event JSON payload matching the stream schema; injected directly as `event` in listeners") { logSkip() }
      handle { service.publish(stream.value, event.value) }
    }

    commands("listener") {
      description("Manage GraalJS listeners attached to streams")

      command[ListenerInfo]("add") {
        description("Attach a GraalJS listener to a stream; `event` is the published JSON and `meta` holds { id, stream, ts }")
        val stream = param[String]("stream", "Target stream name") { minLength(1); maxLength(128) }
        val name = param[String]("name", "Unique listener name within the stream") {
          minLength(1); maxLength(128)
          constraint("Must not be blank")(Contracts.nonBlank)
        }
        val request = body[ListenerAddRequest]("Listener JS code, concurrency (default 1), cpu/timeout limits, resource claims and overwrite flag") { logSkip() }
        handle { service.addListener(stream.value, name.value, request.value) }
      }

      command[Unit]("remove") {
        description("Detach a listener from a stream; in-flight executions finish before releasing resources")
        val stream = param[String]("stream", "Target stream name") { minLength(1); maxLength(128) }
        val name = param[String]("name", "Listener name") { minLength(1); maxLength(128) }
        handle { service.removeListener(stream.value, name.value) }
      }

      command[List[ListenerInfo]]("list") {
        description("List listeners and live execution metrics, optionally filtered by stream")
        val stream = param[Option[String]]("stream", "Optional stream name filter")
        handle { service.listListeners(stream.value) }
      }
    }
  }
