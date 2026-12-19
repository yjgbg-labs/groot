package groot.stream

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import fs2.concurrent.Signal
import groot.notify.{NotifyModule, NotifyRequest, NotifyService}
import groot.{GrootModule, ServerContext}
import io.circe.Json

object StreamModule extends GrootModule[StreamService, StreamConfig]("stream", StreamConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, StreamConfig]): Resource[IO, StreamService] =
    for
      notify <- NotifyService.resource(config = ctx.config(NotifyModule.config), httpClient = Some(ctx.http))
      deliver = (sessionId: String, message: String) =>
        notify.send(NotifyRequest(sessionId, message)).void.adaptError { err =>
          StreamFailure("delivery_error", s"Failed to deliver message to session '$sessionId': ${err.getMessage}")
        }
      svc <- StreamService.resource(ctx.kv, ctx.graaljs, ctx.sdk, cfg.get, Some(deliver))
    yield svc

  override def routes(service: StreamService): CommandsScope ?=> Unit = commands("stream") {
    description("Event streams (topic, HTTP webhook, virtual session:<id> sinks) and cached GraalJS flatMap subscriptions with concurrency backpressure")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid stream/flatMap definition, domain, or event schema violation") }
    val missing = response.json[ErrorBody](404) { description("Events stream or flatMap subscriber not found") }
    val conflict = response.json[ErrorBody](409) { description("Domain conflict, existing flatMap, or active subscribers prevent removal") }
    val large = response.json[ErrorBody](413) { description("Event payload or flatMap source exceeds size limit") }
    val upstream = response.json[ErrorBody](502) { description("Failed to sync DNS/tunnel or deliver to session sink") }

    recover {
      case e: StreamFailure =>
        val out = e.code match
          case "stream_not_found" | "flatmap_not_found"                               => missing
          case "stream_has_subscribers" | "flatmap_exists" | "domain_conflict" | "stream_conflict" => conflict
          case "stream_limit"                                                         => large
          case "dns_error" | "delivery_error"                                         => upstream
          case _                                                                      => invalid
        out(ErrorBody(e.code, e.getMessage))
    }

    commands("events") {
      description("Define topic or HTTP webhook event streams, inspect them, and publish events (including virtual session:<id> sinks)")

      command[EventStreamInfo]("add") {
        description("Create or update a schema-validated topic event stream")
        val name = param[String]("name", "Unique events stream name (alphanumeric, '.', '_', '-')") {
          minLength(1); maxLength(128)
          constraint("Must not be blank")(Contracts.nonBlank)
        }
        val definition = body[EventsAddRequest]("Stream JSON Schema and optional description")
        handle { service.addEvents(name.value, definition.value) }
      }

      command[EventStreamInfo]("webhook") {
        description("Create or update an HTTP webhook event stream bound to *.yjgbg.lab (Mihomo DNS) / *.yjgbg.com (Cloudflare DNS + Tunnel); automatically validates and replies 200 ok")
        val name = param[String]("name", "Unique events stream name") {
          minLength(1); maxLength(128)
          constraint("Must not be blank")(Contracts.nonBlank)
        }
        val definition = body[WebhookAddRequest]("Bound domains, optional path, methods (default [POST]), secretHeader/secretValue, maxBodyBytes and description") { logSkip() }
        handle { service.addWebhook(name.value, definition.value) }
      }

      command[List[EventStreamSummary]]("list") {
        description("List all defined event streams (topic and webhook) without schemas, sorted by name; use get to inspect schema")
        handle { service.listEvents }
      }

      command[EventStreamInfo]("get") {
        description("Inspect an event stream's schema, webhook binding (secret redacted) and metrics")
        val name = param[String]("name", "Events stream name") { minLength(1); maxLength(128) }
        handle { service.getEvents(name.value) }
      }

      command[Unit]("remove") {
        description("Remove an event stream (auto-cleans webhook DNS/Tunnel entries); fails with 409 if flatMaps are attached unless force=true")
        val name = param[String]("name", "Events stream name") { minLength(1); maxLength(128) }
        val force = param[Boolean]("force", "Also remove all flatMap subscribers attached to this stream") { default(false) }
        handle { service.removeEvents(name.value, force.value) }
      }

      command[PublishReceipt]("publish") {
        description("Publish a JSON event to a named events stream or virtual session:<id> sink; blocks when any flatMap subscriber is at full concurrency")
        val stream = param[String]("stream", "Target events stream name or session:<id>") { minLength(1); maxLength(256) }
        val event = body[Json]("Event JSON payload; injected directly as `event` in flatMap functions") { logSkip() }
        handle { service.publish(stream.value, event.value) }
      }
    }

    commands("flatMap") {
      description("Subscribe to an events stream with a cached GraalJS function returning an array of downstream events (or { to, event } routes when `to` is omitted)")

      command[FlatMapInfo]("add") {
        description("Attach a cached GraalJS flatMap from `from` events to an optional `to` target (events name or session:<id>)")
        val from = param[String]("from", "Source events stream name") { minLength(1); maxLength(128) }
        val name = param[String]("name", "Unique flatMap name within the source events stream") {
          minLength(1); maxLength(128)
          constraint("Must not be blank")(Contracts.nonBlank)
        }
        val request = body[FlatMapAddRequest]("JS code returning an array of emitted events, optional `to` target, concurrency (default 1), cpu/timeout limits, resource claims and overwrite flag") { logSkip() }
        handle { service.addFlatMap(from.value, name.value, request.value) }
      }

      command[Unit]("remove") {
        description("Detach a flatMap subscriber from an events stream")
        val from = param[String]("from", "Source events stream name") { minLength(1); maxLength(128) }
        val name = param[String]("name", "flatMap name") { minLength(1); maxLength(128) }
        handle { service.removeFlatMap(from.value, name.value) }
      }

      command[List[FlatMapInfo]]("list") {
        description("List flatMap subscribers and live execution metrics, optionally filtered by source events stream")
        val from = param[Option[String]]("from", "Optional source events stream name filter")
        handle { service.listFlatMaps(from.value) }
      }
    }
  }
