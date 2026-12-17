package groot.httpserver

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object HttpServerModule extends GrootModule[HttpServerService, HttpServerConfig]("httpServer", HttpServerConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, HttpServerConfig]): Resource[IO, HttpServerService] =
    HttpServerService.resource(ctx.kv, ctx.sdk, cfg.get)

  override def routes(service: HttpServerService): CommandsScope ?=> Unit = commands("httpServer") {
    description("Bind domains (*.yjgbg.lab via Mihomo DNS, *.yjgbg.com via Cloudflare DNS + Tunnel) to event streams and reply to inbound HTTP requests")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid binding, domain or response payload") }
    val missing = response.json[ErrorBody](404) { description("Binding or target stream not found") }
    val conflict = response.json[ErrorBody](409) { description("Domain is already bound to another stream") }
    val upstream = response.json[ErrorBody](502) { description("Failed to sync DNS/tunnel or publish to stream") }

    recover {
      case e: HttpServerFailure =>
        val out = e.code match
          case "binding_not_found" | "stream_not_found" => missing
          case "domain_conflict"                        => conflict
          case "dns_error" | "stream_error"             => upstream
          case _                                        => invalid
        out(ErrorBody(e.code, e.getMessage))
    }

    command[HttpBindingInfo]("bind") {
      description("Bind one or more domains (*.yjgbg.lab / *.yjgbg.com) to a stream; auto-syncs Mihomo DNS or Cloudflare DNS + Tunnel and auto-creates the stream if absent")
      val stream = param[String]("stream", "Target stream name") {
        minLength(1); maxLength(128)
        constraint("Must not be blank")(Contracts.nonBlank)
      }
      val definition = body[HttpBindRequest]("List of domains, optional timeout, maxBodyBytes and autoCreateStream flag")
      handle { service.bind(stream.value, definition.value) }
    }

    command[Unit]("unbind") {
      description("Unbind all domains from a stream and clean up their Mihomo DNS / Cloudflare DNS + Tunnel entries")
      val stream = param[String]("stream", "Target stream name") { minLength(1); maxLength(128) }
      handle { service.unbind(stream.value) }
    }

    command[List[HttpBindingInfo]]("list") {
      description("List active HTTP domain-to-stream bindings, listen address and request metrics")
      handle { service.list }
    }

    command[HttpServerResponseReceipt]("response") {
      description("Deliver an HTTP response for an in-flight inbound request identified by reqId")
      val input = body[HttpServerResponseRequest]("reqId, HTTP status (default 200), headers, optional body and bodyEncoding (utf8|base64)") { logSkip() }
      handle { service.respond(input.value) }
    }
  }
