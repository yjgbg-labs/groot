package groot.webhook

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object WebhookModule extends GrootModule[WebhookService, WebhookConfig]("webhook", WebhookConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, WebhookConfig]): Resource[IO, WebhookService] =
    WebhookService.resource(ctx.kv, ctx.graaljs, ctx.sdk, cfg.get)

  override def routes(service: WebhookService): CommandsScope ?=> Unit = commands("webhook") {
    description("HTTP webhooks bound to *.yjgbg.lab (Mihomo DNS) and *.yjgbg.com (Cloudflare DNS + Tunnel) with cached GraalJS handlers")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid webhook definition or domain") }
    val missing = response.json[ErrorBody](404) { description("Webhook not found") }
    val conflict = response.json[ErrorBody](409) { description("Domain is already bound to another webhook") }
    val large = response.json[ErrorBody](413) { description("Webhook JS source exceeds 1 MiB") }
    val upstream = response.json[ErrorBody](502) { description("Failed to sync Mihomo DNS or Cloudflare DNS/Tunnel") }

    recover {
      case e: WebhookFailure =>
        val out = e.code match
          case "webhook_not_found" => missing
          case "domain_conflict"   => conflict
          case "webhook_limit"     => large
          case "dns_error"         => upstream
          case _                   => invalid
        out(ErrorBody(e.code, e.getMessage))
    }

    command[WebhookInfo]("add") {
      description("Create or update a webhook (idempotent upsert); binds domains, validates method/path/secret, immediately replies 200 ok, and runs cached GraalJS handler with `event`")
      val name = param[String]("name", "Unique webhook name (alphanumeric, '.', '_', '-')") {
        minLength(1); maxLength(128)
        constraint("Must not be blank")(Contracts.nonBlank)
      }
      val enabled = param[Boolean]("enabled", "Whether this webhook accepts inbound requests") { default(true) }
      val descriptionText = param[Option[String]]("description", "Optional human-readable description")
      val request = body[WebhookAddRequest]("Bound domains, JS handler code, optional path/methods/secretHeader/secretValue/maxBodyBytes/cpu/timeout/resource") { logSkip() }
      handle { service.add(name.value, enabled.value, descriptionText.value, request.value) }
    }

    command[List[WebhookSummary]]("list") {
      description("List all webhooks and live metrics without JS code (secret redacted); use get to inspect code")
      handle { service.list }
    }

    command[WebhookInfo]("get") {
      description("Inspect a single webhook including its JS handler code (secret redacted)")
      val name = param[String]("name", "Webhook name") { minLength(1); maxLength(128) }
      handle { service.get(name.value) }
    }

    command[Unit]("remove") {
      description("Remove a webhook and clean up its Mihomo DNS / Cloudflare DNS + Tunnel entries")
      val name = param[String]("name", "Webhook name") { minLength(1); maxLength(128) }
      handle { service.remove(name.value) }
    }
  }
