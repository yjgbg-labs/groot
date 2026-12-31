package groot.webhook

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.graaljs.GraalManager
import groot.core.kv.KvService

object WebhookModule extends GrootModule[(KvService, GraalManager), WebhookService], Configured["webhook", WebhookConfig]:
  override def service(in: (KvService, GraalManager)): ConfigRegistry ?=> Resource[IO, WebhookService] =
    val (kv, graaljs) = in
    WebhookService.resource(kv, graaljs, currentConfig)

  override def routes(service: WebhookService): CommandsScope ?=> Unit = commands("webhook") {
    description("HTTP webhooks with host routing, auth guards, immediate 200 ok reply and cached GraalJS handlers")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid webhook definition or domain") }
    val missing = response.json[ErrorBody](404) { description("Webhook not found") }
    val conflict = response.json[ErrorBody](409) { description("Domain is already bound to another webhook") }
    val large = response.json[ErrorBody](413) { description("Webhook JS source exceeds 1 MiB") }

    recover {
      case e: WebhookFailure =>
        val out = e.code match
          case "webhook_not_found" => missing
          case "domain_conflict"   => conflict
          case "webhook_limit"     => large
          case _                   => invalid
        out(ErrorBody(e.code, e.getMessage))
    }

    command[WebhookInfo]("add") {
      description("Create or update a webhook (idempotent upsert); validates method/path/secret, immediately replies 200 ok, and runs cached GraalJS handler with `event`")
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
      description("Remove a webhook definition")
      val name = param[String]("name", "Webhook name") { minLength(1); maxLength(128) }
      handle { service.remove(name.value) }
    }
  }
