package groot.resend

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import io.circe.Json
import java.net.http.HttpClient

object ResendModule extends GrootModule[HttpClient, ResendService], Configured["resend", ResendConfig]:
  override def service(http: HttpClient): ConfigRegistry ?=> Resource[IO, ResendService] =
    ResendService.resource(http, currentConfig)

  override def routes(service: ResendService): CommandsScope ?=> Unit = commands("resend") {
    description("Send emails, inspect delivery status, read inbound received emails/attachments and call raw Resend REST APIs")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Resend request or missing resend.apiKey") }
    val unauth = response.json[ErrorBody](401) { description("Resend API authentication or permission error") }
    val missing = response.json[ErrorBody](404) { description("Resend resource not found") }
    val rateLimited = response.json[ErrorBody](429) { description("Resend rate limit exceeded") }
    val upstream = response.json[ErrorBody](502) { description("Resend upstream error") }
    val timedOut = response.json[ErrorBody](504) { description("Resend request timed out") }

    recover {
      case e: ResendFailure =>
        val out = e.code match
          case "invalid_resend" | "resend_unconfigured" => invalid
          case "resend_auth"                            => unauth
          case "resend_not_found"                       => missing
          case "resend_rate_limited"                    => rateLimited
          case "resend_timeout"                         => timedOut
          case _                                        => upstream
        out(ErrorBody(e.code, e.getMessage))
    }

    command[ResendSendReceipt]("send") {
      description("Send an email via Resend; defaults `from` to resend.defaultFrom when omitted")
      val input = body[ResendSendRequest]("Recipients, subject, text/html body, optional from, cc, bcc, replyTo and headers") { logSkip() }
      handle { service.send(input.value) }
    }

    commands("email") {
      description("Inspect outbound emails sent via Resend")

      command[Json]("list") {
        description("List recently sent emails")
        val limit = param[Option[Int]]("limit", "Maximum number of emails to return (1..100)") {
          constraint("Must be between 1 and 100")(_.forall(n => n >= 1 && n <= 100))
        }
        handle { service.listEmails(limit.value) }
      }

      command[Json]("get") {
        description("Retrieve a sent email's delivery details by ID")
        val id = param[String]("id", "Resend email ID") { minLength(1); maxLength(128) }
        handle { service.getEmail(id.value) }
      }
    }

    commands("received") {
      description("Read inbound emails and attachments received by Resend")

      command[Json]("list") {
        description("List recently received inbound emails")
        val limit = param[Option[Int]]("limit", "Maximum number of emails to return (1..100)") {
          constraint("Must be between 1 and 100")(_.forall(n => n >= 1 && n <= 100))
        }
        handle { service.listReceived(limit.value) }
      }

      command[Json]("get") {
        description("Retrieve full content (text, html, headers, attachments) of a received email by ID")
        val id = param[String]("id", "Received email ID") { minLength(1); maxLength(128) }
        handle { service.getReceived(id.value) }
      }

      command[Json]("attachment") {
        description("Retrieve download URL and metadata for a received email attachment")
        val emailId = param[String]("emailId", "Received email ID") { minLength(1); maxLength(128) }
        val attachmentId = param[String]("attachmentId", "Attachment ID") { minLength(1); maxLength(128) }
        handle { service.getReceivedAttachment(emailId.value, attachmentId.value) }
      }
    }

    command[ResendApiResponse]("api") {
      description("Invoke any raw Resend REST API endpoint (e.g. /domains, /webhooks)")
      val input = body[ResendApiRequest]("HTTP method, path, optional query parameters and JSON body") { logSkip() }
      handle { service.api(input.value) }
    }
  }
