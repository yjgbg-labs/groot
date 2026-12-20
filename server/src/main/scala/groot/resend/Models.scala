package groot.resend

import framework.model.JsonModel
import framework.validation.*
import io.circe.Json

final case class ResendConfig(
    apiKey: String = "",
    defaultFrom: String = "",
    @nonBlank apiBase: String = "https://api.resend.com",
    @duration timeout: String = "30s"
) derives JsonModel, Validator

final case class ResendFailure(code: String, message: String, status: Int = 502) extends RuntimeException(message)

final case class ResendSendRequest(
    to: List[String],
    @nonBlank subject: String,
    text: Option[String] = None,
    html: Option[String] = None,
    from: Option[String] = None,
    cc: Option[List[String]] = None,
    bcc: Option[List[String]] = None,
    replyTo: Option[List[String]] = None,
    headers: Option[Map[String, String]] = None
) derives JsonModel, Validator

final case class ResendSendReceipt(
    id: String
) derives JsonModel

final case class ResendApiRequest(
    @nonBlank path: String,
    method: String = "GET",
    query: Map[String, String] = Map.empty,
    body: Option[Json] = None
) derives JsonModel, Validator

final case class ResendApiResponse(
    status: Int,
    body: Json
) derives JsonModel
