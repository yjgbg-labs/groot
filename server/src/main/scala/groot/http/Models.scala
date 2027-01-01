package groot.http

import framework.model.JsonModel
import framework.validation.*

final case class HttpConfig(
    @duration timeout: String = "30s",
    @min(0) @max(100) maxRedirects: Int = 20,
    @positive maxHeaderBytes: Int = 64 * 1024
) derives JsonModel, Validator

case class HttpRequest(
    url: String,
    method: String = "GET",
    headers: Map[String, String] = Map.empty,
    body: Option[String] = None
) derives JsonModel

case class HttpResponse(
    url: String,
    status: Int,
    statusText: String,
    ok: Boolean,
    redirected: Boolean,
    headers: Map[String, String],
    body: String,
    setCookies: List[String]
) derives JsonModel

case class HttpError(name: String, message: String) derives JsonModel
case class HttpFailure(name: String, message: String) extends RuntimeException(message)
