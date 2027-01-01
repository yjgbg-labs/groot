package groot.http

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import java.net.http.HttpClient

object HttpModule extends GrootModule[HttpClient, HttpService], Configured["http", HttpConfig]:
  override def service(http: HttpClient): ConfigRegistry ?=> Resource[IO, HttpService] =
    HttpService.resource(currentConfig, httpClient = Some(http))

  override def routes(service: HttpService): CommandsScope ?=> Unit = command[HttpResponse]("http") {
    exposeOn(graaljs)
    description("Send an HTTP/HTTPS request with method, headers and optional UTF-8 body; return buffered UTF-8 response body")
    val request = body[HttpRequest]("HTTP request; defaults to GET, string bodies and responses use UTF-8") { logSkip() }
    val invalid = response.json[HttpError](400) { description("Invalid request or failed HTTP connection") }
    val timeout = response.json[HttpError](504) { description("HTTP request exceeded its 30-second deadline") }
    recover {
      case error: HttpFailure if error.name == "TimeoutError" => timeout(HttpError(error.name, error.getMessage))
      case error: HttpFailure => invalid(HttpError(error.name, error.getMessage))
    }
    handle { service(request.value) }
  }
