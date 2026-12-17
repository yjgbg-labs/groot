package groot.httpserver

import framework.model.JsonModel
import framework.validation.*

final case class HttpServerConfig(
    enabled: Boolean = true,
    @nonBlank host: String = "0.0.0.0",
    @range(0, 65535) port: Int = 18081,
    @duration defaultTimeout: String = "30s",
    @positive maxBodyBytes: Int = 1048576,
    @nonBlank mihomoTargetIp: String = "10.0.0.104",
    @nonBlank cloudflareOriginUrl: String = "http://10.0.0.104:18081",
    cloudflareAccountId: String = "b3443d038abd9db33a4ed45fb2bff27d",
    cloudflareZone: String = "yjgbg.com",
    cloudflareTunnelId: String = "33913d9e-2bbf-4695-8a50-ab69c7e5fc4e",
    syncDns: Boolean = true
) derives JsonModel, Validator

final case class HttpServerFailure(code: String, message: String) extends RuntimeException(message)

final case class HttpBindRequest(
    domains: List[String],
    @duration timeout: Option[String] = None,
    @positive maxBodyBytes: Option[Int] = None,
    autoCreateStream: Option[Boolean] = None
) derives JsonModel, Validator

final case class HttpServerResponseRequest(
    @nonBlank reqId: String,
    @range(100, 599) status: Int = 200,
    headers: Map[String, String] = Map.empty,
    body: Option[String] = None,
    bodyEncoding: String = "utf8"
) derives JsonModel, Validator

final case class HttpServerResponseReceipt(
    reqId: String,
    delivered: Boolean
) derives JsonModel

private[httpserver] final case class StoredBinding(
    stream: String,
    domains: List[String],
    timeout: String,
    maxBodyBytes: Int,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class HttpBindingInfo(
    stream: String,
    domains: List[String],
    timeout: String,
    maxBodyBytes: Int,
    listenAddress: Option[String] = None,
    inFlight: Int = 0,
    requests: Long = 0L,
    responded: Long = 0L,
    timedOut: Long = 0L,
    createdAt: String,
    updatedAt: String
) derives JsonModel
