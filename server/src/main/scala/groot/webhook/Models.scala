package groot.webhook

import framework.model.JsonModel
import framework.validation.*
import groot.core.graaljs.TaskError

final case class WebhookConfig(
    enabled: Boolean = true,
    @nonBlank host: String = "0.0.0.0",
    @range(0, 65535) port: Int = 18081,
    @duration defaultCpu: String = "5s",
    @duration defaultTimeout: String = "30s",
    @positive maxBodyBytes: Int = 1048576,
    @nonBlank mihomoTargetIp: String = "10.0.0.104",
    @nonBlank cloudflareOriginUrl: String = "http://10.0.0.104:18081",
    cloudflareAccountId: String = "b3443d038abd9db33a4ed45fb2bff27d",
    cloudflareZone: String = "yjgbg.com",
    cloudflareTunnelId: String = "33913d9e-2bbf-4695-8a50-ab69c7e5fc4e",
    syncDns: Boolean = true
) derives JsonModel, Validator

final case class WebhookFailure(code: String, message: String) extends RuntimeException(message)

final case class WebhookAddRequest(
    domains: List[String],
    @nonBlank code: String,
    path: Option[String] = None,
    methods: Option[List[String]] = None,
    secretHeader: Option[String] = None,
    secretValue: Option[String] = None,
    @positive maxBodyBytes: Option[Int] = None,
    @duration cpu: Option[String] = None,
    @duration timeout: Option[String] = None,
    resource: Option[Map[String, Double]] = None
) derives JsonModel, Validator

private[webhook] final case class StoredWebhook(
    name: String,
    domains: List[String],
    path: String,
    methods: List[String],
    secretHeader: Option[String] = None,
    secretValue: Option[String] = None,
    maxBodyBytes: Int,
    code: String,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean = true,
    description: Option[String] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class WebhookSummary(
    name: String,
    domains: List[String],
    path: String,
    methods: List[String],
    secretHeader: Option[String] = None,
    hasSecret: Boolean = false,
    maxBodyBytes: Int,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean,
    description: Option[String] = None,
    listenAddress: Option[String] = None,
    inFlight: Int,
    received: Long,
    succeeded: Long,
    failed: Long,
    lastError: Option[TaskError] = None,
    lastEventAt: Option[String] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class WebhookInfo(
    name: String,
    domains: List[String],
    path: String,
    methods: List[String],
    secretHeader: Option[String] = None,
    hasSecret: Boolean = false,
    maxBodyBytes: Int,
    code: String,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean,
    description: Option[String] = None,
    listenAddress: Option[String] = None,
    inFlight: Int,
    received: Long,
    succeeded: Long,
    failed: Long,
    lastError: Option[TaskError] = None,
    lastEventAt: Option[String] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel
