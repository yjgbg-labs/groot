package groot.stream

import framework.model.JsonModel
import framework.validation.*
import groot.core.graaljs.TaskError
import io.circe.Json

final case class StreamConfig(
    @duration defaultCpu: String = "5s",
    @duration defaultTimeout: String = "30s",
    @positive defaultConcurrency: Int = 1,
    @positive maxConcurrency: Int = 64,
    @positive maxEventBytes: Int = 1048576,
    webhookEnabled: Boolean = true,
    @nonBlank webhookHost: String = "0.0.0.0",
    @range(0, 65535) webhookPort: Int = 18081,
    @nonBlank mihomoTargetIp: String = "10.0.0.104",
    @nonBlank cloudflareOriginUrl: String = "http://10.0.0.104:18081",
    cloudflareAccountId: String = "b3443d038abd9db33a4ed45fb2bff27d",
    cloudflareZone: String = "yjgbg.com",
    cloudflareTunnelId: String = "33913d9e-2bbf-4695-8a50-ab69c7e5fc4e",
    syncDns: Boolean = true
) derives JsonModel, Validator

final case class StreamFailure(code: String, message: String) extends RuntimeException(message)

final case class EventsAddRequest(
    schema: Json,
    description: Option[String] = None
) derives JsonModel, Validator

final case class WebhookAddRequest(
    domains: List[String],
    path: Option[String] = None,
    methods: Option[List[String]] = None,
    secretHeader: Option[String] = None,
    secretValue: Option[String] = None,
    @positive maxBodyBytes: Option[Int] = None,
    description: Option[String] = None
) derives JsonModel, Validator

final case class FlatMapAddRequest(
    @nonBlank code: String,
    to: Option[String] = None,
    @positive concurrency: Option[Int] = None,
    @duration cpu: Option[String] = None,
    @duration timeout: Option[String] = None,
    resource: Option[Map[String, Double]] = None,
    enabled: Option[Boolean] = None,
    overwrite: Option[Boolean] = None
) derives JsonModel, Validator

private[stream] final case class StoredWebhook(
    domains: List[String],
    path: String,
    methods: List[String],
    secretHeader: Option[String] = None,
    secretValue: Option[String] = None,
    maxBodyBytes: Int
) derives JsonModel

private[stream] final case class StoredEvents(
    name: String,
    kind: String = "topic",
    schema: Json,
    description: Option[String] = None,
    webhook: Option[StoredWebhook] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel

private[stream] final case class StoredFlatMap(
    from: String,
    name: String,
    to: Option[String] = None,
    code: String,
    concurrency: Int,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean = true,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class WebhookInfo(
    domains: List[String],
    path: String,
    methods: List[String],
    secretHeader: Option[String] = None,
    hasSecret: Boolean = false,
    maxBodyBytes: Int,
    listenAddress: Option[String] = None
) derives JsonModel

final case class EventStreamSummary(
    name: String,
    kind: String,
    description: Option[String] = None,
    webhook: Option[WebhookInfo] = None,
    subscriberCount: Int,
    publishedCount: Long,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class EventStreamInfo(
    name: String,
    kind: String,
    schema: Json,
    description: Option[String] = None,
    webhook: Option[WebhookInfo] = None,
    subscriberCount: Int,
    publishedCount: Long,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class FlatMapInfo(
    from: String,
    name: String,
    to: Option[String] = None,
    code: String,
    concurrency: Int,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean,
    inFlight: Int,
    received: Long,
    emitted: Long,
    succeeded: Long,
    failed: Long,
    lastError: Option[TaskError] = None,
    lastEventAt: Option[String] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class PublishReceipt(
    eventId: String,
    stream: String,
    ts: Long,
    dispatched: Int
) derives JsonModel
