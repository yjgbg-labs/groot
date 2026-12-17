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
    @positive maxEventBytes: Int = 1048576
) derives JsonModel, Validator

final case class StreamFailure(code: String, message: String) extends RuntimeException(message)

final case class StreamDefineRequest(
    schema: Json,
    description: Option[String] = None
) derives JsonModel, Validator

final case class ListenerAddRequest(
    @nonBlank code: String,
    @positive concurrency: Option[Int] = None,
    @duration cpu: Option[String] = None,
    @duration timeout: Option[String] = None,
    resource: Option[Map[String, Double]] = None,
    enabled: Option[Boolean] = None,
    overwrite: Option[Boolean] = None
) derives JsonModel, Validator

private[stream] final case class StoredStream(
    name: String,
    schema: Json,
    description: Option[String] = None,
    createdAt: String,
    updatedAt: String
) derives JsonModel

private[stream] final case class StoredListener(
    stream: String,
    name: String,
    code: String,
    concurrency: Int,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean = true,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class StreamInfo(
    name: String,
    schema: Json,
    description: Option[String] = None,
    listenerCount: Int,
    publishedCount: Long,
    createdAt: String,
    updatedAt: String
) derives JsonModel

final case class ListenerInfo(
    stream: String,
    name: String,
    code: String,
    concurrency: Int,
    cpu: String,
    timeout: String,
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean,
    inFlight: Int,
    received: Long,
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
