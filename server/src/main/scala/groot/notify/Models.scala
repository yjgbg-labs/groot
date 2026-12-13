package groot.notify

import framework.model.JsonModel
import framework.validation.*
import groot.core.graaljs.TaskError
import groot.schedule.{JobState, RetryPolicy}

final case class NotifyConfig(
    @positive maxActiveTriggers: Int = 256,
    @duration defaultEvery: String = "15s",
    @duration defaultCpu: String = "2s",
    @duration defaultScriptTimeout: String = "30s",
    @duration deliveryTimeout: String = "15s",
    deliveryRetry: RetryPolicy = NotifyTriggerManager.defaultDeliveryRetry,
    openCodeServiceFile: String = "",
    antigravityDaemonDir: String = ""
) derives JsonModel, Validator

case class NotifyRequest(
    @nonBlank targetSessionId: String,
    @nonBlank message: String
) derives JsonModel, Validator
case class Notification(id: String, targetSessionId: String, message: String, createdAt: String) derives JsonModel
case class NotifyReceipt(id: String, target: String) derives JsonModel

case class NotifyWhenRequest(
    @nonBlank code: String,
    @duration every: Option[String] = None,
    @nonNegativeDuration delay: Option[String] = None,
    once: Option[Boolean] = None,
    timeout: Option[String] = None,
    @duration cpu: Option[String] = None,
    @duration scriptTimeout: Option[String] = None,
    resource: Option[Map[String, Double]] = None
) derives JsonModel, Validator

case class NotifyAtRequest(
    @nonBlank at: String,
    @nonBlank message: String
) derives JsonModel, Validator

case class NotifyTrigger(
    id: String,
    sessionId: String,
    cwd: Option[String] = None,
    code: String,
    every: String,
    delay: String,
    once: Boolean,
    cpu: String,
    scriptTimeout: String,
    resource: Map[String, Double] = Map.empty,
    createdAt: String,
    expiresAt: Option[String] = None,
    nextRunAt: Option[String] = None,
    lastRunAt: Option[String] = None,
    lastFinishedAt: Option[String] = None,
    lastTriggeredAt: Option[String] = None,
    lastTaskId: Option[String] = None,
    lastError: Option[TaskError] = None,
    attempt: Int = 0,
    checkCount: Int = 0,
    triggerCount: Int = 0,
    status: String = "active"
) derives JsonModel

private[notify] case class StoredTrigger(
    id: String,
    sessionId: String,
    cwd: Option[String] = None,
    code: String,
    every: String,
    delay: String,
    once: Boolean,
    cpu: String,
    scriptTimeout: String,
    resource: Map[String, Double] = Map.empty,
    createdAt: String,
    firstRunAt: Option[String] = None,
    expiresAt: Option[String] = None,
    lastTriggeredAt: Option[String] = None,
    checkCount: Int = 0,
    triggerCount: Int = 0,
    status: String = "active",
    state: JobState = JobState(),
    seq: Long = 0L
) derives JsonModel

private[notify] case class NotifyFailure(code: String, message: String) extends RuntimeException(message)
