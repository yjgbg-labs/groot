package groot.schedule

import io.circe.{Decoder, DecodingFailure}
import framework.model.JsonModel
import framework.validation.*
import groot.core.graaljs.TaskError
import java.time.Instant
import java.nio.file.{Path, InvalidPathException}

@contract[RetryPolicy](
  r => Contracts.parseDuration(r.maxDelay) >= Contracts.parseNonNegativeDuration(r.delay),
  "retry.maxDelay must be at least retry.delay"
)
case class RetryPolicy(
    @min(0) @max(100) maxRetries: Int = 3,
    @nonNegativeDuration delay: String = "1s",
    @minDouble(1.0) backoff: Double = 2,
    @duration maxDelay: String = "30s"
) derives JsonModel, Validator

case class ScheduleJob(
    @contract[String](Validation.isScheduleDuration, "must be a non-negative duration fitting in JS safe integer milliseconds")
    every: String,
    @contract[String](Validation.isAbsoluteScript, "script must be an absolute server-side JavaScript file path")
    script: String,
    @duration cpu: String = "1s",
    @duration timeout: String = "30s",
    retry: RetryPolicy = RetryPolicy(),
    @contract[Map[String, Double]](
      _.forall { case (k, v) => k.nonEmpty && v.isFinite && v >= 0d },
      "Resources must be an object of non-negative finite numbers with non-empty names"
    )
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean = true
) derives Validator

object ScheduleJob:
  private val derived = JsonModel.derived[ScheduleJob]
  given JsonModel[ScheduleJob] = new JsonModel[ScheduleJob]:
    val typeId = derived.typeId
    val schema = derived.schema
    val encoder = derived.encoder
    val decoder = Decoder.instance { cursor =>
      val allowed = Set("every", "script", "cpu", "timeout", "retry", "resource", "enabled")
      val unsupported = cursor.keys.toList.flatten.toSet -- allowed
      if unsupported.nonEmpty then
        Left(DecodingFailure(s"Unsupported schedule fields: ${unsupported.toList.sorted.mkString(", ")}; use script with an absolute server-side JavaScript file path", cursor.history))
      else derived.decoder(cursor)
    }

@contract[ScheduleConfig](
  _.jobs.keys.forall(Validation.isValidName),
  "Job name must be non-blank, without NUL bytes, and at most 200 characters"
)
case class ScheduleConfig(
    jobs: Map[String, ScheduleJob]
) derives JsonModel, Validator

object ScheduleConfig:
  val empty: ScheduleConfig = ScheduleConfig(Map.empty)

case class JobState(
    lastRunAt: Option[String] = None,
    lastExitCode: Option[Int] = None,
    lastTaskId: Option[String] = None,
    lastTaskState: Option[String] = None,
    lastFinishedAt: Option[String] = None,
    lastError: Option[TaskError] = None,
    attempt: Int = 0,
    nextRetryAt: Option[String] = None,
    inFlight: Boolean = false,
    definitionHash: Option[String] = None
) derives JsonModel

case class ScheduleEntry(
    name: String,
    every: String,
    script: String,
    cpu: String,
    timeout: String,
    retry: RetryPolicy,
    resource: Map[String, Double],
    enabled: Boolean,
    lastRunAt: Option[String],
    lastExitCode: Option[Int],
    lastTaskId: Option[String],
    lastTaskState: Option[String],
    lastFinishedAt: Option[String],
    lastError: Option[TaskError],
    attempt: Int,
    nextRetryAt: Option[String],
    nextRunAt: Option[String],
    status: String
) derives JsonModel

case class InvalidSchedule(message: String) extends RuntimeException(message)
case class MissingJob(name: String) extends RuntimeException(s"No schedule job named $name")

object Validation:
  private val maxJsSafeMillis = 9007199254740991L

  def isValidName(value: String): Boolean =
    value != null && value.trim.nonEmpty && !value.contains('\u0000') && value.codePointCount(0, value.length) <= 200

  def isAbsoluteScript(value: String): Boolean =
    try value != null && value.trim.nonEmpty && !value.contains('\u0000') && Path.of(value).isAbsolute
    catch case _: InvalidPathException => false

  def isScheduleDuration(value: String): Boolean =
    Contracts.isNonNegativeDuration(value) && Contracts.parseNonNegativeDuration(value).toMillis <= maxJsSafeMillis

  def name(value: String): Unit =
    if !isValidName(value) then
      throw InvalidSchedule("Job name must be non-blank, without NUL bytes, and at most 200 characters")

  def durationMs(value: String): Long =
    if !isScheduleDuration(value) then
      throw InvalidSchedule(s"Invalid duration: $value (expected an integer followed by ms, s, m, h or d)")
    Contracts.parseNonNegativeDuration(value).toMillis

  def config(value: ScheduleConfig): Unit =
    Validator[ScheduleConfig].validateMessage(value).left.foreach(msg => throw InvalidSchedule(msg))

  def nextRun(everyMs: Long, firstRunAt: Option[Instant], state: JobState): Option[Instant] =
    state.nextRetryAt.map(Instant.parse)
      .orElse(state.lastRunAt.map(value => Instant.parse(value).plusMillis(everyMs)))
      .orElse(firstRunAt)

  def nextRun(job: ScheduleJob, state: JobState): Option[Instant] =
    nextRun(durationMs(job.every), None, state)

  /** afterAttempt=1 schedules the first retry; cap before conversion to avoid exponential overflow. */
  def retryDelayMs(policy: RetryPolicy, afterAttempt: Int): Long =
    val initial = durationMs(policy.delay)
    if initial == 0 then 0L
    else math.min(durationMs(policy.maxDelay).toDouble, initial.toDouble * math.pow(policy.backoff, math.max(0, afterAttempt - 1))).toLong
