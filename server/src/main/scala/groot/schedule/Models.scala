package groot.schedule

import io.circe.{Decoder, DecodingFailure}
import framework.model.JsonModel
import framework.validation.*
import groot.core.graaljs.{TaskError, InvalidGraalTask, Validation as GraalValidation}
import java.time.Instant
import java.nio.file.{Path, InvalidPathException}

case class RetryPolicy(
    @min(0) @max(100) maxRetries: Int = 3,
    @duration delay: String = "1s",
    @minDouble(1.0) backoff: Double = 2,
    @duration maxDelay: String = "30s"
) derives JsonModel, Validator

case class ScheduleJob(
    every: String,
    script: String,
    cpu: String = "1s",
    timeout: String = "30s",
    retry: RetryPolicy = RetryPolicy(),
    resource: Map[String, Double] = Map.empty,
    enabled: Boolean = true
)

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

case class ScheduleConfig(
    jobs: Map[String, ScheduleJob]
) derives JsonModel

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
  private val duration = "^(\\d+)(ms|s|m|h|d)$".r
  private val units = Map("ms" -> 1L, "s" -> 1000L, "m" -> 60000L, "h" -> 3600000L, "d" -> 86400000L)

  def durationMs(value: String): Long = value match
    case duration(amount, unit) =>
      val millis = BigInt(amount) * units(unit)
      if millis > BigInt("9007199254740991") then throw InvalidSchedule(s"Duration is too large: $value")
      millis.toLong
    case _ => throw InvalidSchedule(s"Invalid duration: $value (expected an integer followed by ms, s, m, h or d)")

  def name(value: String): Unit =
    if value.trim.isEmpty || value.contains('\u0000') || value.codePointCount(0, value.length) > 200 then
      throw InvalidSchedule("Job name must be non-blank, without NUL bytes, and at most 200 characters")

  def resources(values: Map[String, Double]): Unit =
    if values.exists { case (key, value) => key.isEmpty || !value.isFinite || value < 0 } then
      throw InvalidSchedule("Resources must be an object of non-negative finite numbers with non-empty names")

  def script(value: String): Unit =
    try
      if value.trim.isEmpty || !Path.of(value).isAbsolute then
        throw InvalidSchedule("script must be an absolute server-side JavaScript file path")
    catch case error: InvalidPathException => throw InvalidSchedule(s"Invalid script path: ${error.getMessage}")

  def config(value: ScheduleConfig): Unit =
    value.jobs.foreach { case (key, job) =>
      name(key)
      durationMs(job.every)
      try
        script(job.script)
        GraalValidation.durationMs("cpu", job.cpu)
        GraalValidation.durationMs("timeout", job.timeout)
      catch case error: InvalidGraalTask => throw InvalidSchedule(error.getMessage)
      val retry = job.retry
      if retry.maxRetries < 0 || retry.maxRetries > 100 then throw InvalidSchedule("retry.maxRetries must be between 0 and 100")
      val delay = durationMs(retry.delay)
      if durationMs(retry.maxDelay) < delay then throw InvalidSchedule("retry.maxDelay must be at least retry.delay")
      if !retry.backoff.isFinite || retry.backoff < 1 then throw InvalidSchedule("retry.backoff must be finite and at least 1")
      resources(job.resource)
    }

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
