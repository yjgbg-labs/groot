package groot.graaljs

import framework.model.JsonModel
import framework.validation.*
import java.nio.charset.StandardCharsets.UTF_8

@contract[GraalJsConfig](
  c => BigInt(c.engineBytes) + BigInt(c.maxConcurrent) * BigInt(c.taskBytes) <= BigInt(Long.MaxValue),
  "engineBytes + maxConcurrent * taskBytes must not overflow 64-bit integer bytes"
)
final case class GraalJsConfig(
    @positive engineBytes: Long = Limits.engineBytes,
    @positive maxConcurrent: Int = Limits.maxConcurrent,
    @positive taskBytes: Long = Limits.taskBytes,
    @positive maxQueued: Int = Limits.maxQueued,
    @positive maxLogBytes: Long = Limits.maxLogBytes
) derives JsonModel, Validator:
  def isolateBytes: Long = engineBytes + maxConcurrent.toLong * taskBytes

case class TaskError(code: String, message: String) derives JsonModel

case class GraalTask(
    id: String,
    state: String,
    cpuLimitMs: Long,
    timeoutMs: Long,
    memoryLimitBytes: Long,
    createdAt: String,
    startedAt: Option[String],
    finishedAt: Option[String],
    cpuTimeMs: Option[Double],
    elapsedTimeMs: Double,
    runTimeMs: Option[Double],
    logPath: String,
    error: Option[TaskError]
) derives JsonModel:
  def terminal: Boolean = !GraalTask.activeStates.contains(state)

object GraalTask:
  val activeStates = Set("queued", "running", "cancelling")

private[graaljs] object Limits:
  val engineBytes: Long = 64L * 1024 * 1024
  val maxConcurrent: Int = 16
  val taskBytes: Long = 4L * 1024 * 1024
  val maxQueued = 1024
  val maxSourceBytes = 1024 * 1024
  val maxLogBytes = 8L * 1024 * 1024

case class InvalidGraalTask(message: String) extends RuntimeException(message)
case class MissingGraalTask(id: String) extends RuntimeException(s"No GraalJS task named $id")
case class GraalQueueFull() extends RuntimeException("GraalJS queue is full")
case class GraalStopping() extends RuntimeException("GraalJS is stopping")

private[groot] object Validation:
  private val duration = "^(\\d+)(ms|s|m|h|d)$".r
  private val units = Map("ms" -> 1L, "s" -> 1000L, "m" -> 60000L, "h" -> 3600000L, "d" -> 86400000L)

  def durationMs(name: String, text: String): Long = text match
    case duration(value, unit) =>
      val millis = BigInt(value) * units(unit)
      if millis <= 0 || millis > Long.MaxValue / 1000000L then
        throw InvalidGraalTask(s"$name must be positive and fit in a nanosecond duration")
      millis.toLong
    case _ => throw InvalidGraalTask(s"$name must be an integer followed by ms, s, m, h or d")

  def source(code: String): Unit =
    if code.trim.isEmpty then throw InvalidGraalTask("JavaScript source must not be blank")
    if code.getBytes(UTF_8).length > Limits.maxSourceBytes then throw InvalidGraalTask("JavaScript source exceeds 1 MiB")
