package groot.core.graaljs

import framework.model.JsonModel
import framework.validation.*
import groot.core.config.ConfigSection
import io.circe.Json
import java.nio.charset.StandardCharsets.UTF_8

@contract[GraalJsConfig](
  c => BigInt(c.engineBytes) + BigInt(c.maxConcurrent) * BigInt(c.taskBytes) <= BigInt(Long.MaxValue),
  "engineBytes + maxConcurrent * taskBytes must not overflow 64-bit integer bytes"
)
final case class GraalJsConfig(
    @positive engineBytes: Long = 64L * 1024 * 1024,
    @positive maxConcurrent: Int = 16,
    @positive taskBytes: Long = 4L * 1024 * 1024,
    @positive maxQueued: Int = 1024,
    @contract[Map[String, Double]](
      _.forall { case (k, v) => k.nonEmpty && v.isFinite && v >= 0d },
      "must contain non-empty names and non-negative finite capacities"
    )
    resources: Map[String, Double] = Map.empty
) derives JsonModel, Validator:
  def isolateBytes: Long = engineBytes + maxConcurrent.toLong * taskBytes

object GraalJsConfig:
  val Section: ConfigSection[GraalJsConfig] = ConfigSection("graaljs", GraalJsConfig())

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
    error: Option[TaskError],
    resource: Map[String, Double],
    hasResult: Boolean
) derives JsonModel:
  def terminal: Boolean = !GraalTask.activeStates.contains(state)

object GraalTask:
  val activeStates = Set("queued", "running", "cancelling")

case class GraalTaskResult(
    id: String,
    state: String,
    hasResult: Boolean,
    result: Option[Json] = None,
    cpuTimeMs: Option[Double] = None,
    runTimeMs: Option[Double] = None,
    elapsedTimeMs: Double = 0d,
    error: Option[TaskError] = None
) derives JsonModel

private[graaljs] object Limits:
  val maxSourceBytes = 1024 * 1024
  val maxResultBytes = 1024 * 1024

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

  def resources(values: Map[String, Double]): Unit =
    if values.exists { case (key, value) => key.isEmpty || !value.isFinite || value < 0d } then
      throw InvalidGraalTask("Resources must be non-negative finite numbers with non-empty names")

  def resourcesAgainstPool(requested: Map[String, Double], pool: Map[String, Double], owner: Option[String] = None): Unit =
    resources(requested)
    val prefix = owner.fold("")(name => s"$name ")
    requested.foreach { case (name, amount) =>
      if !pool.contains(name) then
        throw InvalidGraalTask(s"${prefix}resource $name is not configured")
      if amount > pool(name) then
        throw InvalidGraalTask(s"${prefix}resource $name exceeds configured total")
    }

  def parseResourcePairs(entries: List[String]): Map[String, Double] =
    val builder = Map.newBuilder[String, Double]
    val seen = scala.collection.mutable.Set.empty[String]
    entries.foreach { raw =>
      val eqIdx = raw.indexOf('=')
      if eqIdx <= 0 || eqIdx == raw.length - 1 then
        throw InvalidGraalTask(s"Invalid resource claim '$raw': expected name=amount")
      val key = raw.substring(0, eqIdx).trim
      val valueText = raw.substring(eqIdx + 1).trim
      if key.isEmpty then throw InvalidGraalTask(s"Invalid resource claim '$raw': empty resource name")
      if !seen.add(key) then throw InvalidGraalTask(s"Duplicate resource claim '$key'")
      val amount =
        try valueText.toDouble
        catch case _: NumberFormatException => throw InvalidGraalTask(s"Invalid resource amount in '$raw'")
      if !amount.isFinite || amount < 0d then
        throw InvalidGraalTask(s"Resource '$key' amount must be a non-negative finite number")
      builder += key -> amount
    }
    builder.result()
