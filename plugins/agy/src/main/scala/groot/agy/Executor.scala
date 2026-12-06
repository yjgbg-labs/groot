package groot.agy

import io.circe.Json

final case class ExecutionResult(
    taskId: String,
    state: String,
    hasResult: Boolean,
    output: String,
    isError: Boolean,
    errorCode: Option[String],
    errorMessage: Option[String],
    cpuTimeMs: Option[Double],
    elapsedTimeMs: Option[Double]
)

object Executor:
  val defaultTimeout = "30s"
  val defaultCpu = "5s"
  val maxOutputChars = 65536
  private val durationPattern = "^\\d+(ms|s|m|h|d)$".r

  def normalizeDuration(name: String, value: Option[String], defaultValue: String): String =
    val text = value.map(_.trim).filter(_.nonEmpty).getOrElse(defaultValue)
    require(durationPattern.matches(text), s"$name must be a positive integer followed by ms, s, m, h or d (e.g. 30s)")
    text

  def formatJsonValue(value: Json, maxChars: Int = maxOutputChars): String =
    val raw = value.asString.getOrElse(value.noSpaces)
    if raw.length <= maxChars then raw
    else raw.take(maxChars) + s"\n...[result truncated at $maxChars chars]"

  def formatResult(result: ExecutionResult): String =
    if result.isError then
      val code = result.errorCode.getOrElse(result.state)
      val msg = result.errorMessage.getOrElse(s"Task ended in state ${result.state}")
      s"[error] $code: $msg"
    else if result.hasResult then
      result.output
    else
      "(completed with no return value)"

final class Executor(transport: HttpTransport, defaultCpu: String = Executor.defaultCpu, maxOutputChars: Int = Executor.maxOutputChars):
  def run(
      script: String,
      timeout: Option[String] = None,
      cpu: Option[String] = None,
      context: Option[Json] = None,
      onTaskStarted: String => Unit = _ => ()
  ): ExecutionResult =
    require(script.trim.nonEmpty, "code must not be blank")
    val effectiveTimeout = Executor.normalizeDuration("timeout", timeout, Executor.defaultTimeout)
    val effectiveCpu = Executor.normalizeDuration("cpu", cpu, defaultCpu)
    val sessionId = context.flatMap(Catalog.field(_, "conversationId")).flatMap(_.asString).map(_.trim).filter(_.nonEmpty)
    val cwd = context.flatMap(Catalog.field(_, "cwd")).flatMap(_.asString).map(_.trim).filter(_.nonEmpty)
    val submitQuery = Vector("cpu" -> effectiveCpu, "timeout" -> effectiveTimeout) ++
      sessionId.map("sessionId" -> _) ++
      cwd.map("cwd" -> _)

    val startResp = transport.send(HttpRequest(
      method = "POST",
      path = "/graaljs/submit",
      query = submitQuery,
      headers = Vector("Content-Type" -> "text/plain", "Accept" -> "application/json"),
      body = Some(script)
    ))
    if !startResp.isSuccess then
      throw new RuntimeException(s"graaljs.submit failed (HTTP ${startResp.status}): ${startResp.body}")

    val startedTask = Catalog.parse(startResp.body)
    val taskId = Catalog.text(startedTask, "id")
    onTaskStarted(taskId)

    val resultResp = transport.send(HttpRequest(
      method = "GET",
      path = "/graaljs/result",
      query = Vector("id" -> taskId, "wait" -> "true"),
      headers = Vector("Accept" -> "application/json")
    ))
    if !resultResp.isSuccess then
      throw new RuntimeException(s"graaljs.result failed (HTTP ${resultResp.status}): ${resultResp.body}")

    val payload = Catalog.parse(resultResp.body)
    val state = Catalog.text(payload, "state")
    val hasResult = Catalog.field(payload, "hasResult").flatMap(_.asBoolean).getOrElse(false)
    val rawResult = if hasResult then Catalog.field(payload, "result") else None
    val errorObj = Catalog.field(payload, "error").flatMap(_.asObject)
    val errorCode = errorObj.flatMap(_("code")).flatMap(_.asString)
    val errorMessage = errorObj.flatMap(_("message")).flatMap(_.asString)
    val cpuMs = Catalog.field(payload, "cpuTimeMs").flatMap(_.asNumber).map(_.toDouble)
    val elapsedMs = Catalog.field(payload, "elapsedTimeMs").flatMap(_.asNumber).map(_.toDouble)

    val formattedOutput = rawResult.fold("")(v => Executor.formatJsonValue(v, maxOutputChars))

    ExecutionResult(
      taskId = taskId,
      state = state,
      hasResult = hasResult,
      output = formattedOutput,
      isError = state != "succeeded",
      errorCode = errorCode,
      errorMessage = errorMessage,
      cpuTimeMs = cpuMs,
      elapsedTimeMs = elapsedMs
    )

  def cancel(taskId: String): Unit =
    scala.util.Try {
      transport.send(HttpRequest(
        method = "POST",
        path = "/graaljs/cancel",
        query = Vector("id" -> taskId),
        headers = Vector("Accept" -> "application/json")
      ))
    }
    ()
