package groot.autobot

import framework.validation.Contracts
import io.circe.Json
import io.circe.parser.parse
import java.io.{ByteArrayOutputStream, IOException}
import java.net.{ConnectException, URI}
import java.net.http.{HttpClient, HttpRequest, HttpResponse, HttpTimeoutException}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.{Duration as JDuration, Instant}
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Using

private[autobot] final case class LiveDaemon(
    pid: Long,
    httpPort: Int,
    csrfToken: String,
    modifiedMillis: Long
):
  def toPublic: AutobotDaemonInfo =
    AutobotDaemonInfo(
      pid = pid,
      httpPort = httpPort,
      modifiedAt = Instant.ofEpochMilli(modifiedMillis).toString
    )

private[autobot] final class AutobotClient(
    httpClient: HttpClient,
    isProcessAlive: Long => Boolean = AutobotClient.defaultIsProcessAlive
):
  def discoverDaemons(daemonDir: Path): Vector[LiveDaemon] =
    if !Files.isDirectory(daemonDir) then Vector.empty
    else
      val files =
        try
          Using.resource(Files.list(daemonDir)) { stream =>
            stream.iterator().asScala.toVector.filter { p =>
              val name = p.getFileName.toString
              Files.isRegularFile(p) && name.startsWith("ls_") && name.endsWith(".json")
            }
          }
        catch case _: IOException => Vector.empty

      files.flatMap { file =>
        scala.util.Try {
          val mtime = Files.getLastModifiedTime(file).toMillis
          val raw = Files.readString(file, UTF_8)
          parse(raw).toOption.flatMap { json =>
            val c = json.hcursor
            val pid = c.get[Long]("pid").toOption.getOrElse(0L)
            val alive = pid <= 0L || isProcessAlive(pid)
            val portOpt = c.get[Int]("httpPort").toOption.filter(p => p > 0 && p <= 65535)
            val tokenOpt = c.get[String]("csrfToken").toOption.map(_.trim).filter(_.nonEmpty)
            for
              port <- portOpt if alive
              token <- tokenOpt
            yield LiveDaemon(pid = pid, httpPort = port, csrfToken = token, modifiedMillis = mtime)
          }
        }.toOption.flatten
      }.sortBy(d => -d.modifiedMillis)

  def requireDaemons(daemonDir: Path): Vector[LiveDaemon] =
    val found = discoverDaemons(daemonDir)
    if found.isEmpty then
      throw AutobotFailure(
        "autobot_offline",
        s"No running Antigravity language_server daemon found in $daemonDir"
      )
    found

  def callConversationRpc(
      cfg: AutobotConfig,
      daemonDir: Path,
      method: String,
      payload: Json
  ): Json =
    val daemons = requireDaemons(daemonDir)
    val timeout = AutobotClient.toJavaDuration(cfg.timeout)
    val bodyBytes = payload.noSpaces.getBytes(UTF_8)
    var bestError: Option[AutobotFailure] = None
    var result: Option[Json] = None
    val iter = daemons.iterator

    while iter.hasNext && result.isEmpty do
      val daemon = iter.next()
      val url = s"http://127.0.0.1:${daemon.httpPort}/product.v1.ConversationService/$method"
      val req = HttpRequest
        .newBuilder(URI.create(url))
        .version(HttpClient.Version.HTTP_1_1)
        .timeout(timeout)
        .header("Content-Type", "application/json")
        .header("Accept", "application/json")
        .header("Connect-Protocol-Version", "1")
        .header("x-antigravity-csrf-token", daemon.csrfToken)
        .header("x-codeium-csrf-token", daemon.csrfToken)
        .POST(HttpRequest.BodyPublishers.ofByteArray(bodyBytes))
        .build()

      try
        val resp = httpClient.send(req, HttpResponse.BodyHandlers.ofByteArray())
        val bytes = resp.body()
        if bytes.length > cfg.maxResponseBytes then
          throw AutobotFailure(
            "autobot_limit",
            s"Antigravity $method response (${bytes.length} bytes) exceeds maxResponseBytes (${cfg.maxResponseBytes})"
          )
        val status = resp.statusCode()
        val text = new String(bytes, UTF_8)
        if status >= 200 && status < 300 then
          val parsed = if text.trim.isEmpty then Json.obj() else parse(text).getOrElse(
            throw AutobotFailure("autobot_upstream", s"Malformed JSON from Antigravity $method")
          )
          result = Some(parsed)
        else
          val failure = AutobotClient.classifyError(method, status, text)
          // Fail over to older live daemons when a specific conversation ID isn't owned by the newest daemon
          if failure.code == "autobot_not_found" then
            bestError = Some(bestError.getOrElse(failure))
          else
            throw failure
      catch
        case e: AutobotFailure =>
          throw e
        case _: ConnectException =>
          if bestError.isEmpty then
            bestError = Some(AutobotFailure("autobot_offline", s"Antigravity daemon unreachable on port ${daemon.httpPort}"))
        case _: HttpTimeoutException =>
          throw AutobotFailure("autobot_timeout", s"Antigravity $method timed out after ${timeout.toMillis}ms")
        case err: IOException =>
          if bestError.isEmpty then
            bestError = Some(AutobotFailure("autobot_offline", s"Antigravity transport error: ${Option(err.getMessage).getOrElse(err.toString)}"))

    result.getOrElse {
      throw bestError.getOrElse(AutobotFailure("autobot_offline", "No reachable Antigravity daemon"))
    }

  def sendAgentMessage(
      cfg: AutobotConfig,
      daemonDir: Path,
      conversationId: String,
      message: String,
      title: Option[String]
  ): Int =
    val daemons = requireDaemons(daemonDir)
    val timeout = AutobotClient.toJavaDuration(cfg.timeout)
    val protoBytes = AutobotClient.encodeSendAgentMessageProto(conversationId, message, title)
    var bestError: Option[AutobotFailure] = None
    var deliveredPort: Option[Int] = None
    val iter = daemons.iterator

    while iter.hasNext && deliveredPort.isEmpty do
      val daemon = iter.next()
      val url = s"http://127.0.0.1:${daemon.httpPort}/exa.language_server_pb.LanguageServerService/SendAgentMessage"
      val req = HttpRequest
        .newBuilder(URI.create(url))
        .version(HttpClient.Version.HTTP_1_1)
        .timeout(timeout)
        .header("Content-Type", "application/proto")
        .header("Connect-Protocol-Version", "1")
        .header("x-codeium-csrf-token", daemon.csrfToken)
        .header("x-antigravity-csrf-token", daemon.csrfToken)
        .POST(HttpRequest.BodyPublishers.ofByteArray(protoBytes))
        .build()

      try
        val resp = httpClient.send(req, HttpResponse.BodyHandlers.ofByteArray())
        val status = resp.statusCode()
        if status >= 200 && status < 300 then
          deliveredPort = Some(daemon.httpPort)
        else
          val text = new String(resp.body(), UTF_8)
          val failure = AutobotClient.classifyError("SendAgentMessage", status, text)
          if failure.code == "autobot_not_found" then
            bestError = Some(bestError.getOrElse(failure))
          else
            throw failure
      catch
        case e: AutobotFailure =>
          throw e
        case _: ConnectException =>
          if bestError.isEmpty then
            bestError = Some(AutobotFailure("autobot_offline", s"Antigravity daemon unreachable on port ${daemon.httpPort}"))
        case _: HttpTimeoutException =>
          throw AutobotFailure("autobot_timeout", s"Antigravity SendAgentMessage timed out after ${timeout.toMillis}ms")
        case err: IOException =>
          if bestError.isEmpty then
            bestError = Some(AutobotFailure("autobot_offline", s"Antigravity transport error: ${Option(err.getMessage).getOrElse(err.toString)}"))

    deliveredPort.getOrElse {
      throw bestError.getOrElse(AutobotFailure("autobot_offline", "No reachable Antigravity daemon"))
    }

private[autobot] object AutobotClient:
  def defaultIsProcessAlive(pid: Long): Boolean =
    pid <= 0L || ProcessHandle.of(pid).toScala.exists(_.isAlive)

  def toJavaDuration(raw: String): JDuration =
    JDuration.ofMillis(math.max(1L, Contracts.parseDuration(raw).toMillis))

  def classifyError(method: String, status: Int, bodyText: String): AutobotFailure =
    val parsed = parse(bodyText).toOption
    val connectCode = parsed.flatMap(_.hcursor.get[String]("code").toOption).map(_.trim.toLowerCase).getOrElse("")
    val connectMsg = parsed
      .flatMap(_.hcursor.get[String]("message").toOption)
      .map(_.trim)
      .filter(_.nonEmpty)
      .getOrElse(bodyText.trim.take(300))
    val detail = if connectMsg.nonEmpty then connectMsg else s"HTTP $status"

    if status == 404 || connectCode == "not_found" then
      AutobotFailure("autobot_not_found", s"$method target not found: $detail")
    else if status == 400 || connectCode == "invalid_argument" then
      AutobotFailure("invalid_autobot", s"Invalid $method request: $detail")
    else if status == 401 || status == 403 || connectCode == "unauthenticated" || connectCode == "permission_denied" then
      AutobotFailure("autobot_upstream", s"Antigravity daemon rejected $method ($detail)")
    else if status == 413 || connectCode == "resource_exhausted" then
      AutobotFailure("autobot_limit", s"Antigravity $method limit exceeded: $detail")
    else if status == 504 || connectCode == "deadline_exceeded" then
      AutobotFailure("autobot_timeout", s"Antigravity $method timed out: $detail")
    else
      AutobotFailure("autobot_upstream", s"Antigravity $method failed (HTTP $status): $detail")

  def encodeSendAgentMessageProto(
      conversationId: String,
      message: String,
      title: Option[String] = None
  ): Array[Byte] =
    val out = new ByteArrayOutputStream()
    writeLengthDelimited(out, fieldNumber = 1, message.getBytes(UTF_8))
    writeLengthDelimited(out, fieldNumber = 2, conversationId.getBytes(UTF_8))
    title.map(_.trim).filter(_.nonEmpty).foreach { t =>
      writeLengthDelimited(out, fieldNumber = 5, t.getBytes(UTF_8))
    }
    out.toByteArray

  private def writeLengthDelimited(out: ByteArrayOutputStream, fieldNumber: Int, bytes: Array[Byte]): Unit =
    writeVarint(out, (fieldNumber << 3) | 2)
    writeVarint(out, bytes.length)
    out.write(bytes)

  private def writeVarint(out: ByteArrayOutputStream, value: Int): Unit =
    var v = value
    while (v & ~0x7f) != 0 do
      out.write((v & 0x7f) | 0x80)
      v >>>= 7
    out.write(v)
