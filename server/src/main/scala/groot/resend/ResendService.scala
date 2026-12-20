package groot.resend

import cats.effect.{IO, Resource}
import framework.validation.Contracts
import io.circe.Json
import io.circe.parser.parse
import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse, HttpTimeoutException}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration as JDuration
import scala.util.control.NonFatal

final class ResendService private (
    http: HttpClient,
    config: IO[ResendConfig]
):
  def send(req: ResendSendRequest): IO[ResendSendReceipt] =
    for
      cfg <- config
      to = req.to.map(_.trim).filter(_.nonEmpty)
      _ <- IO.raiseWhen(to.isEmpty)(ResendFailure("invalid_resend", "to must contain at least one recipient", 400))
      from = req.from.map(_.trim).filter(_.nonEmpty).orElse(Option(cfg.defaultFrom.trim).filter(_.nonEmpty))
      sender <- IO.fromOption(from)(ResendFailure("invalid_resend", "from is required when resend.defaultFrom is not configured", 400))
      _ <- IO.raiseWhen(req.text.forall(_.isEmpty) && req.html.forall(_.isEmpty))(
        ResendFailure("invalid_resend", "At least one of text or html must be provided", 400)
      )
      fields = List(
        "from" -> Json.fromString(sender),
        "to" -> Json.arr(to.map(Json.fromString)*),
        "subject" -> Json.fromString(req.subject.trim)
      ) ++
        req.text.filter(_.nonEmpty).map("text" -> Json.fromString(_)) ++
        req.html.filter(_.nonEmpty).map("html" -> Json.fromString(_)) ++
        req.cc.map(_.map(_.trim).filter(_.nonEmpty)).filter(_.nonEmpty).map(v => "cc" -> Json.arr(v.map(Json.fromString)*)) ++
        req.bcc.map(_.map(_.trim).filter(_.nonEmpty)).filter(_.nonEmpty).map(v => "bcc" -> Json.arr(v.map(Json.fromString)*)) ++
        req.replyTo.map(_.map(_.trim).filter(_.nonEmpty)).filter(_.nonEmpty).map(v => "reply_to" -> Json.arr(v.map(Json.fromString)*)) ++
        req.headers.filter(_.nonEmpty).map(m => "headers" -> Json.obj(m.map { case (k, v) => k -> Json.fromString(v) }.toSeq*))
      res <- execute(cfg, "POST", "/emails", Map.empty, Some(Json.obj(fields*)))
      id <- IO.fromOption(res.body.hcursor.get[String]("id").toOption)(
        ResendFailure("resend_upstream", s"Resend response missing email id: ${res.body.noSpaces}", 502)
      )
    yield ResendSendReceipt(id)

  def listEmails(limit: Option[Int] = None): IO[Json] =
    config.flatMap(cfg => execute(cfg, "GET", "/emails", limitQuery(limit), None).map(_.body))

  def getEmail(id: String): IO[Json] =
    for
      clean <- IO(requireId("id", id))
      cfg <- config
      res <- execute(cfg, "GET", s"/emails/${enc(clean)}", Map.empty, None)
    yield res.body

  def listReceived(limit: Option[Int] = None): IO[Json] =
    config.flatMap(cfg => execute(cfg, "GET", "/emails/receiving", limitQuery(limit), None).map(_.body))

  def getReceived(id: String): IO[Json] =
    for
      clean <- IO(requireId("id", id))
      cfg <- config
      res <- execute(cfg, "GET", s"/emails/receiving/${enc(clean)}", Map.empty, None)
    yield res.body

  def getReceivedAttachment(emailId: String, attachmentId: String): IO[Json] =
    for
      cleanEmail <- IO(requireId("emailId", emailId))
      cleanAtt <- IO(requireId("attachmentId", attachmentId))
      cfg <- config
      res <- execute(cfg, "GET", s"/emails/receiving/${enc(cleanEmail)}/attachments/${enc(cleanAtt)}", Map.empty, None)
    yield res.body

  def api(req: ResendApiRequest): IO[ResendApiResponse] =
    for
      cfg <- config
      method = req.method.trim.toUpperCase(java.util.Locale.ROOT)
      _ <- IO.raiseUnless(ResendService.allowedMethods.contains(method))(
        ResendFailure("invalid_resend", s"Unsupported HTTP method '$method'", 400)
      )
      cleanPath =
        val p = req.path.trim
        if p.startsWith("/") then p else s"/$p"
      res <- execute(cfg, method, cleanPath, req.query, req.body)
    yield res

  private def execute(
      cfg: ResendConfig,
      method: String,
      path: String,
      query: Map[String, String],
      body: Option[Json]
  ): IO[ResendApiResponse] =
    val key = cfg.apiKey.trim
    if key.isEmpty then
      IO.raiseError(ResendFailure("resend_unconfigured", "resend.apiKey is not configured in application.conf", 400))
    else
      val base = cfg.apiBase.trim.stripSuffix("/")
      val qs =
        if query.isEmpty then ""
        else "?" + query.toList.sortBy(_._1).map { case (k, v) => s"${enc(k)}=${enc(v)}" }.mkString("&")
      val uri = URI.create(s"$base$path$qs")
      val timeout = JDuration.ofMillis(Contracts.parseDuration(cfg.timeout).toMillis.max(1000L))
      IO.blocking {
        val builder = HttpRequest.newBuilder(uri)
          .timeout(timeout)
          .header("Authorization", s"Bearer $key")
          .header("Accept", "application/json")
          .header("User-Agent", "groot-resend/1.0")
        val reqBuilder = body match
          case Some(json) =>
            builder
              .header("Content-Type", "application/json")
              .method(method, HttpRequest.BodyPublishers.ofString(json.noSpaces, UTF_8))
          case None =>
            builder.method(method, HttpRequest.BodyPublishers.noBody())
        val resp = http.send(reqBuilder.build(), HttpResponse.BodyHandlers.ofString(UTF_8))
        val rawBody = Option(resp.body()).getOrElse("")
        val parsed = if rawBody.trim.isEmpty then Json.obj() else parse(rawBody).getOrElse(Json.fromString(rawBody))
        val status = resp.statusCode()
        if status >= 200 && status < 300 then ResendApiResponse(status, parsed)
        else
          val msg = parsed.hcursor.get[String]("message").toOption.getOrElse(rawBody.take(512))
          val errCode =
            if status == 401 || status == 403 then "resend_auth"
            else if status == 404 then "resend_not_found"
            else if status == 429 then "resend_rate_limited"
            else if status >= 400 && status < 500 then "invalid_resend"
            else "resend_upstream"
          throw ResendFailure(errCode, s"Resend HTTP $status: $msg", status)
      }.adaptError {
        case e: ResendFailure => e
        case e: HttpTimeoutException =>
          ResendFailure("resend_timeout", s"Resend request timed out after ${cfg.timeout}: ${e.getMessage}", 504)
        case NonFatal(e) =>
          ResendFailure("resend_upstream", s"Resend request failed: ${Option(e.getMessage).getOrElse(e.toString)}", 502)
      }

  private def limitQuery(limit: Option[Int]): Map[String, String] =
    limit.map(n => "limit" -> n.toString).toMap

  private def requireId(field: String, raw: String): String =
    val clean = raw.trim
    if clean.isEmpty || clean.contains('/') || clean.contains("..") then
      throw ResendFailure("invalid_resend", s"Invalid $field '$raw'", 400)
    clean

  private def enc(s: String): String = URLEncoder.encode(s, UTF_8)

object ResendService:
  private val allowedMethods = Set("GET", "POST", "PUT", "PATCH", "DELETE")

  def resource(http: HttpClient, config: IO[ResendConfig]): Resource[IO, ResendService] =
    Resource.pure(new ResendService(http, config))
