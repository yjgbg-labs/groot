package groot.cloudflare

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import framework.validation.Contracts
import io.circe.Json
import io.circe.parser.parse as parseJson
import java.io.{ByteArrayOutputStream, InputStream}
import java.net.{InetSocketAddress, ProxySelector, URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse, HttpTimeoutException}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration as JDuration
import java.util.{Locale, UUID}
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.TimeoutException
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

final case class MultipartPart(
    name: String,
    filename: Option[String],
    contentType: String,
    bytes: Array[Byte]
)

final case class EnvelopeResult(
    status: Int,
    headers: Map[String, String],
    result: Json,
    resultInfo: Option[Json],
    envelope: Json
)

final class CloudflareClient private (
    config: IO[CloudflareConfig],
    cachedClient: AtomicReference[(String, HttpClient)]
):
  import CloudflareClient.*

  private def clientFor(proxyUrl: String): IO[HttpClient] = IO {
    val normalized = proxyUrl.trim
    val fast = cachedClient.get()
    if fast != null && fast._1 == normalized then fast._2
    else
      cachedClient.synchronized {
        val current = cachedClient.get()
        if current != null && current._1 == normalized then current._2
        else
          val builder = HttpClient.newBuilder()
            .connectTimeout(JDuration.ofSeconds(15))
            .followRedirects(HttpClient.Redirect.NEVER)
          if normalized.nonEmpty then
            val uri = URI.create(normalized)
            val host = Option(uri.getHost).filter(_.nonEmpty).getOrElse(
              throw CloudflareFailure("invalid_cloudflare", s"Proxy URL has no host: $normalized")
            )
            val port =
              if uri.getPort > 0 then uri.getPort
              else if "https".equalsIgnoreCase(uri.getScheme) then 443
              else 80
            builder.proxy(ProxySelector.of(new InetSocketAddress(host, port)))
          val built = builder.build()
          val prev = cachedClient.getAndSet((normalized, built))
          if prev != null && (prev._2 ne built) then
            try prev._2.shutdown()
            catch case _: Throwable => ()
          built
      }
  }

  private[cloudflare] def shutdown: IO[Unit] = IO.blocking {
    cachedClient.synchronized {
      val prev = cachedClient.getAndSet(null)
      if prev != null then
        try prev._2.shutdownNow()
        catch case _: Throwable => ()
    }
  }

  def getJson(token: String, path: String, query: Map[String, String] = Map.empty): IO[Json] =
    request(token, "GET", path, query = query).map(_.result)

  def request(
      token: String,
      method: String,
      path: String,
      query: Map[String, String] = Map.empty,
      headers: Map[String, String] = Map.empty,
      jsonBody: Option[Json] = None,
      rawBody: Option[Array[Byte]] = None
  ): IO[EnvelopeResult] =
    val upper = Option(method).map(_.trim.toUpperCase(Locale.ROOT)).getOrElse("")
    if !allowedMethods(upper) then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", s"Unsupported HTTP method: '$method'"))
    else if (upper == "GET" || upper == "HEAD") && (jsonBody.nonEmpty || rawBody.nonEmpty) then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", s"$upper request cannot carry a request body"))
    else if jsonBody.nonEmpty && rawBody.nonEmpty then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", "Specify at most one of body or rawBody"))
    else
      validatePath(path) *> config.flatMap { cfg =>
        val cleanToken = sanitizeToken(token)
        val url = buildUrl(cfg.apiBase, path, query)
        val timeoutMs = Contracts.parseDuration(cfg.timeout).toMillis
        val payloadBytes = rawBody.orElse(jsonBody.map(_.noSpaces.getBytes(UTF_8)))
        val defaultContentType =
          if jsonBody.nonEmpty then Some("application/json; charset=utf-8")
          else if rawBody.nonEmpty then Some("text/plain; charset=utf-8")
          else None
        val makeReq = () => buildHttpRequest(url, upper, cleanToken, headers, payloadBytes, defaultContentType, timeoutMs)
        executeEnvelope(cfg, cleanToken, s"$upper $path", makeReq, timeoutMs, attempt = 0)
      }

  def requestMultipart(
      token: String,
      method: String,
      path: String,
      parts: Vector[MultipartPart],
      query: Map[String, String] = Map.empty,
      headers: Map[String, String] = Map.empty
  ): IO[EnvelopeResult] =
    val upper = Option(method).map(_.trim.toUpperCase(Locale.ROOT)).getOrElse("")
    if !Set("POST", "PUT", "PATCH")(upper) then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", s"Multipart upload requires POST/PUT/PATCH, got '$method'"))
    else
      validatePath(path) *> config.flatMap { cfg =>
        val cleanToken = sanitizeToken(token)
        val boundary = s"----grootCf${UUID.randomUUID().toString.replace("-", "")}"
        val encoded = encodeMultipart(boundary, parts)
        if encoded.length.toLong > cfg.maxUploadBytes.toLong + 65536L then
          IO.raiseError(
            CloudflareFailure(
              "cloudflare_limit",
              s"Multipart upload (${Contracts.formatBytes(encoded.length.toLong)}) exceeds maxUploadBytes (${Contracts.formatBytes(cfg.maxUploadBytes.toLong)})"
            )
          )
        else
          val url = buildUrl(cfg.apiBase, path, query)
          val timeoutMs = math.max(Contracts.parseDuration(cfg.timeout).toMillis, 60000L)
          val makeReq = () =>
            buildHttpRequest(
              url,
              upper,
              cleanToken,
              headers,
              Some(encoded),
              Some(s"multipart/form-data; boundary=$boundary"),
              timeoutMs
            )
          executeEnvelope(cfg, cleanToken, s"$upper $path", makeReq, timeoutMs, attempt = 0)
      }

  def paginate(
      token: String,
      path: String,
      query: Map[String, String] = Map.empty,
      headers: Map[String, String] = Map.empty,
      maxPages: Int = 10
  ): IO[EnvelopeResult] =
    val cap = math.max(1, math.min(maxPages, 50))
    def loop(page: Int, acc: Vector[Json], first: Option[EnvelopeResult]): IO[EnvelopeResult] =
      val pageQuery = query + ("page" -> page.toString) + ("per_page" -> query.getOrElse("per_page", "50"))
      request(token, "GET", path, query = pageQuery, headers = headers).flatMap { env =>
        env.result.asArray match
          case None =>
            if page == 1 then IO.pure(env)
            else IO.raiseError(CloudflareFailure("invalid_cloudflare", s"paginate=true expected JSON array result at $path"))
          case Some(items) =>
            val merged = acc ++ items
            val base = first.getOrElse(env)
            val totalPages = env.resultInfo.flatMap(_.hcursor.get[Int]("total_pages").toOption).getOrElse(1)
            if page < cap && page < totalPages && items.nonEmpty then loop(page + 1, merged, Some(base))
            else
              val finalJson = Json.fromValues(merged)
              IO.pure(
                base.copy(
                  result = finalJson,
                  resultInfo = env.resultInfo,
                  envelope = base.envelope.mapObject(_.add("result", finalJson))
                )
              )
      }
    loop(1, Vector.empty, None)

  def graphql(token: String, queryText: String, variables: Map[String, Json] = Map.empty): IO[Json] =
    if Option(queryText).forall(_.trim.isEmpty) then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", "GraphQL query must not be blank"))
    else
      val payload = Json.obj(
        "query" -> Json.fromString(queryText),
        "variables" -> Json.fromFields(variables)
      )
      request(token, "POST", "/graphql", jsonBody = Some(payload)).flatMap { env =>
        val raw = env.envelope
        val errs = raw.hcursor.downField("errors").focus.flatMap(_.asArray).getOrElse(Vector.empty)
        if errs.nonEmpty then
          val msg = errs.flatMap(_.hcursor.get[String]("message").toOption).mkString("; ")
          IO.raiseError(CloudflareFailure("cloudflare_upstream", if msg.nonEmpty then msg else "Cloudflare GraphQL error"))
        else IO.pure(raw.hcursor.downField("data").focus.getOrElse(env.result))
      }

  private def executeEnvelope(
      cfg: CloudflareConfig,
      token: String,
      label: String,
      makeReq: () => HttpRequest,
      timeoutMs: Long,
      attempt: Int
  ): IO[EnvelopeResult] =
    clientFor(cfg.proxyUrl).flatMap { httpClient =>
      sendBounded(httpClient, makeReq(), cfg.maxJsonBytes, token, timeoutMs).flatMap { (status, respHeaders, bytes) =>
        val retryAfterSec = respHeaders.get("retry-after").flatMap(_.trim.toIntOption).filter(_ >= 0)
        if status == 429 && attempt < 2 && retryAfterSec.exists(_.toLong * 1000L <= cfg.maxRateLimitWaitMs.toLong) then
          val waitMs = retryAfterSec.get.toLong * 1000L + 250L
          IO.sleep(waitMs.millis) *> executeEnvelope(cfg, token, label, makeReq, timeoutMs, attempt + 1)
        else if bytes.isEmpty && status >= 200 && status < 300 then
          IO.pure(EnvelopeResult(status, respHeaders, Json.Null, None, Json.Null))
        else
          val bodyText = new String(bytes, UTF_8)
          parseJson(bodyText) match
            case Left(_) =>
              if status >= 200 && status < 300 then
                val strJson = Json.fromString(bodyText)
                IO.pure(EnvelopeResult(status, respHeaders, strJson, None, strJson))
              else
                IO.raiseError(mapFailure(status, Nil, redact(bodyText.take(300), token), label, retryAfterSec))
            case Right(json) =>
              val c = json.hcursor
              val successOpt = c.get[Boolean]("success").toOption
              val cfErrors = extractErrors(json, token)
              if status >= 200 && status < 300 && successOpt.forall(identity) then
                val res = c.downField("result").focus.getOrElse(json)
                val info = c.downField("result_info").focus.filterNot(_.isNull)
                IO.pure(EnvelopeResult(status, respHeaders, res, info, json))
              else
                val summary =
                  if cfErrors.nonEmpty then cfErrors.map((code, msg) => if code > 0 then s"[$code] $msg" else msg).mkString("; ")
                  else redact(bodyText.take(300), token)
                IO.raiseError(mapFailure(status, cfErrors.map(_._1), summary, label, retryAfterSec))
      }
    }

  private def sendBounded(
      httpClient: HttpClient,
      req: HttpRequest,
      maxBytes: Int,
      token: String,
      timeoutMs: Long
  ): IO[(Int, Map[String, String], Array[Byte])] =
    IO.fromCompletableFuture(IO(httpClient.sendAsync(req, HttpResponse.BodyHandlers.ofInputStream())))
      .timeoutTo(
        (timeoutMs + 2000L).millis,
        IO.raiseError(CloudflareFailure("cloudflare_timeout", s"Cloudflare request timed out after ${timeoutMs}ms"))
      )
      .adaptError {
        case e: CloudflareFailure => e
        case _: HttpTimeoutException | _: TimeoutException =>
          CloudflareFailure("cloudflare_timeout", s"Cloudflare request timed out after ${timeoutMs}ms")
        case e: Throwable =>
          CloudflareFailure(
            "cloudflare_upstream",
            s"Cloudflare transport failed: ${redact(Option(e.getMessage).getOrElse(e.getClass.getSimpleName), token)}"
          )
      }
      .flatMap { resp =>
        val hdrs = resp.headers().map().asScala.iterator.collect {
          case (k, vs) if !vs.isEmpty => k.toLowerCase(Locale.ROOT) -> vs.asScala.mkString(", ")
        }.toMap
        IO.blocking(readUpTo(resp.body(), maxBytes)).map(bytes => (resp.statusCode(), hdrs, bytes))
      }

object CloudflareClient:
  private val allowedMethods = Set("GET", "HEAD", "POST", "PUT", "PATCH", "DELETE")
  private val reservedHeaders = Set("authorization", "host", "content-length")
  private val tokenAllowedChars = "^[A-Za-z0-9_.-]{10,512}$".r
  private val notFoundCodes = Set(1003, 7003, 10007, 81044, 8000007)
  private val conflictCodes = Set(81053, 81057, 81058, 10026, 8000009)
  private val unauthCodes = Set(6003, 9103, 9106, 9109, 1000, 1001)

  def resource(config: IO[CloudflareConfig] = IO.pure(CloudflareConfig())): Resource[IO, CloudflareClient] =
    Resource.make(
      IO(new CloudflareClient(config, new AtomicReference[(String, HttpClient)](null)))
    )(_.shutdown)

  def sanitizeToken(raw: String): String =
    val trimmed = Option(raw).map(_.trim).getOrElse("")
    val stripped =
      if trimmed.regionMatches(true, 0, "Bearer ", 0, 7) then trimmed.drop(7).trim
      else trimmed
    if stripped.isEmpty then
      throw CloudflareFailure(
        "cloudflare_unauthenticated",
        "Not logged in to Cloudflare; run 'groot-cli cloudflare login --token ...'"
      )
    if !tokenAllowedChars.matches(stripped) then
      throw CloudflareFailure("invalid_cloudflare", "Malformed Cloudflare API token")
    stripped

  private def validatePath(path: String): IO[Unit] =
    val p = Option(path).map(_.trim).getOrElse("")
    if p.isEmpty || !p.startsWith("/") || p.startsWith("//") || p.contains("..") || p.contains('\u0000') || p.contains('?') || p.contains('#') then
      IO.raiseError(
        CloudflareFailure("invalid_cloudflare", s"Invalid Cloudflare API path '$path' (must start with '/', pass query params via query)")
      )
    else IO.unit

  private def buildUrl(apiBase: String, path: String, query: Map[String, String]): String =
    val base = apiBase.trim.stripSuffix("/") + path.trim
    val nonEmpty = query.toVector.filter(_._1.trim.nonEmpty).sortBy(_._1)
    if nonEmpty.isEmpty then base
    else
      val qs = nonEmpty.map((k, v) => s"${URLEncoder.encode(k, UTF_8)}=${URLEncoder.encode(Option(v).getOrElse(""), UTF_8)}").mkString("&")
      s"$base?$qs"

  private def buildHttpRequest(
      url: String,
      method: String,
      token: String,
      headers: Map[String, String],
      body: Option[Array[Byte]],
      defaultContentType: Option[String],
      timeoutMs: Long
  ): HttpRequest =
    val b = HttpRequest.newBuilder(URI.create(url))
      .timeout(JDuration.ofMillis(timeoutMs))
      .header("Authorization", s"Bearer $token")
      .header("User-Agent", "groot-cloudflare/1.0")
    val hasAccept = headers.keys.exists(_.equalsIgnoreCase("accept"))
    if !hasAccept then b.header("Accept", "application/json")
    val customContentType = headers.collectFirst { case (k, v) if k.equalsIgnoreCase("content-type") => v }
    customContentType.orElse(defaultContentType).foreach(ct => b.header("Content-Type", ct))
    headers.foreach { (k, v) =>
      val lower = k.trim.toLowerCase(Locale.ROOT)
      if lower.nonEmpty && !reservedHeaders(lower) && lower != "content-type" && lower != "user-agent" then
        b.header(k.trim, v)
    }
    val publisher = body.fold(HttpRequest.BodyPublishers.noBody())(HttpRequest.BodyPublishers.ofByteArray)
    b.method(method, publisher)
    if url.startsWith("http://") then b.version(HttpClient.Version.HTTP_1_1).build() else b.build()

  private def extractErrors(json: Json, token: String): Vector[(Int, String)] =
    json.hcursor.downField("errors").focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap { item =>
      val c = item.hcursor
      val code = c.get[Int]("code").getOrElse(0)
      val msg = c.get[String]("message").toOption.map(m => redact(m.trim, token)).filter(_.nonEmpty)
      msg.map(code -> _)
    }

  private def mapFailure(
      status: Int,
      codes: Seq[Int],
      summary: String,
      label: String,
      retryAfterSec: Option[Int]
  ): CloudflareFailure =
    val clean = if summary.trim.nonEmpty then summary.trim else s"HTTP $status"
    if status == 404 || codes.exists(notFoundCodes.contains) then
      CloudflareFailure("cloudflare_not_found", s"Cloudflare resource not found ($label): $clean")
    else if status == 409 || codes.exists(conflictCodes.contains) then
      CloudflareFailure("cloudflare_conflict", s"Cloudflare conflict ($label): $clean")
    else if status == 401 || (status == 400 && codes.exists(unauthCodes.contains)) then
      CloudflareFailure("cloudflare_unauthenticated", s"Cloudflare authentication failed ($label): $clean")
    else if status == 403 then
      CloudflareFailure("cloudflare_forbidden", s"Cloudflare access denied ($label): $clean")
    else if status == 400 || status == 422 then
      CloudflareFailure("invalid_cloudflare", s"Cloudflare rejected request ($label): $clean")
    else if status == 413 then
      CloudflareFailure("cloudflare_limit", s"Cloudflare payload too large ($label): $clean")
    else if status == 429 then
      val suffix = retryAfterSec.map(s => s" (retry after ${s}s)").getOrElse("")
      CloudflareFailure("cloudflare_rate_limited", s"Cloudflare rate limit exceeded ($label): $clean$suffix")
    else if status == 504 then
      CloudflareFailure("cloudflare_timeout", s"Cloudflare gateway timeout ($label): $clean")
    else
      CloudflareFailure("cloudflare_upstream", s"Cloudflare error ($label, HTTP $status): $clean")

  private[cloudflare] def redact(message: String, token: String): String =
    if token.nonEmpty then message.replace(token, "<redacted>") else message

  private def readUpTo(in: InputStream, maxBytes: Int): Array[Byte] =
    try
      val out = new ByteArrayOutputStream(math.min(maxBytes, 8192))
      val buf = new Array[Byte](8192)
      var total = 0L
      var n = in.read(buf)
      while n != -1 do
        total += n.toLong
        if total > maxBytes.toLong then
          throw CloudflareFailure(
            "cloudflare_limit",
            s"Cloudflare response exceeded limit of ${Contracts.formatBytes(maxBytes.toLong)}"
          )
        out.write(buf, 0, n)
        n = in.read(buf)
      out.toByteArray
    finally in.close()

  private def encodeMultipart(boundary: String, parts: Vector[MultipartPart]): Array[Byte] =
    val totalHint = parts.map(_.bytes.length).sum + parts.size * 256 + 128
    val out = new ByteArrayOutputStream(math.max(512, totalHint))
    val crlf = "\r\n".getBytes(UTF_8)
    parts.foreach { part =>
      out.write(s"--$boundary\r\n".getBytes(UTF_8))
      val disposition = part.filename match
        case Some(fn) => s"""Content-Disposition: form-data; name="${escapeQuotes(part.name)}"; filename="${escapeQuotes(fn)}"\r\n"""
        case None     => s"""Content-Disposition: form-data; name="${escapeQuotes(part.name)}"\r\n"""
      out.write(disposition.getBytes(UTF_8))
      out.write(s"Content-Type: ${part.contentType}\r\n\r\n".getBytes(UTF_8))
      out.write(part.bytes)
      out.write(crlf)
    }
    out.write(s"--$boundary--\r\n".getBytes(UTF_8))
    out.toByteArray

  private def escapeQuotes(s: String): String =
    s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\r", "").replace("\n", "")
