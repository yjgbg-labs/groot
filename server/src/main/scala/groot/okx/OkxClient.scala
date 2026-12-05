package groot.okx

import cats.effect.{IO, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import framework.validation.Contracts
import fs2.Stream
import io.circe.Json
import io.circe.parser.parse as parseJson
import java.io.{ByteArrayOutputStream, InputStream}
import java.net.{InetSocketAddress, ProxySelector, URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse, HttpTimeoutException, WebSocket}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{Duration as JDuration, Instant, ZoneOffset}
import java.time.format.DateTimeFormatter
import java.util.{Base64, Locale}
import java.util.concurrent.{CompletableFuture, CompletionStage, ConcurrentLinkedQueue}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import scala.concurrent.TimeoutException
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

final case class OkxEnvelope(
    status: Int,
    headers: Map[String, String],
    code: String,
    msg: String,
    data: Json,
    raw: Json
)

final class OkxClient private (
    config: IO[OkxConfig],
    cachedClient: AtomicReference[(String, HttpClient)]
):
  import OkxClient.*

  private def clientFor(proxyUrl: String): IO[HttpClient] = IO {
    val normalized = Option(proxyUrl).map(_.trim).getOrElse("")
    val fast = cachedClient.get()
    if fast != null && fast._1 == normalized then fast._2
    else
      cachedClient.synchronized {
        val current = cachedClient.get()
        if current != null && current._1 == normalized then current._2
        else
          val builder = HttpClient.newBuilder()
            .connectTimeout(JDuration.ofSeconds(10))
            .followRedirects(HttpClient.Redirect.NEVER)
          if normalized.nonEmpty then
            val uri = URI.create(normalized)
            val host = Option(uri.getHost).filter(_.nonEmpty).getOrElse(
              throw OkxFailure("invalid_okx", s"Proxy URL has no host: $normalized")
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

  private[okx] def shutdown: IO[Unit] = IO.blocking {
    cachedClient.synchronized {
      val prev = cachedClient.getAndSet(null)
      if prev != null then
        try prev._2.shutdownNow()
        catch case _: Throwable => ()
    }
  }

  def currentConfig: IO[OkxConfig] = config

  // --- OAuth 2.0 RFC 7591 DCR + RFC 8628 Device Flow ---

  def registerOAuthClient: IO[OAuthClientRegistration] =
    config.flatMap { cfg =>
      val payload = Json.obj(
        "client_name" -> Json.fromString("okx-cli"),
        "is_okx_cli" -> Json.fromBoolean(true)
      )
      sendRawOAuth(cfg, "/api/v5/mcp/auth/register", "application/json", payload.noSpaces).flatMap { (status, json) =>
        val c = json.hcursor
        c.get[String]("client_id").toOption.map(_.trim).filter(_.nonEmpty) match
          case Some(cid) if status >= 200 && status < 300 =>
            val secret = c.get[String]("client_secret").toOption.map(_.trim).filter(_.nonEmpty)
            val issuedAt = c.get[Long]("client_id_issued_at").toOption
            IO.pure(OAuthClientRegistration(cid, secret, issuedAt))
          case _ =>
            val msg = c.get[String]("error_description").toOption
              .orElse(c.get[String]("msg").toOption)
              .getOrElse(json.noSpaces.take(200))
            IO.raiseError(OkxFailure("okx_upstream", s"OKX OAuth client registration failed (HTTP $status): $msg"))
      }
    }

  def startDeviceAuthorization(
      clientId: String,
      scope: String = defaultOAuthScopes
  ): IO[DeviceAuthChallenge] =
    config.flatMap { cfg =>
      val payload = Json.obj(
        "client_id" -> Json.fromString(clientId),
        "scope" -> Json.fromString(scope)
      )
      sendRawOAuth(cfg, "/api/v5/mcp/auth/device/authorize", "application/json", payload.noSpaces).flatMap { (status, json) =>
        val c = json.hcursor
        val dCode = c.get[String]("deviceCode").toOption.orElse(c.get[String]("device_code").toOption).map(_.trim).filter(_.nonEmpty)
        val uCode = c.get[String]("userCode").toOption.orElse(c.get[String]("user_code").toOption).map(_.trim).filter(_.nonEmpty)
        val url = c.get[String]("url").toOption
          .orElse(c.get[String]("verification_uri_complete").toOption)
          .orElse(c.get[String]("verification_uri").toOption)
          .map(_.trim)
          .filter(_.nonEmpty)
        val expiresIn = math.max(30, c.get[Int]("expiresIn").orElse(c.get[Int]("expires_in")).getOrElse(600))
        val interval = math.max(1, c.get[Int]("interval").getOrElse(5))
        (dCode, uCode, url) match
          case (Some(dc), Some(uc), Some(u)) if status >= 200 && status < 300 =>
            IO.pure(DeviceAuthChallenge(dc, uc, u, expiresIn, interval))
          case _ =>
            val msg = c.get[String]("error_description").toOption
              .orElse(c.get[String]("msg").toOption)
              .getOrElse(json.noSpaces.take(200))
            IO.raiseError(OkxFailure("okx_upstream", s"OKX device authorization start failed (HTTP $status): $msg"))
      }
    }

  /** Returns `Left("authorization_pending")` or `Left("slow_down")`, `Right(tokens)` on success, or raises `OkxFailure`. */
  def pollDeviceToken(
      reg: OAuthClientRegistration,
      deviceCode: String
  ): IO[Either[String, OAuthTokenSet]] =
    config.flatMap { cfg =>
      val pairs = Vector(
        "client_id" -> reg.clientId,
        "device_code" -> deviceCode,
        "grant_type" -> "urn:ietf:params:oauth:grant-type:device_code"
      ) ++ reg.clientSecret.map("client_secret" -> _).toVector
      sendRawOAuth(cfg, "/api/v5/mcp/auth/token", "application/x-www-form-urlencoded", encodeForm(pairs)).flatMap { (status, json) =>
        val c = json.hcursor
        c.get[String]("access_token").toOption.map(_.trim).filter(_.nonEmpty) match
          case Some(at) if status >= 200 && status < 300 =>
            IO.pure(Right(parseTokenSet(at, c, None)))
          case _ =>
            val err = c.get[String]("error").toOption.getOrElse("")
            val desc = c.get[String]("error_description").toOption.filter(_.nonEmpty).getOrElse(err)
            err match
              case "authorization_pending" | "slow_down" => IO.pure(Left(err))
              case "access_denied" =>
                IO.raiseError(OkxFailure("okx_forbidden", "OKX device authorization was denied in browser"))
              case "expired_token" =>
                IO.raiseError(OkxFailure("okx_timeout", "OKX device code expired before authorization completed"))
              case _ =>
                IO.raiseError(OkxFailure("okx_unauthenticated", s"OKX device token exchange failed (HTTP $status): $desc"))
      }
    }

  def refreshOAuthToken(
      clientId: String,
      clientSecret: Option[String],
      refreshToken: String
  ): IO[OAuthTokenSet] =
    config.flatMap { cfg =>
      val pairs = Vector(
        "grant_type" -> "refresh_token",
        "client_id" -> clientId,
        "refresh_token" -> refreshToken
      ) ++ clientSecret.map("client_secret" -> _).toVector
      sendRawOAuth(cfg, "/api/v5/mcp/auth/token", "application/x-www-form-urlencoded", encodeForm(pairs)).flatMap { (status, json) =>
        val c = json.hcursor
        c.get[String]("access_token").toOption.map(_.trim).filter(_.nonEmpty) match
          case Some(at) if status >= 200 && status < 300 =>
            IO.pure(parseTokenSet(at, c, Some(refreshToken)))
          case _ =>
            val err = c.get[String]("error_description").toOption
              .orElse(c.get[String]("error").toOption)
              .getOrElse(json.noSpaces.take(200))
            IO.raiseError(OkxFailure("okx_unauthenticated", s"OKX OAuth token refresh failed (HTTP $status: $err); re-run login for this profile"))
      }
    }

  private def sendRawOAuth(
      cfg: OkxConfig,
      path: String,
      contentType: String,
      bodyText: String
  ): IO[(Int, Json)] =
    val (_, fullUrl) = buildPathAndUrl(cfg.apiBase, path, Map.empty)
    val timeoutMs = Contracts.parseDuration(cfg.timeout).toMillis
    val req = HttpRequest.newBuilder(URI.create(fullUrl))
      .timeout(JDuration.ofMillis(math.max(5000L, timeoutMs)))
      .header("Accept", "application/json")
      .header("Content-Type", contentType)
      .header("User-Agent", "groot-okx/1.0")
      .POST(HttpRequest.BodyPublishers.ofByteArray(bodyText.getBytes(UTF_8)))
      .build()
    for
      hc <- clientFor(cfg.proxyUrl)
      resp <- IO.fromCompletableFuture(IO(hc.sendAsync(req, HttpResponse.BodyHandlers.ofInputStream())))
        .timeoutTo((timeoutMs + 2000L).millis, IO.raiseError(new TimeoutException(s"OKX OAuth request timed out ($path)")))
        .adaptError {
          case e: HttpTimeoutException => OkxFailure("okx_timeout", s"OKX OAuth timed out ($path): ${e.getMessage}")
          case e: TimeoutException     => OkxFailure("okx_timeout", e.getMessage)
          case e: OkxFailure           => e
          case e                       => OkxFailure("okx_upstream", s"OKX OAuth network error ($path): ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
        }
      bytes <- readBounded(resp.body(), cfg.maxJsonBytes, s"POST $path")
      raw = new String(bytes, UTF_8)
      parsed <- IO.fromEither(parseJson(raw)).adaptError { _ =>
        OkxFailure("okx_upstream", s"OKX OAuth returned non-JSON response (HTTP ${resp.statusCode()} on $path): ${raw.take(200)}")
      }
    yield (resp.statusCode(), parsed)

  // --- Standard OKX v5 REST ---

  def getPublic(path: String, query: Map[String, String] = Map.empty, simulated: Boolean = false): IO[Json] =
    request(
      method = "GET",
      path = path,
      query = query,
      session = None,
      simulatedOverride = Some(simulated),
      checkSingleItemCode = false
    ).map(_.data)

  def getPrivate(
      session: OkxAuthSession,
      path: String,
      query: Map[String, String] = Map.empty
  ): IO[Json] =
    request(
      method = "GET",
      path = path,
      query = query,
      session = Some(session),
      checkSingleItemCode = false
    ).map(_.data)

  def postPrivate(
      session: OkxAuthSession,
      path: String,
      body: Json,
      checkSingleItemCode: Boolean = true
  ): IO[Json] =
    request(
      method = "POST",
      path = path,
      jsonBody = Some(body),
      session = Some(session),
      checkSingleItemCode = checkSingleItemCode
    ).map(_.data)

  def request(
      method: String,
      path: String,
      query: Map[String, String] = Map.empty,
      headers: Map[String, String] = Map.empty,
      jsonBody: Option[Json] = None,
      session: Option[OkxAuthSession] = None,
      simulatedOverride: Option[Boolean] = None,
      checkSingleItemCode: Boolean = false
  ): IO[OkxEnvelope] =
    val upper = Option(method).map(_.trim.toUpperCase(Locale.ROOT)).getOrElse("")
    if !allowedMethods(upper) then
      IO.raiseError(OkxFailure("invalid_okx", s"Unsupported HTTP method: '$method'"))
    else if (upper == "GET" || upper == "HEAD") && jsonBody.nonEmpty then
      IO.raiseError(OkxFailure("invalid_okx", s"$upper request cannot carry a JSON body"))
    else
      validatePath(path) *> config.flatMap { cfg =>
        val (requestPath, fullUrl) = buildPathAndUrl(cfg.apiBase, path, query)
        val timeoutMs = Contracts.parseDuration(cfg.timeout).toMillis
        val bodyText = jsonBody.map(_.noSpaces).getOrElse("")
        val simulated = simulatedOverride.getOrElse(session.exists(_.simulated))
        executeWithRetry(
          cfg = cfg,
          upperMethod = upper,
          requestPath = requestPath,
          fullUrl = fullUrl,
          extraHeaders = headers,
          bodyText = bodyText,
          hasBody = jsonBody.nonEmpty,
          session = session,
          simulated = simulated,
          timeoutMs = timeoutMs,
          checkSingleItemCode = checkSingleItemCode,
          attempt = 0
        )
      }

  private def executeWithRetry(
      cfg: OkxConfig,
      upperMethod: String,
      requestPath: String,
      fullUrl: String,
      extraHeaders: Map[String, String],
      bodyText: String,
      hasBody: Boolean,
      session: Option[OkxAuthSession],
      simulated: Boolean,
      timeoutMs: Long,
      checkSingleItemCode: Boolean,
      attempt: Int
  ): IO[OkxEnvelope] =
    val buildReq = IO {
      val builder = HttpRequest.newBuilder(URI.create(fullUrl))
        .timeout(JDuration.ofMillis(math.max(1000L, timeoutMs)))
        .header("Accept", "application/json")
        .header("User-Agent", "groot-okx/1.0")

      if hasBody then
        builder.header("Content-Type", "application/json")

      if simulated then
        builder.header("x-simulated-trading", "1")

      session.foreach { auth =>
        auth.credentials match
          case OkxCredentials.OAuthBearer(accessToken) =>
            builder.header("Authorization", s"Bearer $accessToken")
          case OkxCredentials.ApiKeyHmac(apiKey, secretKey, passphrase) =>
            val ts = formatOkxTimestamp(Instant.now())
            val sign = computeHmacBase64(secretKey, s"$ts$upperMethod$requestPath$bodyText")
            builder
              .header("OK-ACCESS-KEY", apiKey)
              .header("OK-ACCESS-SIGN", sign)
              .header("OK-ACCESS-TIMESTAMP", ts)
              .header("OK-ACCESS-PASSPHRASE", passphrase)
      }

      extraHeaders.foreach { (k, v) =>
        val name = k.trim
        if name.isEmpty || name.exists(c => c == '\r' || c == '\n') || v.exists(c => c == '\r' || c == '\n') then
          throw OkxFailure("invalid_okx", s"Illegal HTTP header: '$k'")
        builder.header(name, v)
      }

      val publisher =
        if hasBody then HttpRequest.BodyPublishers.ofByteArray(bodyText.getBytes(UTF_8))
        else HttpRequest.BodyPublishers.noBody()
      builder.method(upperMethod, publisher).build()
    }

    val sendOnce: IO[(Int, Map[String, String], Array[Byte])] =
      for
        req <- buildReq
        hc <- clientFor(cfg.proxyUrl)
        resp <- IO.fromCompletableFuture(IO(hc.sendAsync(req, HttpResponse.BodyHandlers.ofInputStream())))
          .timeoutTo((timeoutMs + 2000L).millis, IO.raiseError(new TimeoutException(s"OKX request timed out ($upperMethod $requestPath)")))
          .adaptError {
            case e: HttpTimeoutException => OkxFailure("okx_timeout", s"OKX request timed out ($upperMethod $requestPath): ${e.getMessage}")
            case e: TimeoutException     => OkxFailure("okx_timeout", e.getMessage)
            case e: OkxFailure           => e
            case e                       => OkxFailure("okx_upstream", s"OKX network error ($upperMethod $requestPath): ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
          }
        hdrs = resp.headers().map().asScala.iterator.map { (k, vs) =>
          k.toLowerCase(Locale.ROOT) -> vs.asScala.mkString(", ")
        }.toMap
        bytes <- readBounded(resp.body(), cfg.maxJsonBytes, s"$upperMethod $requestPath")
      yield (resp.statusCode(), hdrs, bytes)

    sendOnce.flatMap { (status, hdrs, bytes) =>
      val rawStr = new String(bytes, UTF_8)
      val parsedOpt = if rawStr.trim.isEmpty then None else parseJson(rawStr).toOption

      val topCode = parsedOpt.flatMap(_.hcursor.get[String]("code").toOption).getOrElse("")
      val topMsg = parsedOpt.flatMap(_.hcursor.get[String]("msg").toOption).getOrElse("")

      if (status == 429 || topCode == "50011") && upperMethod == "GET" && attempt < 2 && cfg.maxRateLimitWaitMs >= 500 then
        val waitMs = math.min(cfg.maxRateLimitWaitMs.toLong, 500L * (1L << attempt))
        IO.sleep(waitMs.millis) *> executeWithRetry(
          cfg, upperMethod, requestPath, fullUrl, extraHeaders, bodyText, hasBody,
          session, simulated, timeoutMs, checkSingleItemCode, attempt + 1
        )
      else
        parsedOpt match
          case None =>
            if status >= 200 && status < 300 then
              IO.raiseError(OkxFailure("okx_upstream", s"OKX returned non-JSON body ($upperMethod $requestPath)"))
            else
              IO.raiseError(mapHttpStatusFailure(status, topCode, rawStr.take(300), s"$upperMethod $requestPath"))
          case Some(json) =>
            if status < 200 || status >= 300 || (topCode.nonEmpty && topCode != "0") then
              IO.raiseError(classifyOkxError(status, topCode, topMsg, json, s"$upperMethod $requestPath"))
            else
              val dataJson = json.hcursor.downField("data").focus.getOrElse(Json.arr())
              val itemErrOpt =
                if !checkSingleItemCode then None
                else
                  dataJson.asArray.flatMap { arr =>
                    if arr.size == 1 then
                      val item = arr.head
                      val sCode = item.hcursor.get[String]("sCode").toOption.getOrElse("0")
                      if sCode != "0" && sCode.nonEmpty then
                        val sMsg = item.hcursor.get[String]("sMsg").toOption.filter(_.nonEmpty).getOrElse("Operation rejected by OKX")
                        Some((sCode, sMsg))
                      else None
                    else None
                  }
              itemErrOpt match
                case Some((sCode, sMsg)) =>
                  IO.raiseError(classifyOkxError(200, sCode, sMsg, json, s"$upperMethod $requestPath"))
                case None =>
                  IO.pure(OkxEnvelope(status, hdrs, topCode, topMsg, dataJson, json))
    }

  /** Subscribe to a public OKX v5 WebSocket channel and emit live events as an `fs2.Stream`. */
  def streamPublicChannel(
      channel: String,
      subArgFields: Map[String, String],
      scope: String,
      simulated: Boolean
  ): Stream[IO, OkxStreamEvent] =
    Stream.eval(config).flatMap { cfg =>
      val wsUrl = selectPublicWsUrl(cfg, scope, simulated)
      val subArgJson = Json.fromFields(
        (("channel" -> Json.fromString(channel)) +: subArgFields.toVector.filter(_._2.nonEmpty).map((k, v) => k -> Json.fromString(v)))
      )
      val subscribeMsg = Json.obj(
        "op" -> Json.fromString("subscribe"),
        "args" -> Json.arr(subArgJson)
      ).noSpaces

      Stream.resource(openWsSession(cfg, wsUrl, channel, subscribeMsg)).flatMap { holder =>
        Stream.repeatEval(holder.pollNext).unNoneTerminate
      }
    }

  private def openWsSession(
      cfg: OkxConfig,
      wsUrl: String,
      channel: String,
      subscribeMsg: String
  ): Resource[IO, WsSessionListener] =
    for
      sendGate <- Resource.eval(Semaphore[IO](1))
      session <- Resource.make {
        for
          hc <- clientFor(cfg.proxyUrl)
          holder = new WsSessionListener(channel, cfg.maxJsonBytes)
          ws <- IO.fromCompletableFuture(
            IO(
              hc.newWebSocketBuilder()
                .connectTimeout(JDuration.ofSeconds(15))
                .buildAsync(URI.create(wsUrl), holder)
            )
          ).adaptError { e =>
            OkxFailure("okx_upstream", s"Failed to connect to OKX WebSocket ($wsUrl): ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
          }
          _ <- sendWsText(ws, sendGate, subscribeMsg) *>
            IO.fromCompletableFuture(IO.pure(holder.subFuture))
              .timeoutTo(15.seconds, IO.raiseError(OkxFailure("okx_timeout", s"OKX WebSocket subscribe timed out for channel '$channel'")))
        yield (ws, holder)
      } { (ws, holder) =>
        IO {
          holder.closeQuietly()
          try ws.abort()
          catch case _: Throwable => ()
        }
      }
      (ws, holder) = session
      _ <- Stream.awakeEvery[IO](20.seconds)
        .evalMap(_ => if holder.isClosed then IO.unit else sendWsText(ws, sendGate, "ping").handleError(_ => ()))
        .compile.drain.background
    yield holder

  private def sendWsText(ws: WebSocket, gate: Semaphore[IO], payload: String): IO[Unit] =
    gate.permit.use { _ =>
      IO.fromCompletableFuture(IO(ws.sendText(payload, true))).void.adaptError { e =>
        OkxFailure("okx_upstream", s"OKX WebSocket send failed: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
      }
    }

object OkxClient:
  val defaultOAuthScopes: String = "live:read live:trade"
  private val allowedMethods = Set("GET", "POST", "PUT", "DELETE")

  private val unsupportedPrivateWsChannels: Set[String] = Set(
    "account",
    "positions",
    "balance_and_position",
    "orders",
    "orders-algo",
    "algo-advance",
    "liquidation-warning",
    "account-greeks",
    "deposit-info",
    "withdrawal-info",
    "grid-orders-spot",
    "grid-orders-contract",
    "grid-orders-moon",
    "grid-positions",
    "grid-sub-orders",
    "spot-grid-orders-algo",
    "contract-grid-orders-algo",
    "moon-grid-orders-algo",
    "algo-recurring-buy",
    "rfqs",
    "quotes",
    "struc-block-trades"
  )

  def inferPublicScope(channel: String, explicitScope: Option[String]): Either[OkxFailure, String] =
    val ch = Option(channel).map(_.trim).getOrElse("")
    if ch.isEmpty then Left(OkxFailure("invalid_okx", "channel must not be blank"))
    else if unsupportedPrivateWsChannels.contains(ch) then
      Left(OkxFailure("invalid_okx", s"Private WebSocket channel '$ch' is not supported; query REST okx.account.* or okx.trade.* instead"))
    else
      val normScope = explicitScope.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).getOrElse("auto")
      normScope match
        case "public"   => Right("public")
        case "business" => Right("business")
        case "auto" =>
          if ch.startsWith("candle") || ch.startsWith("index-candle") || ch.startsWith("mark-price-candle") ||
            ch == "trades-all" || ch.startsWith("sprd-") then Right("business")
          else Right("public")
        case other =>
          Left(OkxFailure("invalid_okx", s"Unsupported stream scope '$other' (expected auto, public or business)"))

  def selectPublicWsUrl(cfg: OkxConfig, scope: String, simulated: Boolean): String =
    (scope, simulated) match
      case ("business", true)  => cfg.wsSimulatedBusinessUrl
      case ("business", false) => cfg.wsBusinessUrl
      case (_, true)           => cfg.wsSimulatedPublicUrl
      case (_, false)          => cfg.wsPublicUrl

  def resource(config: IO[OkxConfig]): Resource[IO, OkxClient] =
    Resource.make(
      IO(new OkxClient(config, new AtomicReference[(String, HttpClient)](null)))
    )(_.shutdown)

  private def encodeForm(pairs: Vector[(String, String)]): String =
    pairs.map { (k, v) =>
      s"${URLEncoder.encode(k, UTF_8)}=${URLEncoder.encode(v, UTF_8)}"
    }.mkString("&")

  private def parseTokenSet(
      accessToken: String,
      c: io.circe.HCursor,
      fallbackRefreshToken: Option[String]
  ): OAuthTokenSet =
    val rt = c.get[String]("refresh_token").toOption.map(_.trim).filter(_.nonEmpty).orElse(fallbackRefreshToken)
    val expiresIn = c.get[Long]("expires_in").orElse(c.get[Long]("expiresIn")).getOrElse(3600L)
    val scopes = c.get[String]("scope").toOption.toVector
      .flatMap(_.split("[\\s,]+"))
      .map(_.trim)
      .filter(_.nonEmpty)
      .distinct
    OAuthTokenSet(accessToken, rt, math.max(60L, expiresIn), scopes)

  private val okxTimestampFormatter: DateTimeFormatter =
    DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss.SSS'Z'").withZone(ZoneOffset.UTC)

  private[okx] def formatOkxTimestamp(instant: Instant): String =
    okxTimestampFormatter.format(instant)

  private[okx] def computeHmacBase64(secretKey: String, prehash: String): String =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(secretKey.getBytes(UTF_8), "HmacSHA256"))
    Base64.getEncoder.encodeToString(mac.doFinal(prehash.getBytes(UTF_8)))

  def validatePath(path: String): IO[Unit] =
    val p = Option(path).map(_.trim).getOrElse("")
    if p.isEmpty || !p.startsWith("/") || p.startsWith("//") || p.contains("..") || p.exists(c => c == '\r' || c == '\n' || c.isWhitespace) then
      IO.raiseError(OkxFailure("invalid_okx", s"Invalid OKX API path '$path' (must start with '/' such as '/api/v5/market/ticker')"))
    else IO.unit

  def buildPathAndUrl(apiBase: String, rawPath: String, query: Map[String, String]): (String, String) =
    val base = apiBase.trim.stripSuffix("/")
    val baseUri = URI.create(base)
    val basePathPrefix = Option(baseUri.getRawPath).filter(p => p.nonEmpty && p != "/").getOrElse("")
    val cleanPath = rawPath.trim
    val nonEmptyQuery = query.toVector.filter((k, v) => k.trim.nonEmpty && v != null && v.nonEmpty).sortBy(_._1)
    val encodedPairs = nonEmptyQuery.map { (k, v) =>
      s"${URLEncoder.encode(k.trim, UTF_8)}=${URLEncoder.encode(v, UTF_8)}"
    }
    val separator = if cleanPath.contains("?") then "&" else "?"
    val pathWithQuery =
      if encodedPairs.isEmpty then s"$basePathPrefix$cleanPath"
      else s"$basePathPrefix$cleanPath$separator${encodedPairs.mkString("&")}"
    val origin = s"${baseUri.getScheme}://${baseUri.getRawAuthority}"
    (pathWithQuery, s"$origin$pathWithQuery")

  private def readBounded(in: InputStream, maxBytes: Int, context: String): IO[Array[Byte]] =
    IO.blocking {
      try
        val out = new ByteArrayOutputStream(math.min(maxBytes, 16384))
        val buf = new Array[Byte](8192)
        var total = 0L
        var n = in.read(buf)
        while n != -1 do
          total += n
          if total > maxBytes.toLong then
            throw OkxFailure("okx_limit", s"OKX response for $context exceeds maxJsonBytes (${Contracts.formatBytes(maxBytes.toLong)})")
          out.write(buf, 0, n)
          n = in.read(buf)
        out.toByteArray
      finally
        try in.close()
        catch case _: Throwable => ()
    }

  private val unauthCodes: Set[String] = Set(
    "50101", "50102", "50103", "50104", "50105", "50111", "50112", "50113", "50119", "50125"
  )

  private val forbiddenCodes: Set[String] = Set(
    "50100", "50110", "50120", "51020", "51155", "51734", "58102"
  )

  private val notFoundCodes: Set[String] = Set(
    "51603", "51400", "58214"
  )

  private val conflictCodes: Set[String] = Set(
    "51016", "58215"
  )

  private val rateLimitCodes: Set[String] = Set(
    "50011", "50061", "58103"
  )

  private val timeoutCodes: Set[String] = Set(
    "50004", "50040"
  )

  private val upstreamCodes: Set[String] = Set(
    "50001", "50013", "50026"
  )

  private[okx] def classifyOkxError(status: Int, code: String, msg: String, json: Json, context: String): OkxFailure =
    val itemErrors = json.hcursor.downField("data").focus.flatMap(_.asArray).toVector.flatten.flatMap { item =>
      val sCode = item.hcursor.get[String]("sCode").toOption.map(_.trim).getOrElse("")
      val sMsg = item.hcursor.get[String]("sMsg").toOption.map(_.trim).getOrElse("")
      if (sCode.nonEmpty && sCode != "0") || sMsg.nonEmpty then
        Some((sCode, sMsg))
      else None
    }
    val effectiveCode =
      if (code == "1" || code == "2" || code.isEmpty) && itemErrors.nonEmpty && itemErrors.head._1.nonEmpty then
        itemErrors.head._1
      else code
    val itemSuffix =
      if itemErrors.isEmpty then ""
      else
        val joined = itemErrors.map { (sc, sm) =>
          if sc.nonEmpty && sm.nonEmpty then s"$sc: $sm"
          else if sc.nonEmpty then sc
          else sm
        }.distinct.mkString("; ")
        if msg.contains(joined) then "" else s" [$joined]"

    val detail =
      if code.nonEmpty && msg.nonEmpty then s"OKX error $code ($context): $msg$itemSuffix"
      else if msg.nonEmpty then s"OKX error ($context): $msg$itemSuffix"
      else if itemSuffix.nonEmpty then s"OKX error ($context):$itemSuffix"
      else s"OKX HTTP $status ($context): ${json.noSpaces.take(240)}"

    if status == 429 || rateLimitCodes.contains(effectiveCode) then OkxFailure("okx_rate_limited", detail)
    else if status == 401 || unauthCodes.contains(effectiveCode) then OkxFailure("okx_unauthenticated", detail)
    else if status == 403 || forbiddenCodes.contains(effectiveCode) then OkxFailure("okx_forbidden", detail)
    else if status == 404 || notFoundCodes.contains(effectiveCode) then OkxFailure("okx_not_found", detail)
    else if status == 409 || conflictCodes.contains(effectiveCode) then OkxFailure("okx_conflict", detail)
    else if status == 504 || timeoutCodes.contains(effectiveCode) then OkxFailure("okx_timeout", detail)
    else if status >= 500 || upstreamCodes.contains(effectiveCode) then OkxFailure("okx_upstream", detail)
    else OkxFailure("invalid_okx", detail)

  private def mapHttpStatusFailure(status: Int, code: String, snippet: String, context: String): OkxFailure =
    val detail = s"OKX HTTP $status ($context)${if snippet.nonEmpty then s": $snippet" else ""}"
    status match
      case 400 => OkxFailure("invalid_okx", detail)
      case 401 => OkxFailure("okx_unauthenticated", detail)
      case 403 => OkxFailure("okx_forbidden", detail)
      case 404 => OkxFailure("okx_not_found", detail)
      case 409 => OkxFailure("okx_conflict", detail)
      case 429 => OkxFailure("okx_rate_limited", detail)
      case 504 => OkxFailure("okx_timeout", detail)
      case _   => OkxFailure("okx_upstream", detail)

  private final class WsSessionListener(
      defaultChannel: String,
      maxBytes: Int
  ) extends WebSocket.Listener:
    val subFuture: CompletableFuture[Unit] = new CompletableFuture[Unit]()

    private val lock = new AnyRef
    private val buffer = new StringBuilder
    private val closing = new AtomicBoolean(false)
    private val inbox = new ConcurrentLinkedQueue[Either[Throwable, Option[OkxStreamEvent]]]()
    private var waiter: Either[Throwable, Option[OkxStreamEvent]] => Unit = null
    private var capacity = 0

    def isClosed: Boolean = closing.get()

    private def enqueue(item: Either[Throwable, Option[OkxStreamEvent]]): Unit =
      var toCall: Either[Throwable, Option[OkxStreamEvent]] => Unit = null
      lock.synchronized {
        if waiter != null then
          toCall = waiter
          waiter = null
        else if capacity < 1024 || item.isLeft || item.exists(_.isEmpty) then
          inbox.offer(item)
          capacity += 1
      }
      if toCall != null then toCall(item)

    def pollNext: IO[Option[OkxStreamEvent]] =
      IO.async[Option[OkxStreamEvent]] { cb =>
        IO {
          var immediate: Either[Throwable, Option[OkxStreamEvent]] = null
          lock.synchronized {
            val head = inbox.poll()
            if head != null then
              capacity = math.max(0, capacity - 1)
              immediate = head
            else if closing.get() then
              immediate = Right(None)
            else
              waiter = cb
          }
          if immediate != null then
            cb(immediate)
            None
          else
            Some(IO {
              lock.synchronized {
                if waiter eq cb then waiter = null
              }
            })
        }
      }

    def closeQuietly(): Unit =
      if closing.compareAndSet(false, true) then
        subFuture.completeExceptionally(OkxFailure("okx_upstream", "OKX WebSocket session closed"))
        enqueue(Right(None))

    private def failSession(err: OkxFailure): Unit =
      if closing.compareAndSet(false, true) then
        subFuture.completeExceptionally(err)
        enqueue(Left(err))
        enqueue(Right(None))

    override def onOpen(ws: WebSocket): Unit =
      if closing.get() then ws.abort()
      else ws.request(1)

    override def onText(ws: WebSocket, data: CharSequence, last: Boolean): CompletionStage[?] =
      try
        if buffer.length + data.length > maxBytes then
          throw OkxFailure("okx_limit", s"OKX WebSocket frame exceeds maxJsonBytes (${Contracts.formatBytes(maxBytes.toLong)})")
        buffer.append(data)
        if last then
          val text = buffer.toString.trim
          buffer.clear()
          if text.nonEmpty && text != "pong" then
            handleFrame(text)
        if !closing.get() then ws.request(1)
      catch
        case e: OkxFailure =>
          failSession(e)
          ws.abort()
        case scala.util.control.NonFatal(e) =>
          failSession(OkxFailure("okx_upstream", s"OKX WebSocket frame error: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}"))
          ws.abort()
      CompletableFuture.completedFuture(null)

    private def handleFrame(text: String): Unit =
      parseJson(text) match
        case Left(err) =>
          failSession(OkxFailure("okx_upstream", s"Malformed OKX WebSocket JSON: ${err.message}"))
        case Right(json) =>
          val cur = json.hcursor
          cur.get[String]("event").toOption match
            case Some("subscribe") =>
              subFuture.complete(())
            case Some("error") =>
              val code = cur.get[String]("code").toOption.getOrElse("")
              val msg = cur.get[String]("msg").toOption.getOrElse("WebSocket error")
              val err = classifyOkxError(400, code, msg, json, "ws")
              subFuture.completeExceptionally(err)
              failSession(err)
            case Some("channel-conn-count") | Some("channel-conn-count-error") | Some("notice") =>
              ()
            case _ =>
              if cur.downField("data").focus.isDefined then
                val argCur = cur.downField("arg")
                val ch = argCur.get[String]("channel").toOption.getOrElse(defaultChannel)
                val instId = argCur.get[String]("instId").toOption.filter(_.nonEmpty)
                val instType = argCur.get[String]("instType").toOption.filter(_.nonEmpty)
                val action = cur.get[String]("action").toOption.filter(_.nonEmpty)
                val dataNode = cur.downField("data").focus.getOrElse(Json.arr())
                val firstItem = dataNode.asArray.flatMap(_.headOption)
                val ts = firstItem
                  .flatMap(i => i.hcursor.get[String]("ts").toOption.orElse(i.hcursor.get[String]("uTime").toOption))
                  .flatMap(_.toLongOption)
                  .getOrElse(System.currentTimeMillis())
                val ev = OkxStreamEvent(
                  channel = ch,
                  instId = instId,
                  instType = instType,
                  action = action,
                  ts = ts,
                  data = dataNode
                )
                enqueue(Right(Some(ev)))

    override def onClose(ws: WebSocket, statusCode: Int, reason: String): CompletionStage[?] =
      if closing.compareAndSet(false, true) then
        val err = OkxFailure("okx_upstream", s"OKX WebSocket closed ($statusCode): $reason")
        subFuture.completeExceptionally(err)
        enqueue(Right(None))
      CompletableFuture.completedFuture(null)

    override def onError(ws: WebSocket, error: Throwable): Unit =
      failSession(OkxFailure("okx_upstream", s"OKX WebSocket error: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}"))
