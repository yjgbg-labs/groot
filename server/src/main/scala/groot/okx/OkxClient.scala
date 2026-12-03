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
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}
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
    cachedClient: AtomicReference[(String, HttpClient)],
    timeOffsetMs: AtomicLong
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
            .connectTimeout(JDuration.ofSeconds(15))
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

  def getPublic(path: String, query: Map[String, String] = Map.empty, simulated: Boolean = false): IO[Json] =
    request(
      method = "GET",
      path = path,
      query = query,
      credentials = None,
      simulatedOverride = Some(simulated),
      checkSingleItemCode = false
    ).map(_.data)

  def getPrivate(
      credentials: OkxCredentials,
      path: String,
      query: Map[String, String] = Map.empty
  ): IO[Json] =
    request(
      method = "GET",
      path = path,
      query = query,
      credentials = Some(credentials),
      checkSingleItemCode = false
    ).map(_.data)

  def postPrivate(
      credentials: OkxCredentials,
      path: String,
      body: Json,
      checkSingleItemCode: Boolean = true
  ): IO[Json] =
    request(
      method = "POST",
      path = path,
      jsonBody = Some(body),
      credentials = Some(credentials),
      checkSingleItemCode = checkSingleItemCode
    ).map(_.data)

  def request(
      method: String,
      path: String,
      query: Map[String, String] = Map.empty,
      headers: Map[String, String] = Map.empty,
      jsonBody: Option[Json] = None,
      credentials: Option[OkxCredentials] = None,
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
        val simulated = simulatedOverride.getOrElse(credentials.exists(_.simulated))
        executeWithRetry(
          cfg = cfg,
          upperMethod = upper,
          requestPath = requestPath,
          fullUrl = fullUrl,
          extraHeaders = headers,
          bodyText = bodyText,
          hasBody = jsonBody.nonEmpty,
          credentials = credentials,
          simulated = simulated,
          timeoutMs = timeoutMs,
          checkSingleItemCode = checkSingleItemCode,
          attempt = 0,
          resyncedClock = false
        )
      }

  private def syncServerTime(cfg: OkxConfig): IO[Unit] =
    val (_, url) = buildPathAndUrl(cfg.apiBase, "/api/v5/public/time", Map.empty)
    val req = HttpRequest.newBuilder(URI.create(url))
      .timeout(JDuration.ofSeconds(10))
      .header("Accept", "application/json")
      .header("User-Agent", "groot-okx/1.0")
      .GET()
      .build()
    clientFor(cfg.proxyUrl).flatMap { hc =>
      IO.fromCompletableFuture(IO(hc.sendAsync(req, HttpResponse.BodyHandlers.ofString(UTF_8))))
        .timeout(10.seconds)
        .flatMap { resp =>
          parseJson(resp.body()).toOption
            .flatMap(_.hcursor.downField("data").downArray.get[String]("ts").toOption)
            .flatMap(_.toLongOption) match
            case Some(serverMs) =>
              IO(timeOffsetMs.set(serverMs - System.currentTimeMillis()))
            case None => IO.unit
        }
        .handleError(_ => ())
    }

  private def executeWithRetry(
      cfg: OkxConfig,
      upperMethod: String,
      requestPath: String,
      fullUrl: String,
      extraHeaders: Map[String, String],
      bodyText: String,
      hasBody: Boolean,
      credentials: Option[OkxCredentials],
      simulated: Boolean,
      timeoutMs: Long,
      checkSingleItemCode: Boolean,
      attempt: Int,
      resyncedClock: Boolean
  ): IO[OkxEnvelope] =
    val buildReq = IO {
      val nowMs = System.currentTimeMillis() + timeOffsetMs.get()
      val isoTs = formatIsoTimestamp(nowMs)
      val builder = HttpRequest.newBuilder(URI.create(fullUrl))
        .timeout(JDuration.ofMillis(math.max(1000L, timeoutMs)))
        .header("Accept", "application/json")
        .header("User-Agent", "groot-okx/1.0")

      if hasBody then
        builder.header("Content-Type", "application/json")

      if simulated then
        builder.header("x-simulated-trading", "1")

      credentials.foreach { cred =>
        val sign = signRest(cred.secretKey, isoTs, upperMethod, requestPath, if hasBody then bodyText else "")
        builder.header("OK-ACCESS-KEY", cred.apiKey)
        builder.header("OK-ACCESS-SIGN", sign)
        builder.header("OK-ACCESS-TIMESTAMP", isoTs)
        builder.header("OK-ACCESS-PASSPHRASE", cred.passphrase)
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

      // Clock skew auto-sync on 50112
      if topCode == "50112" && !resyncedClock then
        syncServerTime(cfg) *> (
          if upperMethod == "GET" then
            executeWithRetry(
              cfg, upperMethod, requestPath, fullUrl, extraHeaders, bodyText, hasBody,
              credentials, simulated, timeoutMs, checkSingleItemCode, attempt, resyncedClock = true
            )
          else
            IO.raiseError(OkxFailure("okx_unauthenticated", s"OKX timestamp skew detected and calibrated (code 50112: $topMsg); please retry the request"))
        )
      // Rate limit retry on idempotent GET
      else if (status == 429 || topCode == "50011") && upperMethod == "GET" && attempt < 2 && cfg.maxRateLimitWaitMs >= 500 then
        val waitMs = math.min(cfg.maxRateLimitWaitMs.toLong, 500L * (1L << attempt))
        IO.sleep(waitMs.millis) *> executeWithRetry(
          cfg, upperMethod, requestPath, fullUrl, extraHeaders, bodyText, hasBody,
          credentials, simulated, timeoutMs, checkSingleItemCode, attempt + 1, resyncedClock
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

  /** Subscribe to an OKX v5 WebSocket channel and emit live events as an `fs2.Stream`. */
  def streamChannel(
      channel: String,
      subArgFields: Map[String, String],
      scope: String,
      credentials: Option[OkxCredentials],
      simulated: Boolean
  ): Stream[IO, OkxStreamEvent] =
    Stream.eval(config).flatMap { cfg =>
      val wsUrl = selectWsUrl(cfg, scope, simulated)
      val subArgJson = Json.fromFields(
        (("channel" -> Json.fromString(channel)) +: subArgFields.toVector.filter(_._2.nonEmpty).map((k, v) => k -> Json.fromString(v)))
      )
      val subscribeMsg = Json.obj(
        "op" -> Json.fromString("subscribe"),
        "args" -> Json.arr(subArgJson)
      ).noSpaces

      Stream.resource(openWsSession(cfg, wsUrl, channel, subscribeMsg, credentials)).flatMap { holder =>
        Stream.repeatEval(holder.pollNext).unNoneTerminate
      }
    }

  private def openWsSession(
      cfg: OkxConfig,
      wsUrl: String,
      channel: String,
      subscribeMsg: String,
      credentials: Option[OkxCredentials]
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
          _ <- credentials match
            case None => IO.unit
            case Some(cred) =>
              val tsSec = ((System.currentTimeMillis() + timeOffsetMs.get()) / 1000L).toString
              val sign = signWsLogin(cred.secretKey, tsSec)
              val loginMsg = Json.obj(
                "op" -> Json.fromString("login"),
                "args" -> Json.arr(
                  Json.obj(
                    "apiKey" -> Json.fromString(cred.apiKey),
                    "passphrase" -> Json.fromString(cred.passphrase),
                    "timestamp" -> Json.fromString(tsSec),
                    "sign" -> Json.fromString(sign)
                  )
                )
              ).noSpaces
              sendWsText(ws, sendGate, loginMsg) *>
                IO.fromCompletableFuture(IO.pure(holder.loginFuture))
                  .timeoutTo(15.seconds, IO.raiseError(OkxFailure("okx_timeout", "OKX WebSocket login timed out")))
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
  private val allowedMethods = Set("GET", "POST", "PUT", "DELETE")
  private val isoFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss.SSS'Z'").withZone(ZoneOffset.UTC)

  val privateChannels: Set[String] = Set(
    "account",
    "positions",
    "balance_and_position",
    "orders",
    "liquidation-warning",
    "account-greeks",
    "rfqs",
    "quotes",
    "struc-block-trades",
    "spot-grid-orders-algo",
    "contract-grid-orders-algo",
    "moon-grid-orders-algo"
  )

  val businessPrivateChannels: Set[String] = Set(
    "orders-algo",
    "algo-advance",
    "deposit-info",
    "withdrawal-info",
    "grid-orders-spot",
    "grid-orders-contract",
    "grid-orders-moon",
    "grid-positions",
    "grid-sub-orders",
    "algo-recurring-buy"
  )

  def inferScopeAndAuth(channel: String, explicitScope: Option[String]): Either[OkxFailure, (String, Boolean)] =
    val ch = Option(channel).map(_.trim).getOrElse("")
    if ch.isEmpty then Left(OkxFailure("invalid_okx", "channel must not be blank"))
    else
      val normScope = explicitScope.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).getOrElse("auto")
      normScope match
        case "public"   => Right(("public", false))
        case "private"  => Right(("private", true))
        case "business" => Right(("business", businessPrivateChannels.contains(ch)))
        case "auto" =>
          if privateChannels.contains(ch) then Right(("private", true))
          else if businessPrivateChannels.contains(ch) then Right(("business", true))
          else if ch.startsWith("candle") || ch.startsWith("index-candle") || ch.startsWith("mark-price-candle") ||
            ch == "trades-all" || ch.startsWith("sprd-") then Right(("business", false))
          else Right(("public", false))
        case other =>
          Left(OkxFailure("invalid_okx", s"Unsupported stream scope '$other' (expected auto, public, private or business)"))

  def selectWsUrl(cfg: OkxConfig, scope: String, simulated: Boolean): String =
    (scope, simulated) match
      case ("private", true)   => cfg.wsSimulatedPrivateUrl
      case ("private", false)  => cfg.wsPrivateUrl
      case ("business", true)  => cfg.wsSimulatedBusinessUrl
      case ("business", false) => cfg.wsBusinessUrl
      case (_, true)           => cfg.wsSimulatedPublicUrl
      case (_, false)          => cfg.wsPublicUrl

  def resource(config: IO[OkxConfig]): Resource[IO, OkxClient] =
    Resource.make(
      IO(new OkxClient(config, new AtomicReference[(String, HttpClient)](null), new AtomicLong(0L)))
    )(_.shutdown)

  def formatIsoTimestamp(epochMillis: Long): String =
    isoFormatter.format(Instant.ofEpochMilli(epochMillis))

  def signHmacSha256Base64(secretKey: String, message: String): String =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(secretKey.getBytes(UTF_8), "HmacSHA256"))
    Base64.getEncoder.encodeToString(mac.doFinal(message.getBytes(UTF_8)))

  def signRest(secretKey: String, timestamp: String, upperMethod: String, requestPathWithQuery: String, body: String): String =
    signHmacSha256Base64(secretKey, s"$timestamp$upperMethod$requestPathWithQuery$body")

  def signWsLogin(secretKey: String, timestampSec: String): String =
    signHmacSha256Base64(secretKey, s"${timestampSec}GET/users/self/verify")

  def maskApiKey(apiKey: String): String =
    val clean = Option(apiKey).map(_.trim).getOrElse("")
    if clean.length <= 8 then "***"
    else s"${clean.take(4)}...${clean.takeRight(4)}"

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
    "50101", "50102", "50103", "50104", "50105", "50111", "50112", "50113", "50119",
    "60001", "60002", "60003", "60004", "60005", "60006", "60007", "60008", "60009", "60024"
  )

  private val forbiddenCodes: Set[String] = Set(
    "50100", "50110", "50120", "51020", "58102"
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
    val detail =
      if code.nonEmpty && msg.nonEmpty then s"OKX error $code ($context): $msg"
      else if msg.nonEmpty then s"OKX error ($context): $msg"
      else s"OKX HTTP $status ($context): ${json.noSpaces.take(240)}"

    if status == 429 || rateLimitCodes.contains(code) then OkxFailure("okx_rate_limited", detail)
    else if status == 401 || unauthCodes.contains(code) then OkxFailure("okx_unauthenticated", detail)
    else if status == 403 || forbiddenCodes.contains(code) then OkxFailure("okx_forbidden", detail)
    else if status == 404 || notFoundCodes.contains(code) then OkxFailure("okx_not_found", detail)
    else if status == 409 || conflictCodes.contains(code) then OkxFailure("okx_conflict", detail)
    else if status == 504 || timeoutCodes.contains(code) then OkxFailure("okx_timeout", detail)
    else if status >= 500 || upstreamCodes.contains(code) then OkxFailure("okx_upstream", detail)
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
    val loginFuture: CompletableFuture[Unit] = new CompletableFuture[Unit]()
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
        loginFuture.completeExceptionally(OkxFailure("okx_upstream", "OKX WebSocket session closed"))
        subFuture.completeExceptionally(OkxFailure("okx_upstream", "OKX WebSocket session closed"))
        enqueue(Right(None))

    private def failSession(err: OkxFailure): Unit =
      if closing.compareAndSet(false, true) then
        loginFuture.completeExceptionally(err)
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
            case Some("login") =>
              val code = cur.get[String]("code").toOption.getOrElse("0")
              val msg = cur.get[String]("msg").toOption.getOrElse("")
              if code == "0" then
                loginFuture.complete(())
              else
                loginFuture.completeExceptionally(classifyOkxError(401, code, msg, json, "ws login"))
            case Some("subscribe") =>
              subFuture.complete(())
            case Some("error") =>
              val code = cur.get[String]("code").toOption.getOrElse("")
              val msg = cur.get[String]("msg").toOption.getOrElse("WebSocket error")
              val err = classifyOkxError(400, code, msg, json, "ws")
              loginFuture.completeExceptionally(err)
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
        loginFuture.completeExceptionally(err)
        subFuture.completeExceptionally(err)
        enqueue(Right(None))
      CompletableFuture.completedFuture(null)

    override def onError(ws: WebSocket, error: Throwable): Unit =
      failSession(OkxFailure("okx_upstream", s"OKX WebSocket error: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}"))
