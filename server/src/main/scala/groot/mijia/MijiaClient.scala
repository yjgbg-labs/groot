package groot.mijia

import cats.effect.{IO, Resource}
import framework.validation.Contracts
import io.circe.Json
import io.circe.parser.parse as parseJson
import java.io.{ByteArrayOutputStream, InputStream}
import java.net.{InetSocketAddress, ProxySelector, URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse, HttpTimeoutException}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration as JDuration
import java.util.Locale
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.TimeoutException
import scala.jdk.CollectionConverters.*

final case class QrLoginChallenge(
    loginUrl: String,
    qrImageUrl: String,
    longPollingUrl: String,
    timeoutSec: Int,
    qrAscii: Option[String],
    cookies: Map[String, String],
    agent: String,
    deviceId: String
)

final case class PassportAuthTokens(
    userId: String,
    cUserId: Option[String],
    passToken: Option[String],
    ssecurity: String,
    serviceToken: String
)

final class MijiaClient private (
    val config: IO[MijiaConfig],
    cachedClient: AtomicReference[(String, HttpClient)]
):
  import MijiaClient.*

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
              throw MijiaFailure("invalid_mijia", s"Proxy URL has no host: $normalized")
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

  private[mijia] def shutdown: IO[Unit] = IO.blocking {
    cachedClient.synchronized {
      val prev = cachedClient.getAndSet(null)
      if prev != null then
        try prev._2.shutdownNow()
        catch case _: Throwable => ()
    }
  }

  private def sendRaw(
      cfg: MijiaConfig,
      method: String,
      url: String,
      headers: Map[String, String] = Map.empty,
      cookies: Map[String, String] = Map.empty,
      formBody: Option[String] = None,
      timeoutOverrideMs: Option[Long] = None
  ): IO[RawHttpResponse] =
    val timeoutMs = timeoutOverrideMs.getOrElse(Contracts.parseDuration(cfg.timeout).toMillis.max(1000L))
    clientFor(cfg.proxyUrl).flatMap { hc =>
      IO.blocking {
        val builder = HttpRequest.newBuilder(URI.create(url))
          .timeout(JDuration.ofMillis(timeoutMs))

        headers.foreach((k, v) => builder.header(k, v))
        val nonEmptyCookies = cookies.filter((k, v) => k.nonEmpty && v != null && v.nonEmpty)
        if nonEmptyCookies.nonEmpty then
          builder.header("Cookie", nonEmptyCookies.map((k, v) => s"$k=$v").mkString("; "))

        val mUpper = method.trim.toUpperCase(Locale.ROOT)
        formBody match
          case Some(bodyStr) =>
            if !headers.keys.exists(_.equalsIgnoreCase("Content-Type")) then
              builder.header("Content-Type", "application/x-www-form-urlencoded")
            builder.method(mUpper, HttpRequest.BodyPublishers.ofString(bodyStr, UTF_8))
          case None =>
            if mUpper == "POST" then
              if !headers.keys.exists(_.equalsIgnoreCase("Content-Type")) then
                builder.header("Content-Type", "application/x-www-form-urlencoded")
              builder.POST(HttpRequest.BodyPublishers.noBody())
            else
              builder.method(mUpper, HttpRequest.BodyPublishers.noBody())

        val resp =
          try hc.send(builder.build(), HttpResponse.BodyHandlers.ofInputStream())
          catch
            case _: HttpTimeoutException =>
              throw MijiaFailure("mijia_timeout", s"Mijia request timed out: $mUpper $url")
            case e: InterruptedException =>
              Thread.currentThread().interrupt()
              throw e
            case e: Throwable =>
              throw MijiaFailure("mijia_upstream", s"Mijia HTTP transport error ($mUpper $url): ${e.getMessage}")

        val bytes = readBounded(resp.body(), cfg.maxJsonBytes)
        val hdrs = resp.headers().map().asScala.toMap.map((k, vs) => k.toLowerCase(Locale.ROOT) -> vs.asScala.toVector)
        val parsedCookies = extractSetCookies(hdrs.getOrElse("set-cookie", Vector.empty))
        RawHttpResponse(resp.statusCode(), hdrs, parsedCookies, bytes)
      }.recoverWith {
        case _: TimeoutException =>
          IO.raiseError(MijiaFailure("mijia_timeout", s"Mijia request timed out: $method $url"))
      }
    }

  private def followStsForServiceToken(
      cfg: MijiaConfig,
      initialUrl: String,
      baseCookies: Map[String, String],
      agent: String
  ): IO[(String, Map[String, String])] =
    def step(url: String, accCookies: Map[String, String], hopsLeft: Int): IO[(String, Map[String, String])] =
      if hopsLeft <= 0 then IO.raiseError(MijiaFailure("mijia_unauthenticated", "STS redirect chain exceeded maximum hops without issuing serviceToken"))
      else
        sendRaw(
          cfg,
          "GET",
          url,
          headers = Map("User-Agent" -> agent, "Content-Type" -> "application/x-www-form-urlencoded"),
          cookies = accCookies
        ).flatMap { resp =>
          val merged = accCookies ++ resp.setCookies
          merged.get("serviceToken").filter(_.nonEmpty) match
            case Some(tok) => IO.pure((tok, merged))
            case None =>
              resp.headers.get("location").flatMap(_.headOption).filter(_.nonEmpty) match
                case Some(nextLoc) if resp.status >= 300 && resp.status < 400 =>
                  val resolved = URI.create(url).resolve(nextLoc).toString
                  step(resolved, merged, hopsLeft - 1)
                case _ =>
                  IO.raiseError(
                    MijiaFailure("mijia_unauthenticated", s"Xiaomi STS callback did not return serviceToken (HTTP ${resp.status})")
                  )
        }
    step(initialUrl, baseCookies, 5)

  def startQrLogin: IO[QrLoginChallenge] =
    for
      cfg <- config
      nowMs <- IO.realTimeInstant.map(_.toEpochMilli)
      agent = MijiaCrypto.randomAgent()
      deviceId = MijiaCrypto.randomDeviceId()
      base = cfg.accountBase.trim.stripSuffix("/")
      initCookies = Map("sdkVersion" -> SdkVersion, "deviceId" -> deviceId)
      query = encodeForm(
        Vector(
          "_qrsize" -> "240",
          "qs" -> "?sid=xiaomiio&_json=true",
          "callback" -> "https://sts.api.io.mi.com/sts",
          "_hasLogo" -> "false",
          "sid" -> SidIot,
          "serviceParam" -> "",
          "_locale" -> "zh_CN",
          "_dc" -> nowMs.toString
        )
      )
      resp <- sendRaw(
        cfg,
        "GET",
        s"$base/longPolling/loginUrl?$query",
        headers = Map("User-Agent" -> agent),
        cookies = initCookies
      )
      _ <- if resp.status != 200 then
        IO.raiseError(MijiaFailure("mijia_upstream", s"Xiaomi QR loginUrl failed with HTTP ${resp.status}"))
      else IO.unit
      json <- parseStrippedJson(resp.utf8Body)
      c = json.hcursor
      qrUrl <- IO.fromEither(c.get[String]("qr")).adaptError(_ => MijiaFailure("mijia_upstream", "Missing 'qr' in loginUrl response"))
      loginUrl <- IO.fromEither(c.get[String]("loginUrl")).adaptError(_ => MijiaFailure("mijia_upstream", "Missing 'loginUrl' in loginUrl response"))
      lpUrl <- IO.fromEither(c.get[String]("lp")).adaptError(_ => MijiaFailure("mijia_upstream", "Missing 'lp' in loginUrl response"))
      timeoutSec = c.get[Int]("timeout").getOrElse(300).max(30).min(600)
      mergedCookies = initCookies ++ resp.setCookies
      qrAscii <- sendRaw(cfg, "GET", qrUrl, headers = Map("User-Agent" -> agent), cookies = mergedCookies)
        .map(imgResp => if imgResp.status == 200 then MijiaCrypto.renderQrPngToUtf8(imgResp.bytes) else None)
        .handleError(_ => None)
    yield QrLoginChallenge(
      loginUrl = loginUrl,
      qrImageUrl = qrUrl,
      longPollingUrl = lpUrl,
      timeoutSec = timeoutSec,
      qrAscii = qrAscii,
      cookies = mergedCookies,
      agent = agent,
      deviceId = deviceId
    )

  /** Poll Xiaomi's long-polling endpoint once (`12s` window). Returns `None` if user hasn't scanned yet. */
  def pollQrOnce(challenge: QrLoginChallenge): IO[Option[PassportAuthTokens]] =
    config.flatMap { cfg =>
      sendRaw(
        cfg,
        "GET",
        challenge.longPollingUrl,
        headers = Map("User-Agent" -> challenge.agent),
        cookies = challenge.cookies,
        timeoutOverrideMs = Some(12000L)
      ).attempt.flatMap {
        case Left(MijiaFailure("mijia_timeout", _)) =>
          IO.pure(None)
        case Left(err) =>
          IO.raiseError(err)
        case Right(resp) if resp.status != 200 =>
          IO.pure(None)
        case Right(resp) =>
          val stripped = MijiaCrypto.stripJsonPrefix(resp.utf8Body)
          if stripped.isEmpty then IO.pure(None)
          else
            for
              json <- parseStrippedJson(stripped)
              c = json.hcursor
              userId <- c.get[Long]("userId").map(_.toString).orElse(c.get[String]("userId")) match
                case Right(uid) if uid.nonEmpty => IO.pure(uid)
                case _ => IO.raiseError(MijiaFailure("mijia_upstream", "Missing userId in QR long-polling response"))
              ssecurity <- IO.fromEither(c.get[String]("ssecurity")).adaptError(_ => MijiaFailure("mijia_upstream", "Missing ssecurity in QR response"))
              location <- IO.fromEither(c.get[String]("location")).adaptError(_ => MijiaFailure("mijia_upstream", "Missing STS location in QR response"))
              cUserId = c.get[String]("cUserId").toOption.map(_.trim).filter(_.nonEmpty)
              passToken = c.get[String]("passToken").toOption.map(_.trim).filter(_.nonEmpty)
              baseCookies = challenge.cookies ++ resp.setCookies ++ Map("userId" -> userId) ++
                cUserId.map("cUserId" -> _) ++ passToken.map("passToken" -> _)
              (serviceToken, finalCookies) <- followStsForServiceToken(cfg, location, baseCookies, challenge.agent)
            yield Some(
              PassportAuthTokens(
                userId = userId,
                cUserId = cUserId.orElse(finalCookies.get("cUserId")),
                passToken = passToken.orElse(finalCookies.get("passToken")),
                ssecurity = ssecurity,
                serviceToken = serviceToken
              )
            )
      }
    }

  def exchangePassToken(
      userId: String,
      cUserId: Option[String],
      passToken: String,
      sid: String,
      deviceId: String,
      agent: String
  ): IO[PassportAuthTokens] =
    for
      cfg <- config
      base = cfg.accountBase.trim.stripSuffix("/")
      cookies = Map(
        "sdkVersion" -> SdkVersion,
        "deviceId" -> deviceId,
        "userId" -> userId.trim,
        "passToken" -> passToken.trim
      ) ++ cUserId.map(_.trim).filter(_.nonEmpty).map("cUserId" -> _)
      query = encodeForm(Vector("sid" -> sid, "_json" -> "true"))
      resp <- sendRaw(
        cfg,
        "GET",
        s"$base/pass/serviceLogin?$query",
        headers = Map("User-Agent" -> agent, "Content-Type" -> "application/x-www-form-urlencoded"),
        cookies = cookies
      )
      json <- parseStrippedJson(resp.utf8Body)
      c = json.hcursor
      code = c.get[Int]("code").getOrElse(-1)
      locationOpt = c.get[String]("location").toOption.map(_.trim).filter(_.nonEmpty)
      ssecOpt = c.get[String]("ssecurity").toOption.map(_.trim).filter(_.nonEmpty)
      _ <- if code != 0 || locationOpt.isEmpty || ssecOpt.isEmpty then
        val desc = c.get[String]("desc").orElse(c.get[String]("description")).getOrElse(s"code=$code")
        IO.raiseError(MijiaFailure("mijia_unauthenticated", s"Xiaomi passToken exchange for sid='$sid' failed ($desc); please run 'groot mijia login'"))
      else IO.unit
      nextUserId = c.get[Long]("userId").map(_.toString).orElse(c.get[String]("userId")).getOrElse(userId.trim)
      nextCUserId = c.get[String]("cUserId").toOption.map(_.trim).filter(_.nonEmpty).orElse(cUserId)
      rotatedPass = c.get[String]("passToken").toOption.map(_.trim).filter(_.nonEmpty)
      mergedCookies = cookies ++ resp.setCookies ++ Map("userId" -> nextUserId) ++ nextCUserId.map("cUserId" -> _)
      (serviceToken, finalCookies) <- followStsForServiceToken(cfg, locationOpt.get, mergedCookies, agent)
    yield PassportAuthTokens(
      userId = nextUserId,
      cUserId = nextCUserId.orElse(finalCookies.get("cUserId")),
      passToken = rotatedPass,
      ssecurity = ssecOpt.get,
      serviceToken = serviceToken
    )

  def callEncrypted(
      domain: String,
      region: String,
      method: String,
      path: String,
      dataObj: Option[Json],
      signPathOverride: Option[String],
      session: StoredDomainSession,
      userId: String,
      cUserId: Option[String],
      agent: String
  ): IO[(Int, Json)] =
    for
      cfg <- config
      nowMs <- IO.realTimeInstant.map(_.toEpochMilli)
      normDomain = domain.trim.toLowerCase(Locale.ROOT)
      normRegion = normalizeRegion(region)
      mUpper = method.trim.toUpperCase(Locale.ROOT)
      _ <- if mUpper != "GET" && mUpper != "POST" then
        IO.raiseError(MijiaFailure("invalid_mijia", s"Unsupported HTTP method '$method' (expected GET or POST)"))
      else IO.unit
      (baseUrl, wirePath, signingPath, cookies, headers, includeSsec, sharedStream) <- normDomain match
        case "iot" =>
          val sub = "/" + path.trim.stripPrefix("/").stripPrefix("app/")
          val bUrl = resolveIotBase(cfg, normRegion)
          val sPath = signPathOverride.map(_.trim).filter(_.nonEmpty).getOrElse(sub)
          val ck = Map(
            "userId" -> userId,
            "serviceToken" -> session.serviceToken,
            "yetAnotherServiceToken" -> session.serviceToken,
            "locale" -> "zh_CN",
            "timezone" -> "GMT+08:00",
            "is_daylight" -> "0",
            "dst_offset" -> "0",
            "channel" -> "MI_APP_STORE"
          )
          val hdrs = Map(
            "Accept-Encoding" -> "identity",
            "User-Agent" -> agent,
            "x-xiaomi-protocal-flag-cli" -> "PROTOCAL-HTTP2",
            "MIOT-ENCRYPT-ALGORITHM" -> "ENCRYPT-RC4"
          )
          IO.pure((bUrl, sub, sPath, ck, hdrs, true, false))

        case "health" =>
          val clean = path.trim.stripPrefix("/").stripPrefix("app/v1/")
          val wPath = s"/app/v1/$clean"
          val sPath = signPathOverride.map(_.trim).filter(_.nonEmpty).getOrElse(wPath)
          val cu = session.cUserId.orElse(cUserId).getOrElse(userId)
          val ck = Map("cUserId" -> cu, "serviceToken" -> session.serviceToken, "locale" -> "zh_cn")
          val hdrs = Map("Accept-Encoding" -> "identity", "User-Agent" -> HealthUserAgent)
          IO.pure((resolveHealthBase(cfg, normRegion), wPath, sPath, ck, hdrs, false, true))

        case "healthapp" =>
          val clean = path.trim.stripPrefix("/").stripPrefix("healthapp/")
          val wPath = s"/healthapp/$clean"
          val sPath = signPathOverride.map(_.trim).filter(_.nonEmpty).getOrElse(s"/$clean")
          val cu = session.cUserId.orElse(cUserId).getOrElse(userId)
          val ck = Map("cUserId" -> cu, "serviceToken" -> session.serviceToken, "locale" -> "zh_cn")
          val hdrs = Map("Accept-Encoding" -> "identity", "User-Agent" -> HealthUserAgent)
          IO.pure((resolveHealthBase(cfg, normRegion), wPath, sPath, ck, hdrs, false, true))

        case other =>
          IO.raiseError(MijiaFailure("invalid_mijia", s"Unknown Mijia domain '$other' (expected 'iot', 'health' or 'healthapp')"))

      plainParams = dataObj match
        case Some(j) => Map("data" -> j.noSpaces)
        case None    => Map.empty[String, String]
      nonce = MijiaCrypto.generateNonce(nowMs)
      signedPairs = MijiaCrypto.signEncryptedParams(
        method = mUpper,
        signingPath = signingPath,
        plainParams = plainParams,
        nonceB64 = nonce,
        ssecurityB64 = session.ssecurity,
        includeSsecurityParam = includeSsec,
        sharedStream = sharedStream
      )
      encodedPairs = encodeForm(signedPairs)
      (targetUrl, formOpt) =
        if mUpper == "GET" then (s"$baseUrl$wirePath?$encodedPairs", None)
        else (s"$baseUrl$wirePath", Some(encodedPairs))

      resp <- sendRaw(cfg, mUpper, targetUrl, headers = headers, cookies = cookies, formBody = formOpt)
      decodedJson <- handleEncryptedResponse(resp, nonce, session.ssecurity)
    yield (resp.status, decodedJson)

  def fetchMiotSpecInstance(specTypeUrn: String): IO[Json] =
    for
      cfg <- config
      base = cfg.specBase.trim.stripSuffix("/")
      q = encodeForm(Vector("type" -> specTypeUrn.trim))
      resp <- sendRaw(cfg, "GET", s"$base/miot-spec-v2/instance?$q", headers = Map("Accept" -> "application/json"))
      _ <- if resp.status == 404 then IO.raiseError(MijiaFailure("mijia_not_found", s"MIoT spec not found: $specTypeUrn"))
      else if resp.status != 200 then IO.raiseError(MijiaFailure("mijia_upstream", s"miot-spec.org returned HTTP ${resp.status}"))
      else IO.unit
      json <- IO.fromEither(parseJson(resp.utf8Body)).adaptError(e => MijiaFailure("mijia_upstream", s"Invalid MIoT spec JSON: ${e.getMessage}"))
    yield json

  def resolveLatestSpecUrnForModel(model: String): IO[String] =
    for
      cfg <- config
      base = cfg.specBase.trim.stripSuffix("/")
      resp <- sendRaw(cfg, "GET", s"$base/miot-spec-v2/instances?status=released", headers = Map("Accept" -> "application/json"))
      _ <- if resp.status != 200 then IO.raiseError(MijiaFailure("mijia_upstream", s"miot-spec.org instances returned HTTP ${resp.status}"))
      else IO.unit
      json <- IO.fromEither(parseJson(resp.utf8Body)).adaptError(e => MijiaFailure("mijia_upstream", s"Invalid instances JSON: ${e.getMessage}"))
      instances = json.hcursor.downField("instances").focus.flatMap(_.asArray).getOrElse(Vector.empty)
      targetModel = model.trim
      matched = instances
        .filter(_.hcursor.get[String]("model").toOption.contains(targetModel))
        .sortBy(j => j.hcursor.get[Int]("version").getOrElse(0))
        .lastOption
        .flatMap(_.hcursor.get[String]("type").toOption)
      urn <- matched match
        case Some(u) => IO.pure(u)
        case None    => IO.raiseError(MijiaFailure("mijia_not_found", s"No released MIoT spec found for model '$targetModel'"))
    yield urn

object MijiaClient:
  val SidIot = "xiaomiio"
  val SidHealth = "miothealth"
  val SdkVersion = "accountsdk-18.8.15"
  val HealthUserAgent = "MiFit/3.59.0 (Linux; U; Android 14; zh_CN) AppleWebKit/537.36 Chrome/120.0 Mobile Safari/537.36"
  val SupportedRegions: Set[String] = Set("cn", "de", "us", "sg", "ru", "i2")

  private final case class RawHttpResponse(
      status: Int,
      headers: Map[String, Vector[String]],
      setCookies: Map[String, String],
      bytes: Array[Byte]
  ):
    def utf8Body: String = new String(bytes, UTF_8)

  def resource(config: IO[MijiaConfig]): Resource[IO, MijiaClient] =
    Resource.make(IO(new MijiaClient(config, new AtomicReference[(String, HttpClient)](null))))(_.shutdown)

  def normalizeRegion(raw: String): String =
    val clean = raw.trim.toLowerCase(Locale.ROOT)
    if SupportedRegions.contains(clean) then clean
    else throw MijiaFailure("invalid_mijia", s"Unsupported Xiaomi Cloud region '$raw' (expected one of: cn, de, us, sg, ru, i2)")

  def resolveIotBase(cfg: MijiaConfig, region: String): String =
    val base = cfg.iotBase.trim.stripSuffix("/")
    if base == "https://api.io.mi.com/app" && region != "cn" then s"https://$region.api.io.mi.com/app"
    else base

  def resolveHealthBase(cfg: MijiaConfig, region: String): String =
    val base = cfg.healthBase.trim.stripSuffix("/")
    if base == "https://hlth.io.mi.com" && region != "cn" then s"https://$region.hlth.io.mi.com"
    else base

  def encodeForm(pairs: Iterable[(String, String)]): String =
    pairs.map((k, v) => s"${URLEncoder.encode(k, UTF_8)}=${URLEncoder.encode(v, UTF_8)}").mkString("&")

  private def extractSetCookies(rawHeaders: Vector[String]): Map[String, String] =
    val builder = Map.newBuilder[String, String]
    rawHeaders.foreach { line =>
      val firstPart = line.takeWhile(_ != ';').trim
      val eqIdx = firstPart.indexOf('=')
      if eqIdx > 0 then
        val name = firstPart.substring(0, eqIdx).trim
        val value = firstPart.substring(eqIdx + 1).trim
        if value.nonEmpty && !value.equalsIgnoreCase("EXPIRED") && !value.equalsIgnoreCase("deleted") then
          builder += (name -> value)
    }
    builder.result()

  private def readBounded(in: InputStream, maxBytes: Int): Array[Byte] =
    try
      val out = new ByteArrayOutputStream()
      val buf = new Array[Byte](8192)
      var total = 0
      var n = in.read(buf)
      while n != -1 do
        total += n
        if total > maxBytes then
          throw MijiaFailure("mijia_limit", s"Mijia response exceeds maxJsonBytes ($maxBytes bytes)")
        out.write(buf, 0, n)
        n = in.read(buf)
      out.toByteArray
    finally
      try in.close()
      catch case _: Throwable => ()

  private def parseStrippedJson(raw: String): IO[Json] =
    IO.fromEither(parseJson(MijiaCrypto.stripJsonPrefix(raw)))
      .adaptError(e => MijiaFailure("mijia_upstream", s"Invalid Xiaomi JSON response: ${e.getMessage}"))

  private def handleEncryptedResponse(resp: RawHttpResponse, nonceB64: String, ssecurityB64: String): IO[Json] =
    val text = resp.utf8Body.trim
    resp.status match
      case 401 | 403 =>
        IO.raiseError(MijiaFailure("mijia_unauthenticated", s"Xiaomi Cloud rejected credentials (HTTP ${resp.status})"))
      case 404 =>
        IO.raiseError(MijiaFailure("mijia_not_found", "Xiaomi Cloud endpoint not found (HTTP 404)"))
      case 429 =>
        IO.raiseError(MijiaFailure("mijia_rate_limited", "Xiaomi Cloud rate limit exceeded (HTTP 429)"))
      case st if st < 200 || st >= 300 =>
        val plainErr = parseJson(text).toOption.flatMap(_.hcursor.get[String]("message").toOption).getOrElse(text.take(200))
        IO.raiseError(MijiaFailure("mijia_upstream", s"Xiaomi Cloud error (HTTP $st): $plainErr"))
      case _ =>
        val jsonEither =
          if text.startsWith("{") || text.startsWith("[") then parseJson(text)
          else
            try parseJson(MijiaCrypto.decryptResponse(text, nonceB64, ssecurityB64))
            catch case e: MijiaFailure => Left(io.circe.ParsingFailure(e.getMessage, e))
        jsonEither match
          case Left(err) =>
            IO.raiseError(MijiaFailure("mijia_upstream", s"Failed to decode Xiaomi Cloud response: ${err.message}"))
          case Right(json) =>
            val code = json.hcursor.get[Int]("code").getOrElse(0)
            if code == 2 || code == 401 then
              val msg = json.hcursor.get[String]("message").getOrElse(s"code=$code")
              IO.raiseError(MijiaFailure("mijia_unauthenticated", s"Xiaomi Cloud session expired ($msg)"))
            else IO.pure(json)
