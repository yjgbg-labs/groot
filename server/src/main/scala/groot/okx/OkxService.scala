package groot.okx

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import framework.rpc.{PlainText, SSE}
import framework.validation.Contracts
import fs2.Stream
import io.circe.{HCursor, Json}
import io.circe.parser.decode
import io.circe.syntax.*
import java.math.RoundingMode
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import java.nio.file.attribute.PosixFilePermissions
import java.time.Instant
import java.util.Locale
import scala.concurrent.duration.*

final class OkxService private (
    stateFile: Path,
    stateRef: Ref[IO, StoredOkxState],
    specCacheRef: Ref[IO, Map[String, (Long, InstrumentSpec)]],
    mutex: Mutex[IO],
    client: OkxClient,
    config: IO[OkxConfig]
):
  import OkxService.*

  private def modifyState(f: StoredOkxState => StoredOkxState): IO[StoredOkxState] =
    mutex.lock.surround {
      for
        cur <- stateRef.get
        next = f(cur)
        _ <- writeDisk(stateFile, next) *> stateRef.set(next)
      yield next
    }

  private def requireSession(
      rawProfile: String,
      simulatedOverride: Option[Boolean] = None
  ): IO[(OkxConfig, StoredOkxProfile, OkxAuthSession)] =
    for
      pName <- validateProfileName(rawProfile)
      cfg <- config
      st <- stateRef.get
      initialProf <- st.profiles.find(_.name == pName) match
        case Some(p) => IO.pure(p)
        case None =>
          if st.profiles.isEmpty then
            IO.raiseError(OkxFailure("okx_unauthenticated", s"OKX profile '$pName' not found (no profiles logged in; run 'groot okx login --profile $pName' in terminal)"))
          else
            IO.raiseError(OkxFailure("okx_unauthenticated", s"OKX profile '$pName' not found (available: ${st.profiles.map(_.name).mkString(", ")})"))
      sim = simulatedOverride.getOrElse(initialProf.simulated)
      profAndCreds <-
        if initialProf.resolvedAuthType == "api_key" then
          (
            cleanOpt(initialProf.apiKey),
            cleanOpt(initialProf.secretKey),
            cleanOpt(initialProf.passphrase)
          ) match
            case (Some(ak), Some(sk), Some(pp)) =>
              IO.pure((initialProf, OkxCredentials.ApiKeyHmac(ak, sk, pp)))
            case _ =>
              IO.raiseError(OkxFailure("okx_unauthenticated", s"OKX API key profile '$pName' is missing apiKey/secretKey/passphrase; re-run login for '$pName'"))
        else
          for
            nowSec <- IO.realTimeInstant.map(_.getEpochSecond)
            prof <-
              if needsRefresh(initialProf, nowSec) then refreshProfileLocked(pName, nowSec)
              else IO.pure(initialProf)
            at <- cleanOpt(prof.accessToken) match
              case Some(tok) => IO.pure(tok)
              case None      => IO.raiseError(OkxFailure("okx_unauthenticated", s"OKX OAuth profile '$pName' has no access token; re-run 'groot okx login --profile $pName'"))
          yield (prof, OkxCredentials.OAuthBearer(at))
      (prof, creds) = profAndCreds
    yield (cfg, prof, OkxAuthSession(creds, sim))

  private def needsRefresh(prof: StoredOkxProfile, nowEpochSec: Long): Boolean =
    prof.resolvedAuthType == "oauth" &&
      prof.refreshToken.exists(_.nonEmpty) &&
      prof.expiresAtEpochSec.exists(exp => nowEpochSec + 300L >= exp)

  private def refreshProfileLocked(profileName: String, nowEpochSec: Long): IO[StoredOkxProfile] =
    mutex.lock.surround {
      for
        cur <- stateRef.get
        prof <- cur.profiles.find(_.name == profileName) match
          case Some(p) => IO.pure(p)
          case None    => IO.raiseError(OkxFailure("okx_unauthenticated", s"OKX profile '$profileName' not found"))
        updatedProf <-
          if !needsRefresh(prof, nowEpochSec) then IO.pure(prof)
          else
            (cleanOpt(prof.clientId), prof.refreshToken.filter(_.nonEmpty)) match
              case (Some(cid), Some(rt)) =>
                for
                  tokenSet <- client.refreshOAuthToken(cid, prof.clientSecret, rt)
                  refreshedNow <- IO.realTimeInstant
                  nextProf = prof.copy(
                    accessToken = Some(tokenSet.accessToken),
                    refreshToken = tokenSet.refreshToken.orElse(prof.refreshToken),
                    expiresAtEpochSec = Some(refreshedNow.getEpochSecond + tokenSet.expiresInSec),
                    scopes = if tokenSet.scopes.nonEmpty then tokenSet.scopes else prof.scopes,
                    updatedAt = Some(refreshedNow.toString)
                  )
                  nextState = cur.copy(
                    profiles = cur.profiles.filterNot(_.name == profileName).appended(nextProf).sortBy(_.name),
                    updatedAt = Some(refreshedNow.toString)
                  )
                  _ <- writeDisk(stateFile, nextState) *> stateRef.set(nextState)
                yield nextProf
              case _ => IO.pure(prof)
      yield updatedProf
    }

  private def enforceTradePolicy(cfg: OkxConfig, simulated: Boolean, action: String): IO[Unit] =
    cfg.tradePolicy.trim.toLowerCase(Locale.ROOT) match
      case "readonly" =>
        IO.raiseError(OkxFailure("okx_forbidden", s"OKX $action blocked: okx.tradePolicy is 'readonly' in application.conf"))
      case "simulated-only" if !simulated =>
        IO.raiseError(OkxFailure("okx_forbidden", s"OKX live $action blocked: okx.tradePolicy is 'simulated-only' in application.conf"))
      case _ =>
        IO.unit

  // --- OAuth Device Code Login & Profile Management ---

  private def ensureOAuthClient(apiBaseKey: String, forceNew: Boolean = false): IO[OAuthClientRegistration] =
    for
      st <- stateRef.get
      reg <- (if forceNew then None else st.oauthClients.get(apiBaseKey)) match
        case Some(existing) => IO.pure(existing)
        case None =>
          for
            created <- client.registerOAuthClient
            now <- IO.realTimeInstant
            _ <- modifyState(prev =>
              prev.copy(
                oauthClients = prev.oauthClients.updated(apiBaseKey, created),
                updatedAt = Some(now.toString)
              )
            )
          yield created
    yield reg

  def login(
      profileName: String,
      simulated: Boolean = false,
      label: Option[String] = None,
      apiKey: Option[String] = None,
      secretKey: Option[String] = None,
      passphrase: Option[String] = None
  ): IO[SSE[PlainText]] =
    val akOpt = cleanOpt(apiKey)
    val skOpt = cleanOpt(secretKey)
    val ppOpt = cleanOpt(passphrase)
    if akOpt.isDefined || skOpt.isDefined || ppOpt.isDefined then
      (akOpt, skOpt, ppOpt) match
        case (Some(ak), Some(sk), Some(pp)) =>
          loginKey(LoginKeyRequest(profileName, ak, sk, pp, simulated, label)).map { res =>
            SSE(
              Stream.emit(
                PlainText(
                  s"✓ Logged in to OKX profile '${res.profile}' via API Key (uid=${res.uid}, mode=${res.acctMode}, perm=${res.perm}, simulated=${res.simulated})"
                )
              )
            )
          }
        case _ =>
          IO.raiseError(
            OkxFailure("invalid_okx", "API Key login requires all three of --apiKey, --secretKey and --passphrase (or omit all three for browser OAuth Device Flow)")
          )
    else
      for
        pName <- validateProfileName(profileName)
        cfg <- config
        baseKey = cfg.apiBase.trim.stripSuffix("/").toLowerCase(Locale.ROOT)
        reg0 <- ensureOAuthClient(baseKey, forceNew = false)
        regAndChallenge <- client.startDeviceAuthorization(reg0.clientId, OkxClient.defaultOAuthScopes)
          .map(ch => (reg0, ch))
          .recoverWith { case _: OkxFailure =>
            ensureOAuthClient(baseKey, forceNew = true).flatMap { freshReg =>
              client.startDeviceAuthorization(freshReg.clientId, OkxClient.defaultOAuthScopes).map(ch => (freshReg, ch))
            }
          }
        (reg, challenge) = regAndChallenge
        promptStream = Stream.emits(
          List(
            s"! One-time device code: ${challenge.userCode}",
            s"Open ${challenge.verificationUrl} in your browser to authorize",
            s"Waiting for authorization for profile '$pName' (expires in ${challenge.expiresIn}s, Ctrl+C to cancel)..."
          )
        )
        finishStream = Stream.eval {
          (for
            start <- IO.realTimeInstant
            deadline = start.plusSeconds(challenge.expiresIn.toLong)
            tokens <- pollUntilAuthorized(reg, challenge.deviceCode, challenge.intervalSec.seconds, deadline)
            acctCfg <- fetchAccountConfig(OkxAuthSession.oauth(tokens.accessToken, simulated))
            doneAt <- IO.realTimeInstant
            cleanLabel = label.map(_.trim).filter(_.nonEmpty).orElse(acctCfg.label)
            effectiveScopes = if tokens.scopes.nonEmpty then tokens.scopes else Vector("live:read", "live:trade")
            stored = StoredOkxProfile(
              name = pName,
              authType = Some("oauth"),
              clientId = Some(reg.clientId),
              clientSecret = reg.clientSecret,
              accessToken = Some(tokens.accessToken),
              refreshToken = tokens.refreshToken,
              expiresAtEpochSec = Some(doneAt.getEpochSecond + tokens.expiresInSec),
              scopes = effectiveScopes,
              apiBase = Some(cfg.apiBase),
              simulated = simulated,
              uid = Some(acctCfg.uid),
              mainUid = acctCfg.mainUid,
              acctLv = Some(acctCfg.acctLv),
              acctMode = Some(acctCfg.acctMode),
              posMode = Some(acctCfg.posMode),
              perm = Some(acctCfg.perm),
              label = cleanLabel,
              updatedAt = Some(doneAt.toString)
            )
            _ <- modifyState { prev =>
              val kept = prev.profiles.filterNot(_.name == pName)
              prev.copy(
                profiles = (kept :+ stored).sortBy(_.name),
                updatedAt = Some(doneAt.toString)
              )
            }
          yield s"✓ Logged in to OKX profile '$pName' (uid=${acctCfg.uid}, mode=${acctCfg.acctMode}, simulated=$simulated, scopes=${effectiveScopes.mkString(" ")})")
            .handleError(e => s"✗ ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
        }
      yield SSE((promptStream ++ finishStream).map(PlainText(_)))

  def loginKey(req: LoginKeyRequest): IO[WhoamiResult] =
    for
      pName <- validateProfileName(req.profile)
      ak <- requireNonBlank(req.apiKey, "apiKey")
      sk <- requireNonBlank(req.secretKey, "secretKey")
      pp <- requireNonBlank(req.passphrase, "passphrase")
      cfg <- config
      session = OkxAuthSession.apiKey(ak, sk, pp, req.simulated)
      acctCfg <- fetchAccountConfig(session)
      doneAt <- IO.realTimeInstant
      cleanLabel = cleanOpt(req.label).orElse(acctCfg.label)
      stored = StoredOkxProfile(
        name = pName,
        authType = Some("api_key"),
        apiKey = Some(ak),
        secretKey = Some(sk),
        passphrase = Some(pp),
        apiBase = Some(cfg.apiBase),
        simulated = req.simulated,
        uid = Some(acctCfg.uid),
        mainUid = acctCfg.mainUid,
        acctLv = Some(acctCfg.acctLv),
        acctMode = Some(acctCfg.acctMode),
        posMode = Some(acctCfg.posMode),
        perm = Some(acctCfg.perm),
        label = cleanLabel,
        updatedAt = Some(doneAt.toString)
      )
      _ <- modifyState { prev =>
        val kept = prev.profiles.filterNot(_.name == pName)
        prev.copy(
          profiles = (kept :+ stored).sortBy(_.name),
          updatedAt = Some(doneAt.toString)
        )
      }
    yield WhoamiResult(
      profile = pName,
      authType = "api_key",
      simulated = req.simulated,
      apiBase = cfg.apiBase,
      tradePolicy = cfg.tradePolicy,
      maskedApiKey = Some(maskApiKey(ak)),
      scopes = Vector.empty,
      tokenExpiresAt = None,
      uid = acctCfg.uid,
      mainUid = acctCfg.mainUid,
      acctLv = acctCfg.acctLv,
      acctMode = acctCfg.acctMode,
      posMode = acctCfg.posMode,
      perm = acctCfg.perm,
      kycLv = acctCfg.kycLv,
      label = cleanLabel
    )

  private def pollUntilAuthorized(
      reg: OAuthClientRegistration,
      deviceCode: String,
      interval: FiniteDuration,
      deadline: Instant
  ): IO[OAuthTokenSet] =
    IO.sleep(interval) *> IO.realTimeInstant.flatMap { now =>
      if !now.isBefore(deadline) then
        IO.raiseError(OkxFailure("okx_timeout", "OKX device code expired before authorization completed"))
      else
        client.pollDeviceToken(reg, deviceCode).flatMap {
          case Right(tokens)                 => IO.pure(tokens)
          case Left("slow_down")             => pollUntilAuthorized(reg, deviceCode, interval + 5.seconds, deadline)
          case Left("authorization_pending") => pollUntilAuthorized(reg, deviceCode, interval, deadline)
          case Left(other)                   => IO.raiseError(OkxFailure("okx_unauthenticated", s"Unexpected device flow status: $other"))
        }
    }

  def logout(profileName: String): IO[LogoutResult] =
    for
      pName <- validateProfileName(profileName)
      res <- mutex.lock.surround {
        for
          prev <- stateRef.get
          now <- IO.realTimeInstant
          remaining = prev.profiles.filterNot(_.name == pName)
          wasRemoved = remaining.size < prev.profiles.size
          nextState = prev.copy(
            profiles = remaining,
            updatedAt = Some(now.toString)
          )
          _ <- writeDisk(stateFile, nextState) *> stateRef.set(nextState)
        yield LogoutResult(
          loggedOut = wasRemoved,
          removedProfile = pName,
          remainingProfiles = remaining.map(_.name)
        )
      }
    yield res

  def whoami(profile: String): IO[WhoamiResult] =
    for
      (cfg, prof, session) <- requireSession(profile)
      acctCfg <- fetchAccountConfig(session)
    yield WhoamiResult(
      profile = prof.name,
      authType = prof.resolvedAuthType,
      simulated = prof.simulated,
      apiBase = cfg.apiBase,
      tradePolicy = cfg.tradePolicy,
      maskedApiKey = cleanOpt(prof.apiKey).map(maskApiKey),
      scopes = prof.scopes,
      tokenExpiresAt = prof.expiresAtEpochSec.map(s => Instant.ofEpochSecond(s).toString),
      uid = acctCfg.uid,
      mainUid = acctCfg.mainUid,
      acctLv = acctCfg.acctLv,
      acctMode = acctCfg.acctMode,
      posMode = acctCfg.posMode,
      perm = acctCfg.perm,
      kycLv = acctCfg.kycLv,
      label = prof.label.orElse(acctCfg.label)
    )

  def profileList: IO[Vector[ProfileSummary]] =
    stateRef.get.map(_.profiles.map(toProfileSummary))

  // --- Raw Escape Hatch ---

  def api(req: OkxApiRequest): IO[OkxApiResponse] =
    val upper = Option(req.method).map(_.trim.toUpperCase(Locale.ROOT)).getOrElse("GET")
    val cleanPath = Option(req.path).map(_.trim).getOrElse("")
    val isMutation = upper != "GET" && upper != "HEAD"
    val isUnsupportedWithdrawal =
      cleanPath.startsWith("/api/v5/asset/withdrawal") || cleanPath.startsWith("/api/v5/asset/cancel-withdrawal")
    val isTradeOrAssetMutation =
      isMutation && (
        cleanPath.startsWith("/api/v5/trade/") ||
          cleanPath.startsWith("/api/v5/asset/") ||
          cleanPath.startsWith("/api/v5/account/set-") ||
          cleanPath.startsWith("/api/v5/sprd/") ||
          cleanPath.startsWith("/api/v5/tradingBot/")
      )

    if isUnsupportedWithdrawal then
      IO.raiseError(OkxFailure("invalid_okx", "On-chain withdrawal endpoints are not supported by OKX OAuth device authentication"))
    else
      for
        cfg <- config
        sessionAndSim <-
          if req.auth then
            cleanOpt(req.profile) match
              case None =>
                IO.raiseError(OkxFailure("invalid_okx", "profile must be explicitly specified when auth=true"))
              case Some(pName) =>
                requireSession(pName, req.simulated).map { (_, _, sess) =>
                  (Some(sess), sess.simulated)
                }
          else if cleanOpt(req.profile).isDefined then
            IO.raiseError(OkxFailure("invalid_okx", "Do not specify profile when auth=false"))
          else
            IO.pure((None, req.simulated.getOrElse(false)))
        (sessionOpt, simulated) = sessionAndSim
        _ <- if isTradeOrAssetMutation then enforceTradePolicy(cfg, simulated, s"$upper $cleanPath") else IO.unit
        env <- client.request(
          method = upper,
          path = cleanPath,
          query = req.query,
          headers = req.headers,
          jsonBody = req.body,
          session = sessionOpt,
          simulatedOverride = Some(simulated),
          checkSingleItemCode = false
        )
      yield OkxApiResponse(
        status = env.status,
        code = env.code,
        msg = env.msg,
        data = if req.unwrapData then env.data else env.raw
      )

  // --- Market (Public) ---

  def marketTicker(instId: String): IO[Ticker] =
    for
      id <- normalizeInstId(instId)
      data <- client.getPublic("/api/v5/market/ticker", Map("instId" -> id))
      first <- firstElement(data, s"Ticker not found for '$id'")
    yield parseTicker(first)

  def marketTickers(
      instType: String = "SPOT",
      uly: Option[String] = None,
      instFamily: Option[String] = None,
      quoteCcy: Option[String] = None,
      sortBy: String = "volCcy24h",
      limit: Int = 50
  ): IO[Vector[Ticker]] =
    for
      iType <- normalizeInstType(instType)
      sortField <- normalizeSortBy(sortBy)
      query = optMap(
        "instType" -> Some(iType),
        "uly" -> cleanOpt(uly),
        "instFamily" -> cleanOpt(instFamily)
      )
      data <- client.getPublic("/api/v5/market/tickers", query)
      all = data.asArray.getOrElse(Vector.empty).map(parseTicker)
      quoteFilter = cleanOpt(quoteCcy).map(_.toUpperCase(Locale.ROOT))
      filtered = quoteFilter match
        case None => all
        case Some(q) =>
          all.filter { t =>
            val parts = t.instId.split('-')
            parts.length >= 2 && parts(1).equalsIgnoreCase(q)
          }
      sorted = sortField match
        case "change24hpct" => filtered.sortBy(t => -t.change24hPct.getOrElse(Double.NegativeInfinity))
        case "change24hasc" => filtered.sortBy(t => t.change24hPct.getOrElse(Double.PositiveInfinity))
        case "last"         => filtered.sortBy(t => -bdOrZero(t.last))
        case _              => filtered.sortBy(t => -tickerUsdTurnoverRank(t))
    yield sorted.take(math.max(1, math.min(limit, 500)))

  def marketCandles(
      instId: String,
      bar: String = "1H",
      limit: Int = 100,
      after: Option[String] = None,
      before: Option[String] = None,
      history: Boolean = false
  ): IO[Vector[Candle]] =
    for
      id <- normalizeInstId(instId)
      cleanBar <- requireNonBlank(bar, "bar")
      endpoint = if history then "/api/v5/market/history-candles" else "/api/v5/market/candles"
      cap = math.max(1, math.min(limit, if history then 100 else 300))
      query = optMap(
        "instId" -> Some(id),
        "bar" -> Some(cleanBar),
        "limit" -> Some(cap.toString),
        "after" -> cleanOpt(after),
        "before" -> cleanOpt(before)
      )
      data <- client.getPublic(endpoint, query)
    yield data.asArray.getOrElse(Vector.empty).flatMap(parseCandle)

  def marketOrderbook(instId: String, sz: Int = 20): IO[OrderBook] =
    for
      id <- normalizeInstId(instId)
      cap = math.max(1, math.min(sz, 400))
      data <- client.getPublic("/api/v5/market/books", Map("instId" -> id, "sz" -> cap.toString))
      first <- firstElement(data, s"Order book not found for '$id'")
    yield parseOrderBook(id, first)

  def marketTrades(instId: String, limit: Int = 50): IO[Vector[PublicTrade]] =
    for
      id <- normalizeInstId(instId)
      cap = math.max(1, math.min(limit, 500))
      data <- client.getPublic("/api/v5/market/trades", Map("instId" -> id, "limit" -> cap.toString))
    yield data.asArray.getOrElse(Vector.empty).map(parsePublicTrade)

  // --- Public Derivatives & Specs ---

  def publicInstruments(
      instType: String = "SPOT",
      instId: Option[String] = None,
      uly: Option[String] = None,
      instFamily: Option[String] = None,
      limit: Int = 100
  ): IO[Vector[InstrumentSpec]] =
    for
      iType <- normalizeInstType(instType)
      cleanId = cleanOpt(instId).map(_.toUpperCase(Locale.ROOT))
      query = optMap(
        "instType" -> Some(iType),
        "instId" -> cleanId,
        "uly" -> cleanOpt(uly),
        "instFamily" -> cleanOpt(instFamily)
      )
      data <- client.getPublic("/api/v5/public/instruments", query)
      specs = data.asArray.getOrElse(Vector.empty).map(parseInstrumentSpec)
      nowMs <- IO.realTime.map(_.toMillis)
      _ <- specCacheRef.update { prev =>
        prev ++ specs.map(s => s.instId -> (nowMs, s))
      }
    yield specs.take(math.max(1, math.min(limit, 1000)))

  def publicFundingRate(instId: String, historyLimit: Int = 0): IO[FundingRateInfo] =
    for
      id <- normalizeInstId(instId)
      normalizedSwapId = if id.contains("-SWAP") then id else s"$id-SWAP"
      capHist = math.max(0, math.min(historyLimit, 100))
      (curData, histData) <- (
        client.getPublic("/api/v5/public/funding-rate", Map("instId" -> normalizedSwapId)),
        if capHist > 0 then
          client.getPublic("/api/v5/public/funding-rate-history", Map("instId" -> normalizedSwapId, "limit" -> capHist.toString))
        else IO.pure(Json.arr())
      ).parTupled
      first <- firstElement(curData, s"Funding rate not found for '$normalizedSwapId'")
      hist = histData.asArray.getOrElse(Vector.empty).map { j =>
        val c = j.hcursor
        FundingRateHistoryItem(
          instId = str(c, "instId", normalizedSwapId),
          fundingRate = str(c, "fundingRate"),
          realizedRate = optStr(c, "realizedRate"),
          fundingTime = str(c, "fundingTime")
        )
      }
      c = first.hcursor
    yield FundingRateInfo(
      instId = str(c, "instId", normalizedSwapId),
      instType = str(c, "instType", "SWAP"),
      fundingRate = str(c, "fundingRate"),
      nextFundingRate = optStr(c, "nextFundingRate"),
      fundingTime = str(c, "fundingTime"),
      nextFundingTime = optStr(c, "nextFundingTime"),
      minFundingRate = optStr(c, "minFundingRate"),
      maxFundingRate = optStr(c, "maxFundingRate"),
      settState = optStr(c, "settState"),
      history = hist
    )

  def publicOpenInterest(
      instType: String = "SWAP",
      instId: Option[String] = None,
      uly: Option[String] = None,
      instFamily: Option[String] = None,
      limit: Int = 100
  ): IO[Vector[OpenInterestItem]] =
    for
      iType <- normalizeInstType(instType)
      query = optMap(
        "instType" -> Some(iType),
        "instId" -> cleanOpt(instId).map(_.toUpperCase(Locale.ROOT)),
        "uly" -> cleanOpt(uly),
        "instFamily" -> cleanOpt(instFamily)
      )
      data <- client.getPublic("/api/v5/public/open-interest", query)
      items = data.asArray.getOrElse(Vector.empty).map { j =>
        val c = j.hcursor
        OpenInterestItem(
          instId = str(c, "instId"),
          instType = str(c, "instType", iType),
          oi = str(c, "oi"),
          oiCcy = str(c, "oiCcy"),
          oiUsd = optStr(c, "oiUsd"),
          ts = str(c, "ts")
        )
      }
    yield items.take(math.max(1, math.min(limit, 500)))

  def publicLiquidations(
      instType: String = "SWAP",
      instFamily: Option[String] = None,
      uly: Option[String] = None,
      ccy: Option[String] = None,
      state: String = "filled",
      limit: Int = 50
  ): IO[Vector[LiquidationRecord]] =
    for
      iType <- normalizeInstType(instType)
      cleanFamily = cleanOpt(instFamily).map(normalizeInstFamily)
      cleanUly = cleanOpt(uly).map(_.toUpperCase(Locale.ROOT))
      cleanCcy = cleanOpt(ccy).map(_.toUpperCase(Locale.ROOT))
      defaultFamily =
        if (iType == "SWAP" || iType == "FUTURES" || iType == "OPTION") && cleanFamily.isEmpty && cleanUly.isEmpty then
          Some("BTC-USDT")
        else cleanFamily
      defaultCcy =
        if iType == "MARGIN" && cleanCcy.isEmpty then Some("BTC")
        else cleanCcy
      query = optMap(
        "instType" -> Some(iType),
        "instFamily" -> defaultFamily,
        "uly" -> cleanUly,
        "ccy" -> defaultCcy,
        "state" -> Some(state.trim.toLowerCase(Locale.ROOT)),
        "limit" -> Some(math.max(1, math.min(limit, 100)).toString)
      )
      data <- client.getPublic("/api/v5/public/liquidation-orders", query)
      flattened = data.asArray.getOrElse(Vector.empty).flatMap { outer =>
        val oc = outer.hcursor
        val outerId = str(oc, "instId")
        val outerType = str(oc, "instType", iType)
        val outerUly = optStr(oc, "uly")
        val outerFamily = optStr(oc, "instFamily")
        oc.downField("details").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { d =>
          val dc = d.hcursor
          LiquidationRecord(
            instId = str(dc, "instId", outerId),
            instType = outerType,
            uly = outerUly,
            instFamily = outerFamily,
            side = str(dc, "side"),
            posSide = str(dc, "posSide"),
            bkPx = str(dc, "bkPx"),
            sz = str(dc, "sz"),
            bkLoss = str(dc, "bkLoss"),
            ccy = optStr(dc, "ccy"),
            ts = str(dc, "ts")
          )
        }
      }
    yield flattened.take(math.max(1, math.min(limit, 200)))

  // --- Account (OAuth Bearer — Explicit Profile) ---

  def accountBalance(
      profile: String,
      ccy: Option[String] = None,
      nonZeroOnly: Boolean = true
  ): IO[AccountBalance] =
    for
      (_, _, session) <- requireSession(profile)
      query = optMap("ccy" -> cleanOpt(ccy).map(_.toUpperCase(Locale.ROOT)))
      data <- client.getPrivate(session, "/api/v5/account/balance", query)
      first <- firstElement(data, "OKX returned empty account balance")
      c = first.hcursor
      rawDetails = c.downField("details").focus.flatMap(_.asArray).getOrElse(Vector.empty).map { d =>
        val dc = d.hcursor
        AssetEquity(
          ccy = str(dc, "ccy"),
          eq = str(dc, "eq", "0"),
          eqUsd = str(dc, "eqUsd", "0"),
          cashBal = str(dc, "cashBal", "0"),
          availBal = str(dc, "availBal", "0"),
          availEq = str(dc, "availEq", "0"),
          frozenBal = str(dc, "frozenBal", "0"),
          ordFrozen = str(dc, "ordFrozen", "0"),
          upl = str(dc, "upl", "0")
        )
      }
      details =
        if nonZeroOnly then rawDetails.filter(a => bdOrZero(a.eq) != 0 || bdOrZero(a.cashBal) != 0 || bdOrZero(a.frozenBal) != 0)
        else rawDetails
    yield AccountBalance(
      totalEqUsd = str(c, "totalEq", "0"),
      isoEq = optStr(c, "isoEq"),
      adjEq = optStr(c, "adjEq"),
      availEq = optStr(c, "availEq"),
      ordFroz = optStr(c, "ordFroz"),
      imr = optStr(c, "imr"),
      mmr = optStr(c, "mmr"),
      mgnRatio = optStr(c, "mgnRatio"),
      notionalUsd = optStr(c, "notionalUsd"),
      uTime = str(c, "uTime"),
      details = details
    )

  def accountPositions(
      profile: String,
      instType: Option[String] = None,
      instId: Option[String] = None,
      posId: Option[String] = None
  ): IO[Vector[PositionInfo]] =
    for
      (_, _, session) <- requireSession(profile)
      cleanType <- cleanOpt(instType).traverse(normalizeInstType)
      query = optMap(
        "instType" -> cleanType,
        "instId" -> cleanOpt(instId).map(_.toUpperCase(Locale.ROOT)),
        "posId" -> cleanOpt(posId)
      )
      data <- client.getPrivate(session, "/api/v5/account/positions", query)
    yield data.asArray.getOrElse(Vector.empty).map(parsePosition)

  def accountBills(
      profile: String,
      instType: Option[String] = None,
      ccy: Option[String] = None,
      mgnMode: Option[String] = None,
      billType: Option[String] = None,
      limit: Int = 50
  ): IO[Vector[AccountBill]] =
    for
      (_, _, session) <- requireSession(profile)
      cleanType <- cleanOpt(instType).traverse(normalizeInstType)
      cap = math.max(1, math.min(limit, 100))
      query = optMap(
        "instType" -> cleanType,
        "ccy" -> cleanOpt(ccy).map(_.toUpperCase(Locale.ROOT)),
        "mgnMode" -> cleanOpt(mgnMode),
        "type" -> cleanOpt(billType),
        "limit" -> Some(cap.toString)
      )
      data <- client.getPrivate(session, "/api/v5/account/bills", query)
    yield data.asArray.getOrElse(Vector.empty).map { j =>
      val c = j.hcursor
      AccountBill(
        billId = str(c, "billId"),
        instType = optStr(c, "instType"),
        instId = optStr(c, "instId"),
        ccy = str(c, "ccy"),
        mgnMode = optStr(c, "mgnMode"),
        billType = str(c, "type"),
        subType = str(c, "subType"),
        balChg = str(c, "balChg"),
        bal = str(c, "bal"),
        sz = optStr(c, "sz"),
        px = optStr(c, "px"),
        fee = optStr(c, "fee"),
        pnl = optStr(c, "pnl"),
        ts = str(c, "ts")
      )
    }

  def accountSetLeverage(req: SetLeverageRequest): IO[Vector[LeverageSetting]] =
    for
      (cfg, _, session) <- requireSession(req.profile)
      _ <- enforceTradePolicy(cfg, session.simulated, "setLeverage")
      lever <- requirePositiveDecimal(req.lever, "lever")
      mode <- normalizeMarginMode(req.mgnMode)
      instIdOpt = cleanOpt(req.instId).map(_.toUpperCase(Locale.ROOT))
      ccyOpt = cleanOpt(req.ccy).map(_.toUpperCase(Locale.ROOT))
      _ <-
        if instIdOpt.isEmpty && ccyOpt.isEmpty then
          IO.raiseError(OkxFailure("invalid_okx", "Either instId or ccy must be provided for setLeverage"))
        else IO.unit
      payload = jsonFields(
        "lever" -> Some(Json.fromString(lever)),
        "mgnMode" -> Some(Json.fromString(mode)),
        "instId" -> instIdOpt.map(Json.fromString),
        "ccy" -> ccyOpt.map(Json.fromString),
        "posSide" -> cleanOpt(req.posSide).map(s => Json.fromString(s.toLowerCase(Locale.ROOT)))
      )
      data <- client.postPrivate(session, "/api/v5/account/set-leverage", payload)
    yield data.asArray.getOrElse(Vector.empty).map { j =>
      val c = j.hcursor
      LeverageSetting(
        instId = optStr(c, "instId"),
        ccy = optStr(c, "ccy"),
        mgnMode = str(c, "mgnMode", mode),
        posSide = optStr(c, "posSide"),
        lever = str(c, "lever", lever)
      )
    }

  // --- Trade (OAuth Bearer — Explicit Profile) ---

  def tradeOrder(req: PlaceOrderRequest): IO[OrderAck] =
    for
      (cfg, _, session) <- requireSession(req.profile)
      _ <- enforceTradePolicy(cfg, session.simulated, "trade.order")
      id <- normalizeInstId(req.instId)
      inferredType = inferInstType(id)
      side <- normalizeSide(req.side)
      ordType <- normalizeOrdType(req.ordType)
      tdMode <- cleanOpt(req.tdMode) match
        case Some(raw) => normalizeTdMode(raw)
        case None =>
          if inferredType == "SPOT" then IO.pure("cash")
          else IO.raiseError(OkxFailure("invalid_okx", s"tdMode ('cross' or 'isolated') is required for $inferredType instrument '$id'"))
      pxOpt <- cleanOpt(req.px).traverse(requirePositiveDecimal(_, "px"))
      _ <-
        if Set("limit", "post_only", "fok", "ioc")(ordType) && pxOpt.isEmpty then
          IO.raiseError(OkxFailure("invalid_okx", s"px is required when ordType='$ordType'"))
        else IO.unit
      resolvedSz <- resolveOrderSize(id, inferredType, cleanOpt(req.sz), cleanOpt(req.baseSz))
      clOrdIdOpt <- cleanOpt(req.clOrdId).traverse(validateClOrdId(_, "clOrdId"))
      attachJsonOpt <- buildAttachAlgoOrds(req.tpTriggerPx, req.tpOrdPx, req.slTriggerPx, req.slOrdPx)
      payload = jsonFields(
        "instId" -> Some(Json.fromString(id)),
        "tdMode" -> Some(Json.fromString(tdMode)),
        "side" -> Some(Json.fromString(side)),
        "ordType" -> Some(Json.fromString(ordType)),
        "sz" -> Some(Json.fromString(resolvedSz)),
        "px" -> pxOpt.map(Json.fromString),
        "ccy" -> cleanOpt(req.ccy).map(s => Json.fromString(s.toUpperCase(Locale.ROOT))),
        "posSide" -> cleanOpt(req.posSide).map(s => Json.fromString(s.toLowerCase(Locale.ROOT))),
        "reduceOnly" -> req.reduceOnly.map(Json.fromBoolean),
        "tgtCcy" -> cleanOpt(req.tgtCcy).map(Json.fromString),
        "clOrdId" -> clOrdIdOpt.map(Json.fromString),
        "tag" -> cleanOpt(req.tag).map(Json.fromString),
        "attachAlgoOrds" -> attachJsonOpt
      )
      data <- client.postPrivate(session, "/api/v5/trade/order", payload, checkSingleItemCode = true)
      first <- firstElement(data, "OKX returned empty order response")
      c = first.hcursor
    yield OrderAck(
      ordId = str(c, "ordId"),
      clOrdId = optStr(c, "clOrdId"),
      instId = id,
      resolvedSz = Some(resolvedSz),
      sCode = str(c, "sCode", "0"),
      sMsg = str(c, "sMsg"),
      ts = optStr(c, "ts")
    )

  def tradeCancel(req: CancelOrderRequest): IO[OrderAck] =
    for
      (cfg, _, session) <- requireSession(req.profile)
      _ <- enforceTradePolicy(cfg, session.simulated, "trade.cancel")
      id <- normalizeInstId(req.instId)
      ordIdOpt = cleanOpt(req.ordId)
      clOrdIdOpt = cleanOpt(req.clOrdId)
      _ <-
        if ordIdOpt.isEmpty && clOrdIdOpt.isEmpty then
          IO.raiseError(OkxFailure("invalid_okx", "Either ordId or clOrdId is required to cancel an order"))
        else IO.unit
      payload = jsonFields(
        "instId" -> Some(Json.fromString(id)),
        "ordId" -> ordIdOpt.map(Json.fromString),
        "clOrdId" -> clOrdIdOpt.map(Json.fromString)
      )
      data <- client.postPrivate(session, "/api/v5/trade/cancel-order", payload, checkSingleItemCode = true)
      first <- firstElement(data, "OKX returned empty cancel-order response")
      c = first.hcursor
    yield OrderAck(
      ordId = str(c, "ordId"),
      clOrdId = optStr(c, "clOrdId"),
      instId = id,
      resolvedSz = None,
      sCode = str(c, "sCode", "0"),
      sMsg = str(c, "sMsg"),
      ts = optStr(c, "ts")
    )

  def tradeAmend(req: AmendOrderRequest): IO[OrderAck] =
    for
      (cfg, _, session) <- requireSession(req.profile)
      _ <- enforceTradePolicy(cfg, session.simulated, "trade.amend")
      id <- normalizeInstId(req.instId)
      ordIdOpt = cleanOpt(req.ordId)
      clOrdIdOpt = cleanOpt(req.clOrdId)
      newSzOpt <- cleanOpt(req.newSz).traverse(requirePositiveDecimal(_, "newSz"))
      newPxOpt <- cleanOpt(req.newPx).traverse(requirePositiveDecimal(_, "newPx"))
      _ <-
        if ordIdOpt.isEmpty && clOrdIdOpt.isEmpty then
          IO.raiseError(OkxFailure("invalid_okx", "Either ordId or clOrdId is required to amend an order"))
        else if newSzOpt.isEmpty && newPxOpt.isEmpty then
          IO.raiseError(OkxFailure("invalid_okx", "At least one of newSz or newPx is required to amend an order"))
        else IO.unit
      payload = jsonFields(
        "instId" -> Some(Json.fromString(id)),
        "ordId" -> ordIdOpt.map(Json.fromString),
        "clOrdId" -> clOrdIdOpt.map(Json.fromString),
        "newSz" -> newSzOpt.map(Json.fromString),
        "newPx" -> newPxOpt.map(Json.fromString),
        "cxlOnFail" -> req.cxlOnFail.map(Json.fromBoolean),
        "reqId" -> cleanOpt(req.reqId).map(Json.fromString)
      )
      data <- client.postPrivate(session, "/api/v5/trade/amend-order", payload, checkSingleItemCode = true)
      first <- firstElement(data, "OKX returned empty amend-order response")
      c = first.hcursor
    yield OrderAck(
      ordId = str(c, "ordId"),
      clOrdId = optStr(c, "clOrdId"),
      instId = id,
      resolvedSz = newSzOpt,
      sCode = str(c, "sCode", "0"),
      sMsg = str(c, "sMsg"),
      ts = optStr(c, "ts")
    )

  def tradeGet(
      profile: String,
      instId: String,
      ordId: Option[String] = None,
      clOrdId: Option[String] = None
  ): IO[OrderDetail] =
    for
      (_, _, session) <- requireSession(profile)
      id <- normalizeInstId(instId)
      ordIdOpt = cleanOpt(ordId)
      clOrdIdOpt = cleanOpt(clOrdId)
      _ <-
        if ordIdOpt.isEmpty && clOrdIdOpt.isEmpty then
          IO.raiseError(OkxFailure("invalid_okx", "Either ordId or clOrdId is required to query an order"))
        else IO.unit
      query = optMap(
        "instId" -> Some(id),
        "ordId" -> ordIdOpt,
        "clOrdId" -> clOrdIdOpt
      )
      data <- client.getPrivate(session, "/api/v5/trade/order", query)
      first <- firstElement(data, s"Order not found on '$id'")
    yield parseOrderDetail(first)

  def tradeOpenOrders(
      profile: String,
      instType: Option[String] = None,
      instId: Option[String] = None,
      ordType: Option[String] = None,
      limit: Int = 50
  ): IO[Vector[OrderDetail]] =
    for
      (_, _, session) <- requireSession(profile)
      cleanType <- cleanOpt(instType).traverse(normalizeInstType)
      cap = math.max(1, math.min(limit, 100))
      query = optMap(
        "instType" -> cleanType,
        "instId" -> cleanOpt(instId).map(_.toUpperCase(Locale.ROOT)),
        "ordType" -> cleanOpt(ordType),
        "limit" -> Some(cap.toString)
      )
      data <- client.getPrivate(session, "/api/v5/trade/orders-pending", query)
    yield data.asArray.getOrElse(Vector.empty).map(parseOrderDetail)

  def tradeHistory(
      profile: String,
      instType: String = "SPOT",
      instId: Option[String] = None,
      ordType: Option[String] = None,
      state: Option[String] = None,
      limit: Int = 50
  ): IO[Vector[OrderDetail]] =
    for
      (_, _, session) <- requireSession(profile)
      iType <- normalizeInstType(instType)
      cap = math.max(1, math.min(limit, 100))
      query = optMap(
        "instType" -> Some(iType),
        "instId" -> cleanOpt(instId).map(_.toUpperCase(Locale.ROOT)),
        "ordType" -> cleanOpt(ordType),
        "state" -> cleanOpt(state),
        "limit" -> Some(cap.toString)
      )
      data <- client.getPrivate(session, "/api/v5/trade/orders-history", query)
    yield data.asArray.getOrElse(Vector.empty).map(parseOrderDetail)

  def tradeAlgoOrder(req: PlaceAlgoOrderRequest): IO[AlgoOrderAck] =
    for
      (cfg, _, session) <- requireSession(req.profile)
      _ <- enforceTradePolicy(cfg, session.simulated, "trade.algoOrder")
      id <- normalizeInstId(req.instId)
      tdMode <- normalizeTdMode(req.tdMode)
      side <- normalizeSide(req.side)
      ordType = req.ordType.trim.toLowerCase(Locale.ROOT)
      _ <-
        if !Set("conditional", "oco", "trigger", "move_order_stop", "twap")(ordType) then
          IO.raiseError(OkxFailure("invalid_okx", s"Unsupported algo ordType '$ordType'"))
        else IO.unit
      szOpt <- cleanOpt(req.sz).traverse(requirePositiveDecimal(_, "sz"))
      cfOpt = cleanOpt(req.closeFraction)
      _ <-
        if szOpt.isEmpty && cfOpt.isEmpty then
          IO.raiseError(OkxFailure("invalid_okx", "Either sz or closeFraction is required for algoOrder"))
        else IO.unit
      algoClOpt <- cleanOpt(req.algoClOrdId).traverse(validateClOrdId(_, "algoClOrdId"))
      payload = jsonFields(
        "instId" -> Some(Json.fromString(id)),
        "tdMode" -> Some(Json.fromString(tdMode)),
        "side" -> Some(Json.fromString(side)),
        "ordType" -> Some(Json.fromString(ordType)),
        "sz" -> szOpt.map(Json.fromString),
        "closeFraction" -> cfOpt.map(Json.fromString),
        "posSide" -> cleanOpt(req.posSide).map(s => Json.fromString(s.toLowerCase(Locale.ROOT))),
        "ccy" -> cleanOpt(req.ccy).map(s => Json.fromString(s.toUpperCase(Locale.ROOT))),
        "reduceOnly" -> req.reduceOnly.map(Json.fromBoolean),
        "algoClOrdId" -> algoClOpt.map(Json.fromString),
        "tpTriggerPx" -> cleanOpt(req.tpTriggerPx).map(Json.fromString),
        "tpOrdPx" -> cleanOpt(req.tpOrdPx).map(Json.fromString),
        "slTriggerPx" -> cleanOpt(req.slTriggerPx).map(Json.fromString),
        "slOrdPx" -> cleanOpt(req.slOrdPx).map(Json.fromString),
        "triggerPx" -> cleanOpt(req.triggerPx).map(Json.fromString),
        "orderPx" -> cleanOpt(req.orderPx).map(Json.fromString),
        "callbackRatio" -> cleanOpt(req.callbackRatio).map(Json.fromString),
        "callbackSpread" -> cleanOpt(req.callbackSpread).map(Json.fromString),
        "activePx" -> cleanOpt(req.activePx).map(Json.fromString)
      )
      data <- client.postPrivate(session, "/api/v5/trade/order-algo", payload, checkSingleItemCode = true)
      first <- firstElement(data, "OKX returned empty order-algo response")
      c = first.hcursor
    yield AlgoOrderAck(
      algoId = str(c, "algoId"),
      algoClOrdId = optStr(c, "algoClOrdId"),
      sCode = str(c, "sCode", "0"),
      sMsg = str(c, "sMsg")
    )

  def tradeCancelAlgo(req: CancelAlgoRequest): IO[Vector[AlgoOrderAck]] =
    for
      (cfg, _, session) <- requireSession(req.profile)
      _ <- enforceTradePolicy(cfg, session.simulated, "trade.cancelAlgo")
      _ <-
        if req.orders.isEmpty || req.orders.size > 10 then
          IO.raiseError(OkxFailure("invalid_okx", "orders must contain between 1 and 10 algo items"))
        else IO.unit
      items <- req.orders.traverse { item =>
        for
          id <- normalizeInstId(item.instId)
          algoId <- requireNonBlank(item.algoId, "algoId")
        yield Json.obj("instId" -> Json.fromString(id), "algoId" -> Json.fromString(algoId))
      }
      data <- client.postPrivate(
        session,
        "/api/v5/trade/cancel-algos",
        Json.fromValues(items),
        checkSingleItemCode = items.size == 1
      )
    yield data.asArray.getOrElse(Vector.empty).map { j =>
      val c = j.hcursor
      AlgoOrderAck(
        algoId = str(c, "algoId"),
        algoClOrdId = optStr(c, "algoClOrdId"),
        sCode = str(c, "sCode", "0"),
        sMsg = str(c, "sMsg")
      )
    }

  def tradeOpenAlgoOrders(
      profile: String,
      ordType: String = "conditional",
      instType: Option[String] = None,
      instId: Option[String] = None,
      algoId: Option[String] = None,
      limit: Int = 50
  ): IO[Vector[AlgoOrderDetail]] =
    for
      (_, _, session) <- requireSession(profile)
      cleanType <- cleanOpt(instType).traverse(normalizeInstType)
      cap = math.max(1, math.min(limit, 100))
      query = optMap(
        "ordType" -> Some(ordType.trim.toLowerCase(Locale.ROOT)),
        "instType" -> cleanType,
        "instId" -> cleanOpt(instId).map(_.toUpperCase(Locale.ROOT)),
        "algoId" -> cleanOpt(algoId),
        "limit" -> Some(cap.toString)
      )
      data <- client.getPrivate(session, "/api/v5/trade/orders-algo-pending", query)
    yield data.asArray.getOrElse(Vector.empty).map(parseAlgoOrderDetail)

  // --- Asset / Funding & Transfers (OAuth Supported — Explicit Profile) ---

  def assetBalances(
      profile: String,
      ccy: Option[String] = None,
      nonZeroOnly: Boolean = true
  ): IO[Vector[FundingBalance]] =
    for
      (_, _, session) <- requireSession(profile)
      query = optMap("ccy" -> cleanOpt(ccy).map(_.toUpperCase(Locale.ROOT)))
      data <- client.getPrivate(session, "/api/v5/asset/balances", query)
      all = data.asArray.getOrElse(Vector.empty).map { j =>
        val c = j.hcursor
        FundingBalance(
          ccy = str(c, "ccy"),
          bal = str(c, "bal", "0"),
          availBal = str(c, "availBal", "0"),
          frozenBal = str(c, "frozenBal", "0")
        )
      }
    yield if nonZeroOnly then all.filter(b => bdOrZero(b.bal) != 0 || bdOrZero(b.frozenBal) != 0) else all

  def assetValuation(profile: String, ccy: String = "USD"): IO[AssetValuation] =
    for
      (_, _, session) <- requireSession(profile)
      cleanCcy <- requireNonBlank(ccy, "ccy").map(_.toUpperCase(Locale.ROOT))
      data <- client.getPrivate(session, "/api/v5/asset/asset-valuation", Map("ccy" -> cleanCcy))
      first <- firstElement(data, "OKX returned empty asset valuation")
      c = first.hcursor
      det = c.downField("details")
    yield AssetValuation(
      totalBal = str(c, "totalBal", "0"),
      ccy = cleanCcy,
      funding = det.get[String]("funding").toOption.map(_.trim).filter(_.nonEmpty),
      trading = det.get[String]("trading").toOption.map(_.trim).filter(_.nonEmpty),
      earn = det.get[String]("earn").toOption.map(_.trim).filter(_.nonEmpty),
      ts = str(c, "ts")
    )

  def assetTransfer(req: TransferRequest): IO[TransferResult] =
    for
      (cfg, _, session) <- requireSession(req.profile)
      _ <- enforceTradePolicy(cfg, session.simulated, "asset.transfer")
      cleanCcy <- requireNonBlank(req.ccy, "ccy").map(_.toUpperCase(Locale.ROOT))
      amt <- requirePositiveDecimal(req.amt, "amt")
      fromCode <- normalizeAccountEndpoint(req.from, "from")
      toCode <- normalizeAccountEndpoint(req.to, "to")
      clientIdOpt <- cleanOpt(req.clientId).traverse(validateClOrdId(_, "clientId"))
      payload = jsonFields(
        "ccy" -> Some(Json.fromString(cleanCcy)),
        "amt" -> Some(Json.fromString(amt)),
        "from" -> Some(Json.fromString(fromCode)),
        "to" -> Some(Json.fromString(toCode)),
        "type" -> Some(Json.fromString(req.transferType.trim)),
        "subAcct" -> cleanOpt(req.subAcct).map(Json.fromString),
        "instId" -> cleanOpt(req.instId).map(s => Json.fromString(s.toUpperCase(Locale.ROOT))),
        "toInstId" -> cleanOpt(req.toInstId).map(s => Json.fromString(s.toUpperCase(Locale.ROOT))),
        "clientId" -> clientIdOpt.map(Json.fromString)
      )
      data <- client.postPrivate(session, "/api/v5/asset/transfer", payload)
      first <- firstElement(data, "OKX returned empty asset transfer response")
      c = first.hcursor
    yield TransferResult(
      transId = str(c, "transId"),
      ccy = str(c, "ccy", cleanCcy),
      amt = str(c, "amt", amt),
      from = str(c, "from", fromCode),
      to = str(c, "to", toCode),
      clientId = optStr(c, "clientId")
    )

  // --- Public Realtime WebSocket Stream & Watch ---

  private def preparePublicStream(
      channel: String,
      instId: Option[String],
      instType: Option[String],
      instFamily: Option[String],
      scope: Option[String],
      simulated: Boolean,
      maxEvents: Option[Int],
      duration: Option[String],
      maxDurationCap: Option[FiniteDuration]
  ): IO[(String, Stream[IO, OkxStreamEvent])] =
    for
      cleanCh <- requireNonBlank(channel, "channel")
      resolvedScope <- IO.fromEither(OkxClient.inferPublicScope(cleanCh, scope))
      cleanType <- cleanOpt(instType).traverse(normalizeInstType)
      _ <- maxEvents.traverse_ { n =>
        if n <= 0 then IO.raiseError(OkxFailure("invalid_okx", s"maxEvents must be >= 1, got $n"))
        else IO.unit
      }
      parsedDurOpt <- cleanOpt(duration).traverse { raw =>
        IO(Contracts.parseDuration(raw)).adaptError { _ =>
          OkxFailure("invalid_okx", s"Invalid duration '$raw' (expected e.g. '5s', '30s', '2m')")
        }
      }
      _ <- (parsedDurOpt, maxDurationCap).tupled.traverse_ { (d, cap) =>
        if d > cap then IO.raiseError(OkxFailure("invalid_okx", s"duration '$d' exceeds maximum allowed $cap"))
        else IO.unit
      }
      argFields = optMap(
        "instType" -> cleanType,
        "instId" -> cleanOpt(instId).map(_.toUpperCase(Locale.ROOT)),
        "instFamily" -> cleanOpt(instFamily).map(_.toUpperCase(Locale.ROOT))
      )
      baseStream = client.streamPublicChannel(cleanCh, argFields, resolvedScope, simulated)
      cappedCount = maxEvents.fold(baseStream)(n => baseStream.take(n.toLong))
      cappedBoth = parsedDurOpt.fold(cappedCount)(d => cappedCount.interruptAfter(d))
    yield (resolvedScope, cappedBoth)

  def stream(
      channel: String,
      instId: Option[String] = None,
      instType: Option[String] = None,
      instFamily: Option[String] = None,
      scope: Option[String] = None,
      simulated: Boolean = false,
      maxEvents: Option[Int] = None,
      duration: Option[String] = None
  ): IO[SSE[OkxStreamEvent]] =
    preparePublicStream(channel, instId, instType, instFamily, scope, simulated, maxEvents, duration, None)
      .map((_, s) => SSE(s))

  def watch(
      channel: String,
      instId: Option[String] = None,
      instType: Option[String] = None,
      instFamily: Option[String] = None,
      scope: Option[String] = None,
      simulated: Boolean = false,
      maxEvents: Int = 5,
      duration: String = "5s"
  ): IO[WatchResult] =
    for
      (resolvedScope, s) <- preparePublicStream(
        channel = channel,
        instId = instId,
        instType = instType,
        instFamily = instFamily,
        scope = scope,
        simulated = simulated,
        maxEvents = Some(math.max(1, math.min(maxEvents, 200))),
        duration = Some(duration),
        maxDurationCap = Some(60.seconds)
      )
      collected <- s.compile.toVector
    yield WatchResult(
      channel = channel.trim,
      scope = resolvedScope,
      simulated = simulated,
      count = collected.size,
      events = collected
    )

  // --- Internal Helpers ---

  private final case class RawAccountConfig(
      uid: String,
      mainUid: Option[String],
      acctLv: String,
      acctMode: String,
      posMode: String,
      perm: String,
      kycLv: Option[String],
      label: Option[String]
  )

  private def fetchAccountConfig(session: OkxAuthSession): IO[RawAccountConfig] =
    for
      data <- client.getPrivate(session, "/api/v5/account/config")
      first <- firstElement(data, "OKX account/config returned empty data")
      c = first.hcursor
      lv = str(c, "acctLv", "1")
    yield RawAccountConfig(
      uid = str(c, "uid"),
      mainUid = optStr(c, "mainUid"),
      acctLv = lv,
      acctMode = describeAcctLv(lv),
      posMode = str(c, "posMode", "net_mode"),
      perm = str(c, "perm", "read_only,trade"),
      kycLv = optStr(c, "kycLv"),
      label = optStr(c, "label")
    )

  private def getInstrumentSpecCached(instId: String, instType: String): IO[InstrumentSpec] =
    for
      nowMs <- IO.realTime.map(_.toMillis)
      cache <- specCacheRef.get
      spec <- cache.get(instId).filter((ts, _) => nowMs - ts < 3600_000L) match
        case Some((_, cached)) => IO.pure(cached)
        case None =>
          publicInstruments(instType = instType, instId = Some(instId), limit = 10).flatMap { list =>
            list.find(_.instId == instId) match
              case Some(found) => IO.pure(found)
              case None        => IO.raiseError(OkxFailure("okx_not_found", s"OKX instrument '$instId' ($instType) not found"))
          }
    yield spec

  private def resolveOrderSize(
      instId: String,
      instType: String,
      szOpt: Option[String],
      baseSzOpt: Option[String]
  ): IO[String] =
    (szOpt, baseSzOpt) match
      case (Some(_), Some(_)) =>
        IO.raiseError(OkxFailure("invalid_okx", "Specify either sz or baseSz, not both"))
      case (None, None) =>
        IO.raiseError(OkxFailure("invalid_okx", "Order size is required: provide sz (contracts/units) or baseSz (base coin amount)"))
      case (Some(rawSz), None) =>
        requirePositiveDecimal(rawSz, "sz")
      case (None, Some(rawBaseSz)) =>
        for
          baseDec <- parsePositiveBigDecimal(rawBaseSz, "baseSz")
          resolved <-
            if instType == "SPOT" || instType == "MARGIN" then
              IO.pure(formatDecimal(baseDec))
            else
              getInstrumentSpecCached(instId, instType).flatMap { spec =>
                val ctValDec = spec.ctVal.flatMap(parseBigDecimalOpt).filter(_ > 0).getOrElse(BigDecimal(1))
                val lotDec = parseBigDecimalOpt(spec.lotSz).filter(_ > 0).getOrElse(BigDecimal(1))
                val minDec = parseBigDecimalOpt(spec.minSz).filter(_ > 0).getOrElse(lotDec)
                val contracts = BigDecimal(baseDec.bigDecimal.divide(ctValDec.bigDecimal, 12, RoundingMode.HALF_UP)).underlying.stripTrailingZeros()
                val contractsBd = BigDecimal(contracts)
                if contractsBd < minDec then
                  IO.raiseError(
                    OkxFailure(
                      "invalid_okx",
                      s"baseSz=$rawBaseSz on $instId (ctVal=${formatDecimal(ctValDec)}, minSz=${spec.minSz}) yields ${formatDecimal(contractsBd)} contracts, below minSz=${spec.minSz}"
                    )
                  )
                else
                  val remainder = contractsBd.bigDecimal.remainder(lotDec.bigDecimal)
                  if remainder.compareTo(java.math.BigDecimal.ZERO) != 0 then
                    IO.raiseError(
                      OkxFailure(
                        "invalid_okx",
                        s"baseSz=$rawBaseSz on $instId (1 contract = ${formatDecimal(ctValDec)} ${spec.ctValCcy.getOrElse("")}, lotSz=${spec.lotSz}) yields ${formatDecimal(contractsBd)} contracts, which is not an exact multiple of lotSz"
                      )
                    )
                  else IO.pure(formatDecimal(contractsBd))
              }
        yield resolved

object OkxService:
  private val profileNameRegex = "^[A-Za-z0-9_-]{1,64}$".r
  private val clOrdIdRegex = "^[A-Za-z0-9]{1,32}$".r
  private val validInstTypes = Set("SPOT", "MARGIN", "SWAP", "FUTURES", "OPTION")

  def resource(home: Path, config: IO[OkxConfig] = IO.pure(OkxConfig())): Resource[IO, OkxService] =
    val statePath = home.resolve("okx").resolve("state.json").toAbsolutePath.normalize()
    for
      initial <- Resource.eval(readDisk(statePath))
      stateRef <- Resource.eval(Ref.of[IO, StoredOkxState](initial))
      specCache <- Resource.eval(Ref.of[IO, Map[String, (Long, InstrumentSpec)]](Map.empty))
      mutex <- Resource.eval(Mutex[IO])
      client <- OkxClient.resource(config)
    yield new OkxService(statePath, stateRef, specCache, mutex, client, config)

  private def readDisk(path: Path): IO[StoredOkxState] = IO.blocking {
    if !Files.exists(path) then StoredOkxState()
    else
      val raw = Files.readString(path, UTF_8)
      if raw.trim.isEmpty then StoredOkxState()
      else decode[StoredOkxState](raw).getOrElse(StoredOkxState())
  }

  private def writeDisk(path: Path, state: StoredOkxState): IO[Unit] = IO.blocking {
    val dir = path.getParent
    if dir != null && !Files.exists(dir) then
      Files.createDirectories(dir)
      setOwnerOnlyDirPermissions(dir)
    val tmp = dir.resolve(s".state.json.tmp.${java.util.UUID.randomUUID()}")
    try
      Files.writeString(tmp, state.asJson.spaces2 + "\n", UTF_8, StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING)
      setOwnerOnlyFilePermissions(tmp)
      try Files.move(tmp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      catch case _: Throwable => Files.move(tmp, path, StandardCopyOption.REPLACE_EXISTING)
      setOwnerOnlyFilePermissions(path)
    finally
      Files.deleteIfExists(tmp)
      ()
  }

  private def setOwnerOnlyFilePermissions(path: Path): Unit =
    try Files.setPosixFilePermissions(path, PosixFilePermissions.fromString("rw-------"))
    catch case _: UnsupportedOperationException => ()

  private def setOwnerOnlyDirPermissions(path: Path): Unit =
    try Files.setPosixFilePermissions(path, PosixFilePermissions.fromString("rwx------"))
    catch case _: UnsupportedOperationException => ()

  private def maskApiKey(raw: String): String =
    val k = raw.trim
    if k.length <= 8 then "****"
    else s"${k.take(4)}...${k.takeRight(4)}"

  private def toProfileSummary(p: StoredOkxProfile): ProfileSummary =
    ProfileSummary(
      name = p.name,
      authType = p.resolvedAuthType,
      simulated = p.simulated,
      apiBase = p.apiBase,
      maskedApiKey = cleanOpt(p.apiKey).map(maskApiKey),
      scopes = p.scopes,
      tokenExpiresAt = p.expiresAtEpochSec.map(s => Instant.ofEpochSecond(s).toString),
      uid = p.uid,
      mainUid = p.mainUid,
      acctLv = p.acctLv,
      acctMode = p.acctMode,
      posMode = p.posMode,
      perm = p.perm,
      label = p.label,
      updatedAt = p.updatedAt
    )

  private def describeAcctLv(lv: String): String = lv match
    case "1"   => "simple"
    case "2"   => "single_currency_margin"
    case "3"   => "multi_currency_margin"
    case "4"   => "portfolio_margin"
    case other => other

  private def validateProfileName(raw: String): IO[String] =
    val clean = Option(raw).map(_.trim).getOrElse("")
    if profileNameRegex.matches(clean) then IO.pure(clean)
    else IO.raiseError(OkxFailure("invalid_okx", s"Invalid profile name '$raw' (expected 1-64 alphanumeric, '_' or '-' chars)"))

  private def validateClOrdId(raw: String, field: String): IO[String] =
    val clean = raw.trim
    if clOrdIdRegex.matches(clean) then IO.pure(clean)
    else IO.raiseError(OkxFailure("invalid_okx", s"$field must be 1-32 alphanumeric characters (got '$raw')"))

  private def requireNonBlank(raw: String, field: String): IO[String] =
    val clean = Option(raw).map(_.trim).getOrElse("")
    if clean.isEmpty then IO.raiseError(OkxFailure("invalid_okx", s"$field must not be blank"))
    else IO.pure(clean)

  private def normalizeInstId(raw: String): IO[String] =
    requireNonBlank(raw, "instId").map(_.toUpperCase(Locale.ROOT))

  private def normalizeInstFamily(raw: String): String =
    val up = raw.trim.toUpperCase(Locale.ROOT)
    if up.endsWith("-SWAP") then up.stripSuffix("-SWAP") else up

  private def inferInstType(instId: String): String =
    if instId.endsWith("-SWAP") then "SWAP"
    else if instId.matches("^[A-Z0-9]+-[A-Z0-9]+-\\d{6}-[CP]-.+$") then "OPTION"
    else if instId.matches("^[A-Z0-9]+-[A-Z0-9]+-\\d{6}$") then "FUTURES"
    else "SPOT"

  private def normalizeInstType(raw: String): IO[String] =
    val up = Option(raw).map(_.trim.toUpperCase(Locale.ROOT)).getOrElse("")
    if validInstTypes(up) then IO.pure(up)
    else IO.raiseError(OkxFailure("invalid_okx", s"Invalid instType '$raw' (expected SPOT, MARGIN, SWAP, FUTURES or OPTION)"))

  private def normalizeSortBy(raw: String): IO[String] =
    val low = Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).getOrElse("volccy24h")
    if Set("volccy24h", "change24hpct", "change24hasc", "last")(low) then IO.pure(low)
    else IO.raiseError(OkxFailure("invalid_okx", s"Invalid sortBy '$raw' (expected volCcy24h, change24hPct, change24hAsc or last)"))

  private def normalizeSide(raw: String): IO[String] =
    val low = Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("")
    if low == "buy" || low == "sell" then IO.pure(low)
    else IO.raiseError(OkxFailure("invalid_okx", s"Invalid side '$raw' (expected 'buy' or 'sell')"))

  private def normalizeOrdType(raw: String): IO[String] =
    val low = Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("")
    if Set("market", "limit", "post_only", "fok", "ioc", "optimal_limit_ioc", "mmp", "mmp_and_post_only")(low) then IO.pure(low)
    else IO.raiseError(OkxFailure("invalid_okx", s"Invalid ordType '$raw'"))

  private def normalizeTdMode(raw: String): IO[String] =
    val low = Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("")
    if Set("cash", "isolated", "cross", "spot_isolated")(low) then IO.pure(low)
    else IO.raiseError(OkxFailure("invalid_okx", s"Invalid tdMode '$raw' (expected 'cash', 'cross' or 'isolated')"))

  private def normalizeMarginMode(raw: String): IO[String] =
    val low = Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("")
    if low == "cross" || low == "isolated" then IO.pure(low)
    else IO.raiseError(OkxFailure("invalid_okx", s"Invalid mgnMode '$raw' (expected 'cross' or 'isolated')"))

  private def normalizeAccountEndpoint(raw: String, field: String): IO[String] =
    Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("") match
      case "funding" | "6"  => IO.pure("6")
      case "trading" | "18" => IO.pure("18")
      case other            => IO.raiseError(OkxFailure("invalid_okx", s"Invalid $field account '$raw' (expected 'funding'/'6' or 'trading'/'18')"))

  private def parsePositiveBigDecimal(raw: String, field: String): IO[BigDecimal] =
    parseBigDecimalOpt(raw) match
      case Some(bd) if bd > 0 => IO.pure(bd)
      case _                  => IO.raiseError(OkxFailure("invalid_okx", s"$field must be a positive decimal number (got '$raw')"))

  private def requirePositiveDecimal(raw: String, field: String): IO[String] =
    parsePositiveBigDecimal(raw, field).map(_ => raw.trim)

  private def formatDecimal(bd: BigDecimal): String =
    bd.bigDecimal.stripTrailingZeros().toPlainString

  private def buildAttachAlgoOrds(
      tpTriggerPx: Option[String],
      tpOrdPx: Option[String],
      slTriggerPx: Option[String],
      slOrdPx: Option[String]
  ): IO[Option[Json]] =
    val tpTrig = cleanOpt(tpTriggerPx)
    val slTrig = cleanOpt(slTriggerPx)
    if tpTrig.isEmpty && slTrig.isEmpty then IO.pure(None)
    else
      for
        tp <- tpTrig.traverse(requirePositiveDecimal(_, "tpTriggerPx"))
        sl <- slTrig.traverse(requirePositiveDecimal(_, "slTriggerPx"))
        tpPx = cleanOpt(tpOrdPx).orElse(tp.map(_ => "-1"))
        slPx = cleanOpt(slOrdPx).orElse(sl.map(_ => "-1"))
      yield Some(
        Json.arr(
          jsonFields(
            "tpTriggerPx" -> tp.map(Json.fromString),
            "tpOrdPx" -> tpPx.map(Json.fromString),
            "slTriggerPx" -> sl.map(Json.fromString),
            "slOrdPx" -> slPx.map(Json.fromString)
          )
        )
      )

  private def firstElement(data: Json, emptyMessage: String): IO[Json] =
    data.asArray.flatMap(_.headOption) match
      case Some(item) => IO.pure(item)
      case None       => IO.raiseError(OkxFailure("okx_not_found", emptyMessage))

  private def cleanOpt(opt: Option[String]): Option[String] =
    opt.map(_.trim).filter(_.nonEmpty)

  private def optMap(entries: (String, Option[String])*): Map[String, String] =
    entries.iterator.collect { case (k, Some(v)) if v.nonEmpty => k -> v }.toMap

  private def jsonFields(entries: (String, Option[Json])*): Json =
    Json.fromFields(entries.iterator.collect { case (k, Some(v)) => k -> v }.toVector)

  private def str(c: HCursor, field: String, fallback: String = ""): String =
    c.get[String](field).toOption.getOrElse(fallback)

  private def optStr(c: HCursor, field: String): Option[String] =
    c.get[String](field).toOption.map(_.trim).filter(_.nonEmpty)

  private def boolStr(c: HCursor, field: String): Boolean =
    c.get[Boolean](field).toOption
      .orElse(c.get[String](field).toOption.map(_.equalsIgnoreCase("true")))
      .getOrElse(false)

  private def parseBigDecimalOpt(raw: String): Option[BigDecimal] =
    try
      val s = Option(raw).map(_.trim).getOrElse("")
      if s.isEmpty then None else Some(BigDecimal(s))
    catch case _: Throwable => None

  private def bdOrZero(raw: String): BigDecimal =
    parseBigDecimalOpt(raw).getOrElse(BigDecimal(0))

  private def tickerUsdTurnoverRank(t: Ticker): BigDecimal =
    if t.instType == "SPOT" then bdOrZero(t.volCcy24h)
    else bdOrZero(t.volCcy24h) * bdOrZero(t.last)

  private def parseTicker(j: Json): Ticker =
    val c = j.hcursor
    val last = str(c, "last", "0")
    val open = str(c, "open24h", "0")
    val pct = for
      l <- parseBigDecimalOpt(last)
      o <- parseBigDecimalOpt(open)
      if o > 0
    yield ((l - o) / o * 100).setScale(4, BigDecimal.RoundingMode.HALF_UP).toDouble

    Ticker(
      instType = str(c, "instType"),
      instId = str(c, "instId"),
      last = last,
      lastSz = str(c, "lastSz", "0"),
      askPx = str(c, "askPx", "0"),
      askSz = str(c, "askSz", "0"),
      bidPx = str(c, "bidPx", "0"),
      bidSz = str(c, "bidSz", "0"),
      open24h = open,
      high24h = str(c, "high24h", "0"),
      low24h = str(c, "low24h", "0"),
      volCcy24h = str(c, "volCcy24h", "0"),
      vol24h = str(c, "vol24h", "0"),
      change24hPct = pct,
      ts = str(c, "ts")
    )

  private def parseCandle(j: Json): Option[Candle] =
    j.asArray.flatMap { arr =>
      if arr.size < 6 then None
      else
        def at(idx: Int, fb: String = "0"): String =
          if idx < arr.size then arr(idx).asString.getOrElse(fb) else fb
        val ts = at(0, "")
        val iso = ts.toLongOption.map(ms => Instant.ofEpochMilli(ms).toString).getOrElse("")
        Some(
          Candle(
            ts = ts,
            isoTime = iso,
            open = at(1),
            high = at(2),
            low = at(3),
            close = at(4),
            vol = at(5),
            volCcy = at(6),
            volCcyQuote = at(7),
            confirm = at(8, "0") == "1"
          )
        )
    }

  private def parseOrderBook(instId: String, j: Json): OrderBook =
    val c = j.hcursor
    def parseSide(field: String): Vector[OrderBookLevel] =
      c.downField(field).focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap { row =>
        row.asArray.flatMap { cols =>
          if cols.size < 2 then None
          else
            val px = cols(0).asString.getOrElse("0")
            val sz = cols(1).asString.getOrElse("0")
            val liq = if cols.size > 2 then cols(2).asString.filter(_ != "0") else None
            val ordCnt = if cols.size > 3 then cols(3).asString.getOrElse("0") else "0"
            Some(OrderBookLevel(px = px, sz = sz, orders = ordCnt, liquidatedOrders = liq))
        }
      }
    val asks = parseSide("asks")
    val bids = parseSide("bids")
    val bestAsk = asks.headOption.map(_.px)
    val bestBid = bids.headOption.map(_.px)
    val spread = for
      a <- bestAsk.flatMap(parseBigDecimalOpt)
      b <- bestBid.flatMap(parseBigDecimalOpt)
    yield formatDecimal(a - b)
    OrderBook(
      instId = instId,
      bestBid = bestBid,
      bestAsk = bestAsk,
      spread = spread,
      asks = asks,
      bids = bids,
      ts = str(c, "ts")
    )

  private def parsePublicTrade(j: Json): PublicTrade =
    val c = j.hcursor
    PublicTrade(
      instId = str(c, "instId"),
      tradeId = str(c, "tradeId"),
      px = str(c, "px"),
      sz = str(c, "sz"),
      side = str(c, "side"),
      ts = str(c, "ts")
    )

  private def parseInstrumentSpec(j: Json): InstrumentSpec =
    val c = j.hcursor
    InstrumentSpec(
      instId = str(c, "instId"),
      instType = str(c, "instType"),
      uly = optStr(c, "uly"),
      instFamily = optStr(c, "instFamily"),
      baseCcy = optStr(c, "baseCcy"),
      quoteCcy = optStr(c, "quoteCcy"),
      settleCcy = optStr(c, "settleCcy"),
      ctVal = optStr(c, "ctVal"),
      ctValCcy = optStr(c, "ctValCcy"),
      ctMult = optStr(c, "ctMult"),
      ctType = optStr(c, "ctType"),
      minSz = str(c, "minSz", "0"),
      lotSz = str(c, "lotSz", "0"),
      tickSz = str(c, "tickSz", "0"),
      maxLmtSz = optStr(c, "maxLmtSz"),
      maxMktSz = optStr(c, "maxMktSz"),
      lever = optStr(c, "lever"),
      state = str(c, "state")
    )

  private def parsePosition(j: Json): PositionInfo =
    val c = j.hcursor
    PositionInfo(
      instType = str(c, "instType"),
      instId = str(c, "instId"),
      posId = str(c, "posId"),
      mgnMode = str(c, "mgnMode"),
      posSide = str(c, "posSide"),
      pos = str(c, "pos", "0"),
      availPos = str(c, "availPos", "0"),
      avgPx = str(c, "avgPx", "0"),
      markPx = str(c, "markPx", "0"),
      liqPx = optStr(c, "liqPx"),
      lever = str(c, "lever", "1"),
      margin = optStr(c, "margin"),
      imr = optStr(c, "imr"),
      mmr = optStr(c, "mmr"),
      mgnRatio = optStr(c, "mgnRatio"),
      upl = str(c, "upl", "0"),
      uplRatio = str(c, "uplRatio", "0"),
      notionalUsd = optStr(c, "notionalUsd"),
      cTime = str(c, "cTime"),
      uTime = str(c, "uTime")
    )

  private def parseOrderDetail(j: Json): OrderDetail =
    val c = j.hcursor
    OrderDetail(
      instType = str(c, "instType"),
      instId = str(c, "instId"),
      ordId = str(c, "ordId"),
      clOrdId = optStr(c, "clOrdId"),
      tdMode = str(c, "tdMode"),
      side = str(c, "side"),
      posSide = optStr(c, "posSide"),
      ordType = str(c, "ordType"),
      sz = str(c, "sz", "0"),
      px = optStr(c, "px"),
      accFillSz = str(c, "accFillSz", "0"),
      avgPx = optStr(c, "avgPx"),
      state = str(c, "state"),
      lever = optStr(c, "lever"),
      fee = optStr(c, "fee"),
      feeCcy = optStr(c, "feeCcy"),
      pnl = optStr(c, "pnl"),
      reduceOnly = boolStr(c, "reduceOnly"),
      cTime = str(c, "cTime"),
      uTime = str(c, "uTime")
    )

  private def parseAlgoOrderDetail(j: Json): AlgoOrderDetail =
    val c = j.hcursor
    AlgoOrderDetail(
      algoId = str(c, "algoId"),
      algoClOrdId = optStr(c, "algoClOrdId"),
      instType = str(c, "instType"),
      instId = str(c, "instId"),
      tdMode = str(c, "tdMode"),
      side = str(c, "side"),
      posSide = optStr(c, "posSide"),
      ordType = str(c, "ordType"),
      sz = str(c, "sz", "0"),
      state = str(c, "state"),
      tpTriggerPx = optStr(c, "tpTriggerPx"),
      tpOrdPx = optStr(c, "tpOrdPx"),
      slTriggerPx = optStr(c, "slTriggerPx"),
      slOrdPx = optStr(c, "slOrdPx"),
      triggerPx = optStr(c, "triggerPx"),
      orderPx = optStr(c, "orderPx"),
      actualSz = optStr(c, "actualSz"),
      actualPx = optStr(c, "actualPx"),
      cTime = str(c, "cTime"),
      uTime = optStr(c, "uTime")
    )
