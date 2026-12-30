package groot.mgtv

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Mutex
import cats.effect.syntax.all.*
import cats.syntax.all.*
import framework.rpc.{PlainText, SSE}
import framework.validation.Contracts
import fs2.Stream
import fs2.compression.{Compression, InflateParams}
import groot.ServerContext
import groot.core.http.JdkHttp
import groot.core.kv.KvService
import io.circe.{ACursor, Json}
import io.circe.parser.parse as parseJson
import java.net.URLEncoder
import java.net.http.HttpClient
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.{Instant, ZoneOffset}
import java.time.format.DateTimeFormatter
import java.util.{Locale, UUID}
import org.http4s.{Header, Headers, Method, Request, Response, Uri}
import org.http4s.client.Client
import org.typelevel.ci.CIString
import scala.concurrent.duration.*

final class MgtvService private (
    grootHome: Path,
    kv: KvService,
    stateRef: Ref[IO, StoredMgtvState],
    authMutex: Mutex[IO],
    http: Client[IO],
    config: IO[MgtvConfig],
    clockEpochMs: IO[Long]
):
  import MgtvService.*

  // --- Login / Logout / Whoami ---

  def login: IO[SSE[PlainText]] =
    for
      cfg <- config
      st <- stateRef.get
      nowMs <- clockEpochMs
      qrUrl = buildUrl(
        cfg.nucHost,
        "/GetMultiPic",
        Vector(
          "_support" -> "10000000",
          "invoker" -> "pcweb",
          "src" -> "mgtv",
          "abroad" -> "0",
          "deviceid" -> st.deviceId,
          "t" -> nowMs.toString
        )
      )
      (qrRoot, initCookies) <- sendJson(Method.GET, qrUrl, baseHeaders(cfg, MgtvCrypto.DefaultReferer, None), cfg)
      _ <- ensureApiCode200(qrRoot, "GetMultiPic")
      data = qrRoot.hcursor.downField("data")
      rcode <- IO.fromOption(opt(data, "rcode"))(
        MgtvFailure("mgtv_upstream", "Missing rcode from Mango TV GetMultiPic")
      )
      scanUrl <- IO.fromOption(opt(data, "url"))(
        MgtvFailure("mgtv_upstream", "Missing QR scan URL from Mango TV GetMultiPic")
      )
      savedPngOpt <- saveTempQrPng(scanUrl)
      qrAsciiOpt = MgtvCrypto.renderQrTextToUtf8(scanUrl)
      ttlSec = 180
      headerLines = qrAsciiOpt match
        case Some(art) =>
          List(
            "请使用 芒果TV App 扫描下方二维码确认登录：",
            art
          ) ++ savedPngOpt.map(p => s"二维码原图（若终端窗口过窄折行，可直接打开图片扫码）: $p").toList ++
            List(
              s"扫码授权链接: $scanUrl",
              s"等待扫码确认中（有效期 ${ttlSec}s，按 Ctrl+C 取消）..."
            )
        case None =>
          List("二维码已生成：") ++
            savedPngOpt.map(p => s"请打开二维码图片扫码: $p").toList ++
            List(
              s"扫码授权链接: $scanUrl",
              s"等待扫码确认中（有效期 ${ttlSec}s，按 Ctrl+C 取消）..."
            )
      promptStream = Stream.emits(headerLines.map(PlainText(_)))
      deadlineMs = nowMs + ttlSec.toLong * 1000L
      scannedFlag <- Ref.of[IO, Boolean](false)
      cookieBagRef <- Ref.of[IO, Map[String, String]](initCookies)
      pollStream = pollQrLoginStream(rcode, st.deviceId, deadlineMs, scannedFlag, cookieBagRef, cfg).handleErrorWith { err =>
        Stream.eval(IO(scribe.warn(s"Mango TV QR login failed: ${err.getMessage}"))).drain ++
          Stream.emit(PlainText(s"✗ 芒果TV登录未完成: ${err.getMessage}"))
      }
      cleanup = savedPngOpt.traverse_(p => IO.blocking { try Files.deleteIfExists(p) catch case _: Throwable => () })
    yield SSE((promptStream ++ pollStream).onFinalize(cleanup))

  private def pollQrLoginStream(
      rcode: String,
      deviceId: String,
      deadlineMs: Long,
      scannedEmitted: Ref[IO, Boolean],
      cookieBagRef: Ref[IO, Map[String, String]],
      cfg: MgtvConfig
  ): Stream[IO, PlainText] =
    Stream.eval(clockEpochMs).flatMap { nowMs =>
      if nowMs >= deadlineMs then
        Stream.raiseError[IO](MgtvFailure("mgtv_timeout", "二维码已超时，请重新执行 groot mgtv login"))
      else
        val pollIO = for
          bag <- cookieBagRef.get
          url = buildUrl(
            cfg.nucHost,
            "/GetQrcodeResult",
            Vector(
              "_support" -> "10000000",
              "invoker" -> "pcweb",
              "src" -> "mgtv",
              "abroad" -> "0",
              "deviceid" -> deviceId,
              "rcode" -> rcode,
              "t" -> nowMs.toString
            )
          )
          (json, newCookies) <- sendJson(Method.GET, url, baseHeaders(cfg, MgtvCrypto.DefaultReferer, Some(bag)), cfg)
          _ <- if newCookies.nonEmpty then cookieBagRef.update(_ ++ newCookies) else IO.unit
        yield json

        Stream.eval(pollIO.attempt).flatMap {
          case Left(_) =>
            Stream.sleep_[IO](2.seconds) ++ pollQrLoginStream(rcode, deviceId, deadlineMs, scannedEmitted, cookieBagRef, cfg)
          case Right(root) =>
            val c = root.hcursor
            val code = intOpt(c, "code").getOrElse(-1)
            val msg = str(c, "msg")
            if code == 200 then
              Stream.eval {
                for
                  bag <- cookieBagRef.get
                  cred <- finalizeQrLogin(c.downField("data"), bag, cfg)
                yield
                  val vipBadge = if cred.isVip then "VIP会员" else "普通用户"
                  val nick = cred.nickname.filter(_.nonEmpty).getOrElse(cred.uuid)
                  PlainText(s"✓ 已登录芒果TV账号: $nick (uid=${cred.uuid}, $vipBadge)")
              }
            else if code == 203 || msg.contains("未扫码") then
              Stream.sleep_[IO](2.seconds) ++ pollQrLoginStream(rcode, deviceId, deadlineMs, scannedEmitted, cookieBagRef, cfg)
            else if code == 204 || code == 201 || (msg.contains("扫码") && !msg.contains("未扫码")) || msg.contains("确认") then
              Stream.eval(scannedEmitted.getAndSet(true)).flatMap { already =>
                val note = if already then Stream.empty else Stream.emit(PlainText("已扫码，请在手机芒果TV App 上点击「确认登录」..."))
                note ++ Stream.sleep_[IO](1500.millis) ++ pollQrLoginStream(rcode, deviceId, deadlineMs, scannedEmitted, cookieBagRef, cfg)
              }
            else if code == 202 || msg.contains("失效") || msg.contains("过期") then
              Stream.raiseError[IO](MgtvFailure("mgtv_timeout", "二维码已失效，请重新执行 groot mgtv login"))
            else if msg.contains("取消") || msg.contains("拒绝") then
              Stream.raiseError[IO](MgtvFailure("mgtv_forbidden", "手机端已取消本次登录授权"))
            else
              Stream.sleep_[IO](2.seconds) ++ pollQrLoginStream(rcode, deviceId, deadlineMs, scannedEmitted, cookieBagRef, cfg)
        }
    }

  private def finalizeQrLogin(
      dataCursor: ACursor,
      initialCookies: Map[String, String],
      cfg: MgtvConfig
  ): IO[StoredMgtvCredentials] =
    authMutex.lock.surround {
      for
        nowMs <- clockEpochMs
        rawTicket = opt(dataCursor, "ticket").getOrElse("")
        rawUid = opt(dataCursor, "uuid").orElse(opt(dataCursor, "uid")).getOrElse("")
        nicknameOpt = opt(dataCursor, "nickname").orElse(opt(dataCursor, "shortnickname"))
        avatarOpt = parseAvatarField(dataCursor.downField("avatar").focus)
        qrVip = intOpt(dataCursor.downField("vipinfo"), "type").exists(_ > 0) || bool(dataCursor, "isvip")

        // Exchange login payload via nuc.api.mgtv.com/setCookie to receive HDCN / PCTOKEN / uuid cookies
        setCookieParams = Vector(
          Some("invoker" -> "pcweb"),
          Some("_support" -> "10000000"),
          Option.when(rawTicket.nonEmpty)("ticket" -> rawTicket),
          Option.when(rawUid.nonEmpty)("uid" -> rawUid),
          nicknameOpt.map("nickname" -> _),
          nicknameOpt.map("shortnickname" -> _),
          avatarOpt.map("avatar" -> _),
          opt(dataCursor, "rtype").map("rtype" -> _),
          opt(dataCursor, "logintype").map("logintype" -> _)
        ).flatten
        setCookieUrl = buildUrl(cfg.nucHost, "/setCookie", setCookieParams)
        setCookieRes <- sendJson(
          Method.GET,
          setCookieUrl,
          baseHeaders(cfg, MgtvCrypto.DefaultReferer, Some(initialCookies)),
          cfg
        ).attempt
        mergedCookies = setCookieRes match
          case Right((_, extraCookies)) => initialCookies ++ extraCookies
          case Left(_)                  => initialCookies
        setCookieDataOpt = setCookieRes.toOption.map(_._1.hcursor.downField("data"))
        cookieVip = setCookieDataOpt.exists(d => bool(d, "isvip") || intOpt(d, "uvip").exists(_ > 0))
        resolvedUid = Option(rawUid)
          .filter(_.nonEmpty)
          .orElse(setCookieDataOpt.flatMap(d => opt(d, "uid").orElse(opt(d, "uuid"))))
          .orElse(mergedCookies.get("uuid").map(_.trim).filter(_.nonEmpty))
          .getOrElse("")
        resolvedTicket = Option(rawTicket)
          .filter(_.nonEmpty)
          .orElse(extractTicketFromCookies(mergedCookies))
          .getOrElse("")
        _ <- IO.raiseWhen(resolvedUid.isEmpty && resolvedTicket.isEmpty && mergedCookies.isEmpty)(
          MgtvFailure("mgtv_upstream", "Mango TV QR login succeeded without returning user uid or session ticket")
        )
        finalCookies =
          (if resolvedUid.nonEmpty && !mergedCookies.contains("uuid") then mergedCookies + ("uuid" -> resolvedUid) else mergedCookies)
        provisional = StoredMgtvCredentials(
          uuid = if resolvedUid.nonEmpty then resolvedUid else "unknown",
          ticket = resolvedTicket,
          cookies = finalCookies,
          nickname = nicknameOpt,
          avatarUrl = avatarOpt,
          isVip = qrVip || cookieVip,
          updatedAt = Some(Instant.ofEpochMilli(nowMs).toString)
        )
        refreshed <- fetchLoginUserProfile(provisional, cfg).attempt.map {
          case Right(updated) => updated
          case Left(_)        => provisional
        }
        curState <- stateRef.get
        nextState = curState.copy(
          credentials = Some(refreshed),
          updatedAt = Some(Instant.ofEpochMilli(nowMs).toString)
        )
        _ <- kv.putJson(StateKey, nextState) *> stateRef.set(nextState)
      yield refreshed
    }

  private def saveTempQrPng(scanUrl: String): IO[Option[Path]] = IO.blocking {
    MgtvCrypto.renderQrTextToPng(scanUrl).flatMap { bytes =>
      try
        Files.createDirectories(grootHome)
        val dest = grootHome.resolve("mgtv-login-qr.png").toAbsolutePath.normalize()
        Files.write(dest, bytes)
        Some(dest)
      catch case _: Throwable => None
    }
  }

  def logout: IO[MgtvLogoutResult] =
    authMutex.lock.surround {
      for
        cur <- stateRef.get
        nowMs <- clockEpochMs
        next = cur.copy(credentials = None, updatedAt = Some(Instant.ofEpochMilli(nowMs).toString))
        _ <- kv.putJson(StateKey, next) *> stateRef.set(next)
      yield MgtvLogoutResult(loggedOut = true, deviceId = cur.deviceId)
    }

  def whoami: IO[MgtvWhoami] =
    for
      cfg <- config
      st <- stateRef.get
      res <- st.credentials match
        case None =>
          IO.pure(MgtvWhoami(authenticated = false, deviceId = st.deviceId))
        case Some(cred) =>
          fetchLoginUserProfile(cred, cfg).attempt.flatMap {
            case Right(fresh) =>
              val saveIfChanged =
                if fresh != cred then
                  authMutex.lock.surround {
                    stateRef.get.flatMap { cur =>
                      val next = cur.copy(credentials = Some(fresh), updatedAt = fresh.updatedAt)
                      kv.putJson(StateKey, next) *> stateRef.set(next)
                    }
                  }
                else IO.unit
              saveIfChanged.as(
                MgtvWhoami(
                  authenticated = true,
                  deviceId = st.deviceId,
                  userId = Some(fresh.uuid),
                  nickname = fresh.nickname,
                  isVip = fresh.isVip,
                  avatarUrl = fresh.avatarUrl,
                  updatedAt = fresh.updatedAt
                )
              )
            case Left(e: MgtvFailure) if e.code == "mgtv_unauthorized" =>
              IO.pure(
                MgtvWhoami(
                  authenticated = false,
                  deviceId = st.deviceId,
                  userId = Option(cred.uuid).filter(_.nonEmpty),
                  nickname = cred.nickname,
                  warning = Some(e.getMessage)
                )
              )
            case Left(err) =>
              IO.pure(
                MgtvWhoami(
                  authenticated = true,
                  deviceId = st.deviceId,
                  userId = Option(cred.uuid).filter(_.nonEmpty),
                  nickname = cred.nickname,
                  isVip = cred.isVip,
                  avatarUrl = cred.avatarUrl,
                  updatedAt = cred.updatedAt,
                  warning = Some(err.getMessage)
                )
              )
          }
    yield res

  private def fetchLoginUserProfile(cred: StoredMgtvCredentials, cfg: MgtvConfig): IO[StoredMgtvCredentials] =
    for
      nowMs <- clockEpochMs
      tkt = effectiveTicket(cred)
      url = buildUrl(
        cfg.nucHost,
        "/user/get_login_user",
        Vector(
          Some("needVipIcon" -> "1"),
          Some("_support" -> "10000000"),
          Option.when(tkt.nonEmpty)("ticket" -> tkt),
          Option.when(cred.uuid.nonEmpty)("uuid" -> cred.uuid)
        ).flatten
      )
      (root, newCookies) <- sendJson(Method.GET, url, baseHeaders(cfg, MgtvCrypto.DefaultReferer, Some(cred.cookies)), cfg)
      c = root.hcursor
      code = intOpt(c, "code").getOrElse(-1)
      updated <-
        if code == 200 && c.downField("data").focus.exists(_.isObject) then
          val d = c.downField("data")
          val uid = opt(d, "uid").orElse(opt(d, "uuid")).getOrElse(cred.uuid)
          val nick = opt(d, "nickname").orElse(cred.nickname)
          val avatar = parseAvatarField(d.downField("avatar").focus).orElse(cred.avatarUrl)
          val vip =
            bool(d, "isvip") ||
              intOpt(d, "vip_id").exists(_ > 0) ||
              intOpt(d.downField("vipinfo"), "type").exists(_ > 0) ||
              intOpt(d.downField("vipInfo"), "isvip").exists(_ > 0)
          IO.pure(
            cred.copy(
              uuid = uid,
              cookies = cred.cookies ++ newCookies,
              nickname = nick,
              avatarUrl = avatar,
              isVip = vip,
              updatedAt = Some(Instant.ofEpochMilli(nowMs).toString)
            )
          )
        else if code == 401 || code == 1001 || code == 1002 || str(c, "msg").contains("未登录") then
          IO.raiseError(MgtvFailure("mgtv_unauthorized", "Mango TV login session expired; re-run groot mgtv login"))
        else
          IO.raiseError(MgtvFailure("mgtv_upstream", s"get_login_user returned code=$code msg=${str(c, "msg")}"))
    yield updated

  // --- Search (`mobileso.bz.mgtv.com/pc/search/v2`) ---

  def search(keyword: String, page: Int = 1, limit: Int = 15): IO[MgtvSearchResult] =
    val kw = keyword.trim
    if kw.isEmpty then IO.raiseError(MgtvFailure("invalid_mgtv", "keyword must not be blank"))
    else
      for
        cfg <- config
        st <- stateRef.get
        nowMs <- clockEpochMs
        isoTs = DateTimeFormatter.ISO_INSTANT.format(Instant.ofEpochMilli(nowMs).truncatedTo(java.time.temporal.ChronoUnit.SECONDS))
        signed = MgtvCrypto.signSearchParams(
          Map(
            "_support" -> "10000000",
            "did" -> st.deviceId,
            "pc" -> clamp(limit, 1, 50).toString,
            "pn" -> clamp(page, 1, 50).toString,
            "q" -> kw,
            "signNonce" -> UUID.randomUUID().toString.replace("-", ""),
            "signVersion" -> "1",
            "src" -> "mgtv",
            "timestamp" -> isoTs
          )
        )
        url = buildUrl(cfg.searchHost, "/pc/search/v2", signed)
        (root, _) <- sendJson(Method.GET, url, baseHeaders(cfg, MgtvCrypto.SearchReferer, st.credentials.map(_.cookies)), cfg)
        _ <- ensureApiCode200(root, "pc/search/v2")
        data = root.hcursor.downField("data")
        totalHits = intOpt(data, "totalHits").getOrElse(0)
        contents = arr(data.downField("contents").focus.getOrElse(Json.arr()))
        parsed = parseSearchContents(contents).take(clamp(limit, 1, 50))
      yield MgtvSearchResult(
        keyword = kw,
        page = clamp(page, 1, 50),
        totalHits = totalHits,
        items = parsed
      )

  private def parseSearchContents(contents: Vector[Json]): Vector[MgtvSearchItem] =
    val seen = scala.collection.mutable.HashSet.empty[String]
    val out = Vector.newBuilder[MgtvSearchItem]

    def emitIfFresh(item: MgtvSearchItem): Unit =
      val dedupKey = s"${item.cid.getOrElse("")}:${item.vid.getOrElse("")}:${item.playUrl}"
      if !seen.contains(dedupKey) then
        seen += dedupKey
        out += item

    contents.foreach { entry =>
      val ec = entry.hcursor
      val kind = opt(ec, "type").getOrElse("video")
      ec.downField("data").focus.foreach { dataFocus =>
        if dataFocus.isObject then
          val dc = dataFocus.hcursor
          val yearList = arr(dc.downField("yearList").focus.getOrElse(Json.arr()))
          if yearList.nonEmpty then
            yearList.foreach { yJson =>
              parseCardEntity(kind, yJson.hcursor).foreach(emitIfFresh)
            }
          else
            parseCardEntity(kind, dc).foreach(emitIfFresh)
        else if dataFocus.isArray then
          arr(dataFocus).foreach { elem =>
            parseCardEntity(kind, elem.hcursor).foreach(emitIfFresh)
          }
      }
    }
    out.result()

  private def parseCardEntity(kind: String, c: ACursor): Option[MgtvSearchItem] =
    val rawTitle = stripHtml(opt(c, "title").orElse(opt(c, "hitTitle")).getOrElse(""))
    if rawTitle.isEmpty then None
    else
      val sourceList = arr(c.downField("sourceList").focus.getOrElse(Json.arr()))
      if sourceList.nonEmpty then
        // Only select first-party Mango TV (`source == "imgo"` or mgtv.com URL), skipping external aggregator links
        val imgoOpt = sourceList.find { s =>
          val sc = s.hcursor
          val src = str(sc, "source").toLowerCase(Locale.ROOT)
          val u = str(sc, "url").toLowerCase(Locale.ROOT)
          src == "imgo" || src == "mgtv" || u.contains("mgtv.com/")
        }
        imgoOpt.flatMap { s =>
          val sc = s.hcursor
          val rawUrl = opt(sc, "url").orElse(opt(c, "url")).flatMap(MgtvCrypto.normalizeUrl)
          val videoList = arr(sc.downField("videoList").focus.getOrElse(Json.arr()))
          val firstEpVid = videoList.headOption.flatMap(v => opt(v.hcursor, "vid"))
          val firstEpUrl = videoList.headOption.flatMap(v => opt(v.hcursor, "url")).flatMap(MgtvCrypto.normalizeUrl)
          val (cidFromUrl, vidFromUrl) = extractIdsFromOptUrl(rawUrl)
          val (cidFromMore, _) = extractCidFromMoreUrl(opt(sc, "moreUrl"))
          val (cidFromEp, _) = extractIdsFromOptUrl(firstEpUrl)
          val cidOpt = opt(sc, "cid").orElse(cidFromUrl).orElse(cidFromMore).orElse(cidFromEp)
          val vidOpt = firstEpVid.orElse(opt(sc, "vid")).orElse(vidFromUrl)
          val playUrl = firstEpUrl.orElse(rawUrl).getOrElse(MgtvCrypto.canonicalPlayUrl(cidOpt, vidOpt))
          if cidOpt.isEmpty && vidOpt.isEmpty && !playUrl.contains("mgtv.com/") then None
          else
            val (categoryOpt, metaSummaryOpt) = parseDescLabels(c.downField("desc").focus)
            val epCountOpt = Option.when(videoList.nonEmpty)(videoList.size)
            val cornerBadge = opt(c.downField("rightTopCorner"), "text")
              .orElse(videoList.flatMap(v => opt(v.hcursor.downField("rightCorner"), "text")).headOption)
            Some(
              MgtvSearchItem(
                kind = kind,
                cid = cidOpt,
                vid = vidOpt,
                title = rawTitle,
                subtitle = opt(c, "subTitle").map(stripHtml).orElse(metaSummaryOpt),
                year = opt(c, "year"),
                category = categoryOpt,
                episodeCount = epCountOpt,
                updateInfo = opt(c, "updateInfo").orElse(opt(c, "playTime")),
                vipBadge = cornerBadge,
                score = opt(c, "score"),
                description = opt(c, "story").map(stripHtml),
                coverUrl = opt(c, "pic").flatMap(MgtvCrypto.normalizeUrl),
                playUrl = playUrl
              )
            )
        }
      else
        val normUrlOpt = opt(c, "url").flatMap(MgtvCrypto.normalizeUrl)
        val isMgtvUrl = normUrlOpt.exists(_.toLowerCase(Locale.ROOT).contains("mgtv.com/"))
        val (cidFromUrl, vidFromUrl) = extractIdsFromOptUrl(normUrlOpt)
        val cidOpt = opt(c, "cid").orElse(opt(c, "clipId")).orElse(cidFromUrl)
        val vidOpt = opt(c, "vid").orElse(vidFromUrl)
        if !isMgtvUrl && cidOpt.isEmpty && vidOpt.isEmpty then None
        else
          val (categoryOpt, metaSummaryOpt) = parseDescLabels(c.downField("desc").focus)
          Some(
            MgtvSearchItem(
              kind = kind,
              cid = cidOpt,
              vid = vidOpt,
              title = rawTitle,
              subtitle = opt(c, "subTitle").map(stripHtml).orElse(metaSummaryOpt),
              year = opt(c, "year"),
              category = categoryOpt,
              updateInfo = opt(c, "updateInfo").orElse(opt(c, "playTimeStr")),
              vipBadge = opt(c.downField("rightTopCorner"), "text"),
              score = opt(c, "score"),
              description = opt(c, "story").map(stripHtml),
              coverUrl = opt(c, "pic").flatMap(MgtvCrypto.normalizeUrl),
              playUrl = normUrlOpt.getOrElse(MgtvCrypto.canonicalPlayUrl(cidOpt, vidOpt))
            )
          )

  // --- Video Detail & Full Episode List (`video/info` + `episode/list` + history progress) ---

  def video(id: String, includeExtras: Boolean = false): IO[MgtvVideo] =
    for
      target <- IO.fromEither(MgtvCrypto.parseTarget(id).left.map(MgtvFailure("invalid_mgtv", _)))
      cfg <- config
      st <- stateRef.get
      cookiesOpt = st.credentials.map(_.cookies)
      (infoCursor, requestedVidOpt) <- resolveVideoInfoCursor(target, cfg, cookiesOpt)
      resolvedCidOpt = opt(infoCursor, "clipId").orElse(
        target match
          case ParsedMgtvTarget.Episode(cid, _) => cid
          case ParsedMgtvTarget.Collection(cid) => Some(cid)
          case ParsedMgtvTarget.NumericId(_)    => None
      )
      infoVidOpt = opt(infoCursor, "videoId")
      rawEpisodes <- fetchAllEpisodes(resolvedCidOpt, infoVidOpt.orElse(requestedVidOpt), cfg, cookiesOpt)
      intactOnly = rawEpisodes.filter(_.isIntact)
      selectedList =
        if includeExtras then rawEpisodes
        else if intactOnly.nonEmpty then intactOnly
        else rawEpisodes
      indexedEpisodes = selectedList.zipWithIndex.map { (ep, idx) => ep.copy(index = idx + 1) }
      primaryVid <- IO.fromOption(
        requestedVidOpt
          .orElse(indexedEpisodes.headOption.map(_.vid))
          .orElse(infoVidOpt)
      )(MgtvFailure("mgtv_not_found", s"Mango TV video '$id' not found"))
      detail = infoCursor.downField("detail")
      showTitle = opt(infoCursor, "clipName")
        .orElse(opt(infoCursor, "title"))
        .getOrElse(indexedEpisodes.headOption.map(_.title).getOrElse(primaryVid))
      epMatchOpt = indexedEpisodes.find(_.vid == primaryVid)
      videoTitle = epMatchOpt
        .map(_.title)
        .orElse(opt(infoCursor, "videoName"))
        .getOrElse(showTitle)
      durSec = epMatchOpt
        .map(_.durationSec)
        .filter(_ > 0L)
        .getOrElse(MgtvCrypto.parseDurationSec(str(infoCursor, "time")))

      // Best-effort cloud watch-history matching when logged in
      historyItems <- st.credentials match
        case Some(cred) => fetchHistoryItems(cred, limit = 30, unfinishedOnly = false, cfg).handleError(_ => Vector.empty)
        case None       => IO.pure(Vector.empty)
      matchedHistOpt = historyItems.find { h =>
        (resolvedCidOpt.isDefined && h.cid == resolvedCidOpt) ||
          h.vid == primaryVid ||
          indexedEpisodes.exists(_.vid == h.vid)
      }
      lastIdxOpt = matchedHistOpt.flatMap(h => indexedEpisodes.find(_.vid == h.vid).map(_.index))
    yield MgtvVideo(
      cid = resolvedCidOpt,
      vid = primaryVid,
      title = showTitle,
      videoTitle = videoTitle,
      category = opt(infoCursor, "fstlvlType").orElse(opt(detail, "fstlvlType")),
      description = opt(detail, "story").orElse(opt(infoCursor, "desc")).getOrElse(""),
      updateInfo = opt(detail, "updateInfo"),
      durationSec = durSec,
      vipRequired = epMatchOpt.exists(_.vipRequired),
      coverUrl = opt(infoCursor, "clipImage").orElse(opt(infoCursor, "videoImage")).flatMap(MgtvCrypto.normalizeUrl),
      playUrl = MgtvCrypto.canonicalPlayUrl(resolvedCidOpt, Some(primaryVid)),
      authenticated = st.credentials.isDefined,
      requestedVid = requestedVidOpt,
      progressSec = matchedHistOpt.map(_.watchSec),
      lastPlayVid = matchedHistOpt.map(_.vid),
      lastPlayIndex = lastIdxOpt,
      episodes = indexedEpisodes
    )

  private def resolveVideoInfoCursor(
      target: ParsedMgtvTarget,
      cfg: MgtvConfig,
      cookiesOpt: Option[Map[String, String]]
  ): IO[(ACursor, Option[String])] =
    def fetchBy(paramName: String, paramVal: String): IO[Option[ACursor]] =
      val url = buildUrl(cfg.pcwebHost, "/video/info", Vector("_support" -> "10000000", paramName -> paramVal))
      sendJson(Method.GET, url, baseHeaders(cfg, MgtvCrypto.DefaultReferer, cookiesOpt), cfg).map { (root, _) =>
        val info = root.hcursor.downField("data").downField("info")
        val hasTitle = opt(info, "videoId").isDefined || opt(info, "clipId").isDefined || opt(info, "title").isDefined
        Option.when(intOpt(root.hcursor, "code").contains(200) && hasTitle)(info)
      }

    target match
      case ParsedMgtvTarget.Episode(cidOpt, vid) =>
        fetchBy("vid", vid).flatMap {
          case Some(info) => IO.pure((info, Some(vid)))
          case None =>
            cidOpt.flatTraverse(fetchBy("cid", _)).flatMap {
              case Some(info) => IO.pure((info, Some(vid)))
              case None       => IO.raiseError(MgtvFailure("mgtv_not_found", s"Mango TV episode '$vid' not found"))
            }
        }
      case ParsedMgtvTarget.Collection(cid) =>
        fetchBy("cid", cid).flatMap {
          case Some(info) => IO.pure((info, None))
          case None       => IO.pure((Json.obj("clipId" -> Json.fromString(cid)).hcursor, None))
        }
      case ParsedMgtvTarget.NumericId(num) =>
        fetchBy("vid", num).flatMap {
          case Some(info) => IO.pure((info, Some(num)))
          case None =>
            fetchBy("cid", num).flatMap {
              case Some(info) => IO.pure((info, None))
              case None       => IO.raiseError(MgtvFailure("mgtv_not_found", s"Mango TV video or collection '$num' not found"))
            }
        }

  private def fetchAllEpisodes(
      cidOpt: Option[String],
      vidOpt: Option[String],
      cfg: MgtvConfig,
      cookiesOpt: Option[Map[String, String]]
  ): IO[Vector[MgtvEpisode]] =
    val keyParamOpt = cidOpt.map("collection_id" -> _).orElse(vidOpt.map("video_id" -> _))
    keyParamOpt match
      case None => IO.pure(Vector.empty)
      case Some(idParam) =>
        def fetchPage(page: Int): IO[(Int, Vector[MgtvEpisode])] =
          val url = buildUrl(
            cfg.pcwebHost,
            "/episode/list",
            Vector("_support" -> "10000000", idParam, "page" -> page.toString, "size" -> "50")
          )
          sendJson(Method.GET, url, baseHeaders(cfg, MgtvCrypto.DefaultReferer, cookiesOpt), cfg).map { (root, _) =>
            val data = root.hcursor.downField("data")
            val totalPages = intOpt(data, "total_page").getOrElse(1).max(1)
            val list = arr(data.downField("list").focus.getOrElse(Json.arr())).flatMap(j => parseEpisodeEntry(j.hcursor, cidOpt))
            (totalPages, list)
          }

        fetchPage(1).flatMap { (totalPages, firstBatch) =>
          val cappedTotal = math.min(totalPages, 6)
          if cappedTotal <= 1 then IO.pure(deduplicateEpisodes(firstBatch))
          else
            (2 to cappedTotal).toVector.traverse(fetchPage).map { rest =>
              deduplicateEpisodes(firstBatch ++ rest.flatMap(_._2))
            }
        }.handleError(_ => Vector.empty)

  private def parseEpisodeEntry(c: ACursor, fallbackCid: Option[String]): Option[MgtvEpisode] =
    opt(c, "video_id").map { vid =>
      val cidOpt = opt(c, "clip_id").orElse(opt(c, "src_clip_id")).orElse(fallbackCid)
      val epNum = opt(c, "t1")
      val sub = opt(c, "t2")
      val fullTitle = opt(c, "t3").orElse(sub).orElse(epNum).getOrElse(vid)
      val intactVal = opt(c, "isIntact").getOrElse("1")
      val cornerTexts = arr(c.downField("corner").focus.getOrElse(Json.arr())).flatMap(j => opt(j.hcursor, "font"))
      val isPreviewCorner = cornerTexts.exists(t => t == "预" || t.contains("预告"))
      val isVip = bool(c, "isvip") || cornerTexts.exists(_.equalsIgnoreCase("VIP"))
      val url = opt(c, "url")
        .flatMap(MgtvCrypto.normalizeUrl)
        .getOrElse(MgtvCrypto.canonicalPlayUrl(cidOpt, Some(vid)))
      MgtvEpisode(
        index = 0,
        vid = vid,
        cid = cidOpt,
        episodeNumber = epNum,
        title = fullTitle,
        subtitle = sub,
        durationSec = MgtvCrypto.parseDurationSec(str(c, "time")),
        vipRequired = isVip,
        isIntact = intactVal == "1" && !isPreviewCorner,
        publishedAt = opt(c, "t4").orElse(opt(c, "ts")),
        playUrl = url
      )
    }

  private def deduplicateEpisodes(eps: Vector[MgtvEpisode]): Vector[MgtvEpisode] =
    val seen = scala.collection.mutable.HashSet.empty[String]
    eps.filter { ep => seen.add(ep.vid) }

  // --- Cloud Watch History (`playhistory.bz.mgtv.com/playHistory/v2/get`) ---

  def history(limit: Int = 20, unfinishedOnly: Boolean = false): IO[MgtvHistoryPage] =
    for
      cfg <- config
      st <- stateRef.get
      cred <- IO.fromOption(st.credentials)(
        MgtvFailure("mgtv_unauthorized", "Not logged in to Mango TV; run groot mgtv login in terminal first")
      )
      items <- fetchHistoryItems(cred, clamp(limit, 1, 50), unfinishedOnly, cfg)
    yield MgtvHistoryPage(items)

  private def fetchHistoryItems(
      cred: StoredMgtvCredentials,
      limit: Int,
      unfinishedOnly: Boolean,
      cfg: MgtvConfig
  ): IO[Vector[MgtvHistoryItem]] =
    val tkt = effectiveTicket(cred)
    val url = buildUrl(
      cfg.historyHost,
      "/playHistory/v2/get",
      Vector(
        Some("_support" -> "10000000"),
        Some("uid" -> cred.uuid),
        Option.when(tkt.nonEmpty)("ticket" -> tkt),
        Some("pageSize" -> limit.toString),
        Some("from" -> "2"),
        Some("version" -> "5.0.0"),
        Some("isFilter" -> (if unfinishedOnly then "1" else "0"))
      ).flatten
    )
    sendJson(Method.GET, url, baseHeaders(cfg, MgtvCrypto.DefaultReferer, Some(cred.cookies)), cfg).flatMap { (root, _) =>
      val c = root.hcursor
      val code = intOpt(c, "code").getOrElse(-1)
      if code == 401 || code == 1001 || str(c, "msg").contains("未登录") then
        IO.raiseError(MgtvFailure("mgtv_unauthorized", "Mango TV session expired; re-run groot mgtv login"))
      else if code != 200 then
        IO.raiseError(MgtvFailure("mgtv_upstream", s"playHistory/v2/get failed (code=$code): ${str(c, "msg")}"))
      else
        val list = arr(c.downField("data").downField("playList").focus.getOrElse(Json.arr()))
        val parsed = list.flatMap { j =>
          val hc = j.hcursor
          opt(hc, "vid").map { vid =>
            val cidOpt = opt(hc, "pid").filter(_ != "0")
            val pType = intOpt(hc, "pType").getOrElse(3)
            val watchSec = longOpt(hc, "watchTime").getOrElse(0L).max(0L)
            val durSec = longOpt(hc, "duration").getOrElse(0L).max(0L)
            val finished = durSec > 0L && (watchSec >= durSec - 15L || (watchSec * 100L / durSec) >= 98L)
            val playUrl = pType match
              case 1 => s"https://www.mgtv.com/s/$vid.html"
              case 2 => cidOpt.fold(s"https://www.mgtv.com/s/$vid.html")(cid => s"https://www.mgtv.com/l/$cid/$vid.html")
              case _ => MgtvCrypto.canonicalPlayUrl(cidOpt, Some(vid))
            MgtvHistoryItem(
              vid = vid,
              cid = cidOpt,
              title = opt(hc, "vName").getOrElse(vid),
              watchSec = watchSec,
              durationSec = durSec,
              finished = finished,
              nextVid = opt(hc, "nextVid").filter(_ != "0"),
              viewedAt = longOpt(hc, "updateTime").getOrElse(0L),
              playUrl = playUrl
            )
          }
        }
        IO.pure(parsed.take(limit))
    }

  // --- Channel Catalog & Trending Feed (`pianku.api.mgtv.com/rider/list/pcweb/v3`) ---

  def feed(
      channel: MgtvChannel = MgtvChannel.variety,
      sort: MgtvFeedSort = MgtvFeedSort.hot,
      page: Int = 1,
      limit: Int = 20
  ): IO[MgtvFeedPage] =
    for
      cfg <- config
      st <- stateRef.get
      pn = clamp(page, 1, 50)
      pc = clamp(limit, 1, 50)
      url = buildUrl(
        cfg.piankuHost,
        "/rider/list/pcweb/v3",
        Vector(
          "platform" -> "pcweb",
          "channelId" -> channel.channelId.toString,
          "sort" -> sort.sortCode,
          "pn" -> pn.toString,
          "pc" -> pc.toString,
          "_support" -> "10000000"
        )
      )
      (root, _) <- sendJson(Method.GET, url, baseHeaders(cfg, MgtvCrypto.DefaultReferer, st.credentials.map(_.cookies)), cfg)
      _ <- ensureApiCode200(root, "pianku/v3")
      data = root.hcursor.downField("data")
      hasMore = bool(data, "hasMore")
      docs = arr(data.downField("hitDocs").focus.getOrElse(Json.arr()))
      items = docs.flatMap { j =>
        val hc = j.hcursor
        opt(hc, "title").map(stripHtml).filter(_.nonEmpty).flatMap { title =>
          val cidOpt = opt(hc, "clipId")
          val vidOpt = opt(hc, "playPartId")
          Option.when(cidOpt.isDefined || vidOpt.isDefined) {
            MgtvFeedItem(
              cid = cidOpt,
              vid = vidOpt,
              title = title,
              subtitle = opt(hc, "subtitle").map(stripHtml),
              updateInfo = opt(hc, "updateInfo"),
              vipBadge = opt(hc.downField("rightCorner"), "text"),
              coverUrl = opt(hc, "img").flatMap(MgtvCrypto.normalizeUrl),
              playUrl = MgtvCrypto.canonicalPlayUrl(cidOpt, vidOpt)
            )
          }
        }
      }
    yield MgtvFeedPage(
      channel = channel,
      sort = sort,
      page = pn,
      hasMore = hasMore,
      items = items.take(pc)
    )

  // --- Domestic `pcweb` HLS Stream & Subtitle Resolver (`player/video` -> `player/getSource` -> CDN `info`) ---

  def stream(ids: List[String], quality: Option[MgtvVideoQuality]): IO[MgtvStreamResult] =
    val cleaned = ids.map(s => Option(s).map(_.trim).getOrElse("")).filter(_.nonEmpty).distinct
    if cleaned.isEmpty || cleaned.size > 20 then
      IO.raiseError(MgtvFailure("invalid_mgtv", "ids must contain 1..20 non-blank Mango TV video IDs or URLs"))
    else
      for
        cfg <- config
        st <- stateRef.get
        wanted = quality.getOrElse(cfg.defaultQuality)
        outcomes <- cleaned.toVector.parTraverseN(4) { rawId =>
          resolveSingleStream(rawId, wanted, st, cfg).attempt.map(rawId -> _)
        }
        resolved = outcomes.collect { case (_, Right(s)) => s }
        skipped = outcomes.collect { case (rawId, Left(_)) => rawId }
        _ <-
          if resolved.nonEmpty then IO.unit
          else
            outcomes.collectFirst { case (_, Left(err)) => err } match
              case Some(err) => IO.raiseError(err)
              case None      => IO.raiseError(MgtvFailure("mgtv_not_playable", "No playable Mango TV streams resolved"))
      yield MgtvStreamResult(
        requestedCount = cleaned.size,
        resolvedCount = resolved.size,
        referer = MgtvCrypto.DefaultReferer,
        streams = resolved,
        skippedIds = skipped
      )

  private def resolveSingleStream(
      rawId: String,
      wanted: MgtvVideoQuality,
      st: StoredMgtvState,
      cfg: MgtvConfig
  ): IO[MgtvResolvedStream] =
    for
      target <- IO.fromEither(MgtvCrypto.parseTarget(rawId).left.map(MgtvFailure("invalid_mgtv", _)))
      cookiesOpt = st.credentials.map(_.cookies)
      vid <- target match
        case ParsedMgtvTarget.Episode(_, v) => IO.pure(v)
        case ParsedMgtvTarget.Collection(cid) =>
          fetchAllEpisodes(Some(cid), None, cfg, cookiesOpt).flatMap { eps =>
            val chosen = eps.find(_.isIntact).orElse(eps.headOption)
            IO.fromOption(chosen.map(_.vid))(
              MgtvFailure("mgtv_not_found", s"Collection '$cid' contains no playable episodes")
            )
          }
        case ParsedMgtvTarget.NumericId(num) =>
          // Most callers pass vid directly; if player/video rejects as non-existent, fallback to collection's first episode
          IO.pure(num)
      streamRes <- resolveVidStream(vid, wanted, st, cfg).recoverWith {
        case e: MgtvFailure if e.code == "mgtv_not_found" && target.isInstanceOf[ParsedMgtvTarget.NumericId] =>
          fetchAllEpisodes(Some(vid), None, cfg, cookiesOpt).flatMap { eps =>
            eps.find(_.isIntact).orElse(eps.headOption) match
              case Some(firstEp) if firstEp.vid != vid => resolveVidStream(firstEp.vid, wanted, st, cfg)
              case _                                   => IO.raiseError(e)
          }
      }
    yield streamRes

  private def resolveVidStream(
      vid: String,
      wanted: MgtvVideoQuality,
      st: StoredMgtvState,
      cfg: MgtvConfig
  ): IO[MgtvResolvedStream] =
    for
      nowMs <- clockEpochMs
      tk2 = MgtvCrypto.generateTk2(st.deviceId, nowMs / 1000L)
      cookiesOpt = st.credentials.map(_.cookies)
      tktOpt = st.credentials.map(effectiveTicket).filter(_.nonEmpty)
      pvUrl = buildUrl(
        cfg.pcwebHost,
        "/player/video",
        Vector(
          Some("_support" -> "10000000"),
          Some("tk2" -> tk2),
          Some("video_id" -> vid),
          Some("did" -> st.deviceId),
          Some("type" -> "pch5"),
          Some("auth_mode" -> "1"),
          Some("src" -> "mgtv"),
          Some("abroad" -> "0"),
          Some("allowedRC" -> "1"),
          tktOpt.map("ticket" -> _)
        ).flatten
      )
      (pvRoot, _) <- sendJson(Method.GET, pvUrl, baseHeaders(cfg, MgtvCrypto.DefaultReferer, cookiesOpt), cfg)
      pvCode = intOpt(pvRoot.hcursor, "code").getOrElse(-1)
      _ <-
        if pvCode == 200 then IO.unit
        else if pvCode == 404 || pvCode == 40001 || str(pvRoot.hcursor, "msg").contains("不存在") then
          IO.raiseError(MgtvFailure("mgtv_not_found", s"Mango TV video '$vid' not found"))
        else if pvCode == 40005 then
          IO.raiseError(MgtvFailure("mgtv_forbidden", s"Mango TV geo/copyright restriction on '$vid': ${str(pvRoot.hcursor, "msg")}"))
        else
          IO.raiseError(MgtvFailure("mgtv_upstream", s"player/video failed for '$vid' (code=$pvCode): ${str(pvRoot.hcursor, "msg")}"))

      pvData = pvRoot.hcursor.downField("data")
      pm2 <- IO.fromOption(opt(pvData.downField("atc"), "pm2"))(
        MgtvFailure("mgtv_upstream", s"Missing atc.pm2 token for video '$vid'")
      )
      info = pvData.downField("info")
      title = opt(info, "title")
        .orElse(opt(info, "series"))
        .getOrElse(vid)
      cidOpt = opt(info, "collection_id").orElse(opt(info, "clip_id"))
      durationSec = longOpt(info, "duration").getOrElse(0L).max(0L)
      infoVip = bool(info, "isvip") || intOpt(info, "paymark").exists(_ > 0)

      gsUrl = buildUrl(
        cfg.pcwebHost,
        "/player/getSource",
        Vector(
          Some("_support" -> "10000000"),
          Some("tk2" -> tk2),
          Some("pm2" -> pm2),
          Some("did" -> st.deviceId),
          Some("video_id" -> vid),
          Some("type" -> "pch5"),
          Some("auth_mode" -> "1"),
          Some("supportMse" -> "1"),
          Some("definitionType" -> "2"),
          Some("src" -> "intelmgtv"),
          Some("abroad" -> "0"),
          Some("allowedRC" -> "1"),
          tktOpt.map("ticket" -> _)
        ).flatten
      )
      (gsRoot, _) <- sendJson(Method.GET, gsUrl, baseHeaders(cfg, MgtvCrypto.DefaultReferer, cookiesOpt), cfg)
      gsCode = intOpt(gsRoot.hcursor, "code").getOrElse(-1)
      _ <-
        if gsCode == 200 then IO.unit
        else if gsCode == 40005 then
          IO.raiseError(MgtvFailure("mgtv_forbidden", s"Mango TV regional/copyright restriction on '$vid': ${str(gsRoot.hcursor, "msg")}"))
        else if gsCode == 401 || gsCode == 403 || str(gsRoot.hcursor, "msg").contains("会员") || str(gsRoot.hcursor, "msg").contains("VIP") then
          IO.raiseError(MgtvFailure("mgtv_vip_required", s"Mango TV VIP membership required for video '$vid'"))
        else
          IO.raiseError(MgtvFailure("mgtv_upstream", s"player/getSource failed for '$vid' (code=$gsCode): ${str(gsRoot.hcursor, "msg")}"))

      gsData = gsRoot.hcursor.downField("data")
      domains = arr(gsData.downField("stream_domain").focus.getOrElse(Json.arr()))
        .flatMap(_.asString)
        .flatMap(d => sanitizeTrustedMgtvUrl(d, cfg))
      primaryDomain <- IO.fromOption(domains.headOption)(
        MgtvFailure("mgtv_not_playable", s"No trusted stream_domain returned for video '$vid'")
      )

      rawStreams = arr(gsData.downField("stream").focus.getOrElse(Json.arr()))
      parsedStreams = rawStreams.flatMap { j =>
        val sc = j.hcursor
        val relUrlOpt = opt(sc, "url")
        val defNum = intOpt(sc, "def").getOrElse(0)
        val label = opt(sc, "standardName").orElse(opt(sc, "name")).getOrElse(s"def-$defNum")
        val qual = mapDefinitionToQuality(defNum, label)
        val vipFlag = bool(sc, "vip")
        val bitrate = intOpt(sc, "filebitrate").getOrElse(0)
        val codec = opt(sc, "videoFormat").getOrElse("H264")
        Some(StreamEntry(qual, label, bitrate, codec, vipFlag, relUrlOpt))
      }
      playableEntries = parsedStreams.filter(_.relativeUrl.isDefined)
      chosen <-
        if playableEntries.isEmpty then
          if parsedStreams.exists(_.vip) || infoVip then
            IO.raiseError(
              MgtvFailure(
                "mgtv_vip_required",
                s"Video '$title' ($vid) requires Mango TV VIP login; run groot mgtv login with a VIP account"
              )
            )
          else
            IO.raiseError(MgtvFailure("mgtv_not_playable", s"No playable HLS stream available for video '$vid'"))
        else
          val withinCap = playableEntries.filter(_.quality.rank <= wanted.rank)
          val pool = if withinCap.nonEmpty then withinCap else playableEntries
          IO.pure(
            pool.maxBy(e => (if withinCap.nonEmpty then e.quality.rank else -e.quality.rank, e.bitrateKbps))
          )

      dispatchUrl <- IO.fromOption(resolveDispatchUrl(primaryDomain, chosen.relativeUrl.get, cfg))(
        MgtvFailure("mgtv_upstream", s"Untrusted dispatch stream URL for video '$vid'")
      )
      (dispRoot, _) <- sendJson(Method.GET, dispatchUrl, baseHeaders(cfg, MgtvCrypto.DefaultReferer, cookiesOpt), cfg)
      m3u8Url <- IO.fromOption(opt(dispRoot.hcursor, "info").flatMap(u => sanitizeTrustedMgtvUrl(u, cfg)))(
        MgtvFailure("mgtv_not_playable", s"Mango TV CDN dispatcher returned no playable m3u8 URL for '$vid'")
      )
      subs <- fetchSubtitlesBestEffort(vid, primaryDomain, cfg, cookiesOpt)
    yield MgtvResolvedStream(
      vid = vid,
      cid = cidOpt,
      title = title,
      durationSec = durationSec,
      url = m3u8Url,
      quality = chosen.quality,
      qualityLabel = chosen.label,
      bitrateKbps = chosen.bitrateKbps,
      codec = chosen.codec,
      vipRequired = chosen.vip || infoVip,
      subtitles = subs
    )

  private def fetchSubtitlesBestEffort(
      vid: String,
      streamDomain: String,
      cfg: MgtvConfig,
      cookiesOpt: Option[Map[String, String]]
  ): IO[Vector[MgtvSubtitleTrack]] =
    val titleUrl = buildUrl(cfg.pcwebHost, "/video/title", Vector("videoId" -> vid, "_support" -> "10000000"))
    sendJson(Method.GET, titleUrl, baseHeaders(cfg, MgtvCrypto.DefaultReferer, cookiesOpt), cfg)
      .flatMap { (root, _) =>
        val entries = arr(root.hcursor.downField("data").downField("title").focus.getOrElse(Json.arr()))
        entries.take(6).traverseFilter { j =>
          val sc = j.hcursor
          val lang = opt(sc, "captionSimpleName").getOrElse("zh").toLowerCase(Locale.ROOT)
          val name = opt(sc, "name").getOrElse(lang)
          opt(sc, "url").flatMap(rel => resolveDispatchUrl(streamDomain, rel, cfg)) match
            case None => IO.pure(None)
            case Some(dispUrl) =>
              sendJson(Method.GET, dispUrl, baseHeaders(cfg, MgtvCrypto.DefaultReferer, cookiesOpt), cfg)
                .map { (subRoot, _) =>
                  opt(subRoot.hcursor, "info")
                    .flatMap(u => sanitizeTrustedMgtvUrl(u, cfg))
                    .map(u => MgtvSubtitleTrack(lang = lang, name = name, url = u))
                }
                .handleError(_ => None)
        }
      }
      .handleError(_ => Vector.empty)

  // --- HTTP & Parsing Helpers ---

  private def sendJson(
      method: Method,
      rawUrl: String,
      headers: Headers,
      cfg: MgtvConfig
  ): IO[(Json, Map[String, String])] =
    val timeout = Contracts.parseDuration(cfg.timeout)
    IO.fromEither(Uri.fromString(rawUrl).left.map(e => MgtvFailure("invalid_mgtv", s"Malformed URL: ${e.message}")))
      .flatMap { uri =>
        val req = Request[IO](method = method, uri = uri, headers = headers)
        http
          .run(req)
          .use { resp =>
            readDecoded(resp, cfg.maxResponseBytes).flatMap { bytes =>
              val setCookies = parseSetCookies(resp.headers)
              val bodyText = new String(bytes, UTF_8).trim
              val status = resp.status.code
              if status == 429 then
                IO.raiseError(MgtvFailure("mgtv_rate_limited", "Mango TV rate limit exceeded (HTTP 429)"))
              else if status == 401 then
                parseJson(bodyText).toOption match
                  case Some(j) => IO.pure((j, setCookies))
                  case None    => IO.raiseError(MgtvFailure("mgtv_unauthorized", "Mango TV rejected request with HTTP 401"))
              else if status == 403 then
                IO.raiseError(MgtvFailure("mgtv_forbidden", "Mango TV upstream access denied (HTTP 403)"))
              else if status >= 500 then
                IO.raiseError(MgtvFailure("mgtv_upstream", s"Mango TV upstream returned HTTP $status"))
              else
                val unwrapped = stripJsonpIfPresent(bodyText)
                parseJson(unwrapped) match
                  case Right(json) => IO.pure((json, setCookies))
                  case Left(_) =>
                    IO.raiseError(MgtvFailure("mgtv_upstream", s"Invalid JSON from Mango TV (HTTP $status)"))
            }
          }
          .timeoutTo(
            timeout,
            IO.raiseError(MgtvFailure("mgtv_timeout", s"Mango TV request timed out after ${cfg.timeout}"))
          )
      }

  private def readDecoded(resp: Response[IO], cap: Int): IO[Array[Byte]] =
    if Set(204, 205, 304)(resp.status.code) then IO.pure(Array.emptyByteArray)
    else
      val encs = resp.headers.headers
        .filter(_.name == CIString("Content-Encoding"))
        .flatMap(_.value.split(",").toList.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty))
      val stream =
        if encs.forall(Set("gzip", "x-gzip", "deflate", "identity")) then
          encs.reverse.foldLeft(resp.body) {
            case (s, "gzip" | "x-gzip") => s.through(Compression[IO].gunzip()).flatMap(_.content)
            case (s, "deflate")         => s.through(Compression[IO].inflate(InflateParams()))
            case (s, _)                 => s
          }
        else resp.body
      stream.take(cap.toLong + 1L).compile.to(Array).flatMap { raw =>
        if raw.length > cap then
          IO.raiseError(MgtvFailure("mgtv_limit", s"Mango TV response exceeds ${cap / 1024} KiB limit"))
        else IO.pure(raw)
      }

object MgtvService:
  val StateKey = "mgtv:state"

  private val TrustedHostSuffixes = Vector(
    "mgtv.com",
    "hitv.com",
    "imgo.tv",
    "hunantv.com"
  )

  private final case class StreamEntry(
      quality: MgtvVideoQuality,
      label: String,
      bitrateKbps: Int,
      codec: String,
      vip: Boolean,
      relativeUrl: Option[String]
  )

  def liveResource(ctx: ServerContext, config: IO[MgtvConfig]): Resource[IO, MgtvService] =
    resource(
      kv = ctx.kv,
      grootHome = ctx.home,
      config = config,
      httpClient = Some(ctx.http)
    )

  def resource(
      kv: KvService,
      grootHome: Path,
      config: IO[MgtvConfig],
      httpClient: Option[HttpClient] = None,
      clockEpochMs: IO[Long] = IO.realTime.map(_.toMillis)
  ): Resource[IO, MgtvService] =
    for
      jdk <- JdkHttp.sharedOrManaged(httpClient)
      http = JdkHttp.fromJdkClient(jdk)
      authMutex <- Resource.eval(Mutex[IO])
      initialState <- Resource.eval(loadOrInitState(kv, clockEpochMs))
      stateRef <- Resource.eval(Ref.of[IO, StoredMgtvState](initialState))
    yield new MgtvService(
      grootHome = grootHome,
      kv = kv,
      stateRef = stateRef,
      authMutex = authMutex,
      http = http,
      config = config,
      clockEpochMs = clockEpochMs
    )

  private def loadOrInitState(kv: KvService, clockEpochMs: IO[Long]): IO[StoredMgtvState] =
    kv.decodeJson[StoredMgtvState](StateKey).flatMap {
      case Some(Right(existing)) if existing.deviceId.trim.nonEmpty =>
        IO.pure(existing)
      case _ =>
        for
          nowMs <- clockEpochMs
          fresh = StoredMgtvState(
            deviceId = UUID.randomUUID().toString,
            credentials = None,
            updatedAt = Some(Instant.ofEpochMilli(nowMs).toString)
          )
          _ <- kv.putJson(StateKey, fresh)
        yield fresh
    }

  private def buildUrl(host: String, path: String, queryParams: Vector[(String, String)]): String =
    val base = host.trim.stripSuffix("/")
    val cleanPath = if path.startsWith("/") then path else s"/$path"
    if queryParams.isEmpty then s"$base$cleanPath"
    else
      val qs = queryParams
        .map { (k, v) => s"${URLEncoder.encode(k, UTF_8)}=${URLEncoder.encode(v, UTF_8)}" }
        .mkString("&")
      s"$base$cleanPath?$qs"

  private def baseHeaders(
      cfg: MgtvConfig,
      referer: String,
      cookiesOpt: Option[Map[String, String]]
  ): Headers =
    val base = Vector(
      Header.Raw(CIString("User-Agent"), cfg.userAgent.trim),
      Header.Raw(CIString("Referer"), referer),
      Header.Raw(CIString("Accept"), "application/json, text/plain, */*"),
      Header.Raw(CIString("Accept-Encoding"), "gzip, deflate")
    )
    val cookieHdr = cookiesOpt
      .map(_.filter((k, v) => k.trim.nonEmpty && v.trim.nonEmpty))
      .filter(_.nonEmpty)
      .map { m =>
        val joined = m.toVector.sortBy(_._1).map((k, v) => s"$k=$v").mkString("; ")
        Header.Raw(CIString("Cookie"), joined)
      }
    Headers((base ++ cookieHdr).toList)

  private def parseSetCookies(headers: Headers): Map[String, String] =
    headers.headers
      .filter(_.name == CIString("Set-Cookie"))
      .flatMap { h =>
        val firstPair = h.value.takeWhile(_ != ';').trim
        val eqIdx = firstPair.indexOf('=')
        if eqIdx > 0 then
          val name = firstPair.substring(0, eqIdx).trim
          val value = firstPair.substring(eqIdx + 1).trim
          if name.nonEmpty && value.nonEmpty && !value.equalsIgnoreCase("deleted") then Some(name -> value)
          else None
        else None
      }
      .toMap

  private def extractTicketFromCookies(cookies: Map[String, String]): Option[String] =
    cookies
      .get("HDCN")
      .flatMap(raw => """\b([A-Za-z0-9]{8,128})\b""".r.findFirstIn(raw))
      .orElse(cookies.get("PCTOKEN").map(_.trim).filter(_.nonEmpty))
      .orElse(cookies.get("ticket").map(_.trim).filter(_.nonEmpty))

  private def effectiveTicket(cred: StoredMgtvCredentials): String =
    Option(cred.ticket).map(_.trim).filter(_.nonEmpty).orElse(extractTicketFromCookies(cred.cookies)).getOrElse("")

  private def parseAvatarField(focusOpt: Option[Json]): Option[String] =
    focusOpt.flatMap { j =>
      j.asString match
        case Some(raw) =>
          val trimmed = raw.trim
          if trimmed.startsWith("{") then
            parseJson(trimmed).toOption.flatMap { parsed =>
              val c = parsed.hcursor
              opt(c, "l").orElse(opt(c, "m")).orElse(opt(c, "s")).flatMap(MgtvCrypto.normalizeUrl)
            }
          else MgtvCrypto.normalizeUrl(trimmed)
        case None =>
          val c = j.hcursor
          opt(c, "l").orElse(opt(c, "m")).orElse(opt(c, "s")).flatMap(MgtvCrypto.normalizeUrl)
    }

  private def ensureApiCode200(root: Json, endpoint: String): IO[Unit] =
    val c = root.hcursor
    intOpt(c, "code") match
      case Some(200) => IO.unit
      case Some(401) => IO.raiseError(MgtvFailure("mgtv_unauthorized", s"$endpoint returned code=401: ${str(c, "msg")}"))
      case Some(403) | Some(40005) =>
        IO.raiseError(MgtvFailure("mgtv_forbidden", s"$endpoint access denied: ${str(c, "msg")}"))
      case Some(other) =>
        IO.raiseError(MgtvFailure("mgtv_upstream", s"$endpoint failed (code=$other): ${str(c, "msg")}"))
      case None => IO.unit

  private def mapDefinitionToQuality(defNum: Int, label: String): MgtvVideoQuality =
    val upper = label.toUpperCase(Locale.ROOT)
    if defNum >= 4 || upper.contains("1080") || upper.contains("蓝光") || upper.contains("4K") then MgtvVideoQuality.fhd
    else if defNum == 3 || upper.contains("720") || upper.contains("超清") then MgtvVideoQuality.qhd
    else if defNum == 2 || upper.contains("576") || upper.contains("540") || upper.contains("高清") then MgtvVideoQuality.hd
    else MgtvVideoQuality.sd

  private def resolveDispatchUrl(domain: String, relOrAbs: String, cfg: MgtvConfig): Option[String] =
    val trimmed = relOrAbs.trim
    val combined =
      if trimmed.startsWith("http://") || trimmed.startsWith("https://") then trimmed
      else if trimmed.startsWith("//") then "https:" + trimmed
      else domain.stripSuffix("/") + "/" + trimmed.stripPrefix("/")
    sanitizeTrustedMgtvUrl(combined, cfg)

  private def sanitizeTrustedMgtvUrl(rawUrl: String, cfg: MgtvConfig): Option[String] =
    val normalized = MgtvCrypto.normalizeUrl(rawUrl).getOrElse(Option(rawUrl).map(_.trim).getOrElse(""))
    Uri.fromString(normalized).toOption.flatMap { uri =>
      val scheme = uri.scheme.map(_.value.toLowerCase(Locale.ROOT)).getOrElse("")
      val host = uri.host.map(_.value.toLowerCase(Locale.ROOT)).getOrElse("")
      val allowLocalMock =
        cfg.pcwebHost.contains("127.0.0.1") ||
          cfg.pcwebHost.contains("localhost") ||
          cfg.nucHost.contains("127.0.0.1") ||
          cfg.nucHost.contains("localhost")
      val isLocal = allowLocalMock && (host == "127.0.0.1" || host == "localhost") && (scheme == "http" || scheme == "https")
      val isTrustedCdn =
        (scheme == "https" || scheme == "http") &&
          uri.userInfo.isEmpty &&
          TrustedHostSuffixes.exists(sfx => host == sfx || host.endsWith(s".$sfx"))
      Option.when(isLocal || isTrustedCdn)(uri.renderString)
    }

  private def extractIdsFromOptUrl(urlOpt: Option[String]): (Option[String], Option[String]) =
    urlOpt.flatMap(u => MgtvCrypto.parseTarget(u).toOption) match
      case Some(ParsedMgtvTarget.Episode(cidOpt, vid)) => (cidOpt, Some(vid))
      case Some(ParsedMgtvTarget.Collection(cid))      => (Some(cid), None)
      case _                                           => (None, None)

  private def extractCidFromMoreUrl(moreUrlOpt: Option[String]): (Option[String], Option[String]) =
    val cidOpt = moreUrlOpt.flatMap { u =>
      """(?:[?&]cid=)(\d{3,20})""".r.findFirstMatchIn(u).map(_.group(1))
    }
    (cidOpt, None)

  private def parseDescLabels(descFocus: Option[Json]): (Option[String], Option[String]) =
    descFocus match
      case Some(j) if j.isArray =>
        val pairs = arr(j).flatMap { elem =>
          val ec = elem.hcursor
          val lbl = str(ec, "label").replace("：", "").replace(":", "").trim
          val txt = stripHtml(str(ec, "text"))
          Option.when(txt.nonEmpty)(lbl -> txt)
        }
        val cat = pairs.collectFirst { case (l, t) if l.contains("类型") => t }
        val summary = Option.when(pairs.nonEmpty)(
          pairs.take(3).map((l, t) => if l.nonEmpty then s"$l:$t" else t).mkString(" / ")
        )
        (cat, summary)
      case Some(j) if j.isString =>
        val txt = stripHtml(j.asString.getOrElse(""))
        (None, Option.when(txt.nonEmpty)(txt))
      case _ => (None, None)

  private val HtmlTagRe = "<[^>]+>".r
  private def stripHtml(raw: String): String =
    HtmlTagRe.replaceAllIn(Option(raw).getOrElse(""), "").replace("&quot;", "\"").replace("&amp;", "&").trim

  private val JsonpRe = """^[A-Za-z0-9_$]+\(([\s\S]*)\);?$""".r
  private def stripJsonpIfPresent(raw: String): String =
    raw match
      case JsonpRe(inner) => inner.trim
      case other          => other

  private def clamp(v: Int, min: Int, max: Int): Int = math.max(min, math.min(max, v))
  private def str(c: ACursor, k: String): String =
    c.get[Option[String]](k).toOption.flatten.map(_.trim).getOrElse("")
  private def opt(c: ACursor, k: String): Option[String] =
    c.get[Option[String]](k)
      .toOption
      .flatten
      .orElse(c.get[Long](k).toOption.map(_.toString))
      .map(_.trim)
      .filter(_.nonEmpty)
  private def intOpt(c: ACursor, k: String): Option[Int] =
    c.get[Int](k)
      .toOption
      .orElse(c.get[Long](k).toOption.map(_.toInt))
      .orElse(c.get[String](k).toOption.flatMap(_.trim.toIntOption))
  private def longOpt(c: ACursor, k: String): Option[Long] =
    c.get[Long](k)
      .toOption
      .orElse(c.get[Double](k).toOption.map(_.toLong))
      .orElse(c.get[String](k).toOption.flatMap(_.trim.toLongOption))
  private def bool(c: ACursor, k: String): Boolean =
    c.get[Boolean](k)
      .orElse(c.get[Int](k).map(_ != 0))
      .orElse(c.get[String](k).map(s => s == "1" || s.equalsIgnoreCase("true")))
      .getOrElse(false)
  private def arr(j: Json): Vector[Json] = j.asArray.getOrElse(Vector.empty)
