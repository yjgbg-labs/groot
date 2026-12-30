package groot.qishui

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
import groot.decide.{DecideChoiceRequest, DecideChoiceResult, DecideFailure, DecideModule, DecideOption, DecideService}
import groot.mpv.{MpvFailure, MpvLoopMode, MpvModule, MpvPlayRequest, MpvService, MpvValidation}
import io.circe.{ACursor, HCursor, Json}
import io.circe.parser.parse as parseJson
import java.net.{URLDecoder, URLEncoder}
import java.net.http.HttpClient
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.{Base64, Locale, UUID}
import java.util.concurrent.ConcurrentHashMap
import org.http4s.{Header, Headers, Method, Query, Request, Response, Uri}
import org.http4s.client.Client
import org.typelevel.ci.CIString
import scala.concurrent.duration.*

private[qishui] trait QishuiPlayerBridge:
  def playQueue(
      req: MpvPlayRequest,
      itemOptions: Vector[Map[String, String]]
  ): IO[Unit]

private[qishui] object QishuiPlayerBridge:
  val Unavailable: QishuiPlayerBridge = new QishuiPlayerBridge:
    override def playQueue(req: MpvPlayRequest, itemOptions: Vector[Map[String, String]]): IO[Unit] =
      IO.raiseError(QishuiFailure("qishui_unavailable", "Local mpv service is not attached to QishuiService"))

  def live(mpv: MpvService): QishuiPlayerBridge = new QishuiPlayerBridge:
    override def playQueue(req: MpvPlayRequest, itemOptions: Vector[Map[String, String]]): IO[Unit] =
      mpv.playWithItemOptions(req, itemOptions).void.adaptError {
        case e: MpvFailure =>
          val mapped = e.code match
            case "invalid_mpv"     => "invalid_qishui"
            case "mpv_unavailable" => "qishui_unavailable"
            case "mpv_timeout"     => "qishui_timeout"
            case _                 => "qishui_upstream"
          QishuiFailure(mapped, s"mpv playback failed (${e.code}): ${e.getMessage}")
      }

private[qishui] trait QishuiDecideBridge:
  def chooseCandidate(req: DecideChoiceRequest): IO[DecideChoiceResult]

private[qishui] object QishuiDecideBridge:
  val Unavailable: QishuiDecideBridge = new QishuiDecideBridge:
    override def chooseCandidate(req: DecideChoiceRequest): IO[DecideChoiceResult] =
      IO.raiseError(QishuiFailure("qishui_unavailable", "Local DecideService is not attached to QishuiService"))

  def live(decide: DecideService): QishuiDecideBridge = new QishuiDecideBridge:
    override def chooseCandidate(req: DecideChoiceRequest): IO[DecideChoiceResult] =
      decide.choice(req).adaptError {
        case e: DecideFailure =>
          val mapped = e.code match
            case "invalid_decide"     => "invalid_qishui"
            case "decide_unavailable" => "qishui_unavailable"
            case "decide_timeout"     => "qishui_timeout"
            case _                    => "qishui_upstream"
          QishuiFailure(mapped, s"Decision model failed (${e.code}): ${e.getMessage}")
      }

final class QishuiService private (
    grootHome: Path,
    kv: KvService,
    stateRef: Ref[IO, StoredQishuiState],
    clientTokenRef: Ref[IO, Option[String]],
    likedCacheRef: Ref[IO, Option[(String, String)]],
    feedCounters: ConcurrentHashMap[String, (Int, Long)],
    playerInfoCache: ConcurrentHashMap[String, (Json, Long)],
    authMutex: Mutex[IO],
    tokenMutex: Mutex[IO],
    http: Client[IO],
    playerBridge: QishuiPlayerBridge,
    decideBridge: QishuiDecideBridge,
    config: IO[QishuiConfig],
    clockEpochMs: IO[Long]
):
  import QishuiService.*

  // --- Login / Logout / Whoami ---

  def login: IO[SSE[PlainText]] =
    for
      cfg <- config
      qrState = ""
      qrData <- callOAuthQr("get_qrcode", qrState, tokenOpt = None, cfg)
      qrToken <- IO.fromOption(opt(qrData.hcursor, "token"))(
        QishuiFailure("qishui_upstream", "Missing 'token' in Qishui get_qrcode response")
      )
      qrPng <- IO.fromOption(opt(qrData.hcursor, "qrcode"))(
        QishuiFailure("qishui_upstream", "Missing 'qrcode' in Qishui get_qrcode response")
      )
      nowMs <- clockEpochMs
      upstreamExpSec = longOpt(qrData.hcursor, "expire_time").filter(_ > nowMs / 1000L)
      ttlSec = upstreamExpSec.map(exp => math.min(300L, exp - nowMs / 1000L).toInt.max(30)).getOrElse(300)
      deepLinkOpt = opt(qrData.hcursor, "qrcode_index_url").filter(_.startsWith("aweme://authorizedy"))
      savedPngOpt <- saveTempQrPng(qrPng)
      qrAsciiOpt = QishuiCrypto.renderQrBase64PngToUtf8(qrPng)
      headerLines = qrAsciiOpt match
        case Some(art) =>
          List(
            "请使用 抖音 App（或汽水音乐扫码）扫描下方二维码授权车机登录：",
            art
          ) ++ savedPngOpt.map(p => s"二维码原图（若终端窗口过窄折行，可直接打开图片扫码）: $p").toList ++
            deepLinkOpt.map(u => s"移动端授权深链: $u").toList ++
            List(s"等待扫码确认中（有效期 ${ttlSec}s，按 Ctrl+C 取消）...")
        case None =>
          List("二维码已生成（终端未能渲染 PNG）：") ++
            savedPngOpt.map(p => s"请打开二维码图片扫码: $p").toList ++
            deepLinkOpt.map(u => s"移动端授权深链: $u").toList ++
            List(s"等待扫码确认中（有效期 ${ttlSec}s，按 Ctrl+C 取消）...")
      promptStream = Stream.emits(headerLines.map(PlainText(_)))
      deadlineMs = nowMs + ttlSec.toLong * 1000L
      scannedFlag <- Ref.of[IO, Boolean](false)
      pollStream = pollQrLoginStream(qrState, qrToken, deadlineMs, scannedFlag, cfg).handleErrorWith { err =>
        Stream.eval(IO(scribe.warn(s"Qishui QR login failed: ${err.getMessage}"))).drain ++
          Stream.emit(PlainText(s"✗ 汽水音乐登录未完成: ${err.getMessage}"))
      }
      cleanup = savedPngOpt.traverse_(p => IO.blocking { try Files.deleteIfExists(p) catch case _: Throwable => () })
    yield SSE((promptStream ++ pollStream).onFinalize(cleanup))

  private def pollQrLoginStream(
      qrState: String,
      qrToken: String,
      deadlineMs: Long,
      scannedEmitted: Ref[IO, Boolean],
      cfg: QishuiConfig
  ): Stream[IO, PlainText] =
    Stream.eval(clockEpochMs).flatMap { nowMs =>
      if nowMs >= deadlineMs then
        Stream.raiseError[IO](QishuiFailure("qishui_timeout", "Qishui QR code login timed out before confirmation"))
      else
        Stream.eval(callOAuthQr("check_qrcode", qrState, Some((qrToken, nowMs)), cfg).attempt).flatMap {
          case Left(_) =>
            Stream.sleep_[IO](1500.millis) ++ pollQrLoginStream(qrState, qrToken, deadlineMs, scannedEmitted, cfg)
          case Right(checkData) =>
            val c = checkData.hcursor
            val status = str(c, "status")
            status match
              case "new" =>
                Stream.sleep_[IO](1500.millis) ++ pollQrLoginStream(qrState, qrToken, deadlineMs, scannedEmitted, cfg)
              case "scanned" =>
                Stream.eval(scannedEmitted.getAndSet(true)).flatMap { already =>
                  val note = if already then Stream.empty else Stream.emit(PlainText("已扫码，请在手机上点击「确认授权」..."))
                  note ++ Stream.sleep_[IO](1200.millis) ++ pollQrLoginStream(qrState, qrToken, deadlineMs, scannedEmitted, cfg)
                }
              case "expired" =>
                Stream.raiseError[IO](QishuiFailure("qishui_timeout", "二维码已过期，请重新执行 groot qishui login"))
              case "refused" =>
                Stream.raiseError[IO](QishuiFailure("qishui_forbidden", "手机端已取消或拒绝本次授权"))
              case "confirmed" =>
                val authCodeOpt = opt(c, "code").orElse(opt(c, "auth_code"))
                authCodeOpt match
                  case None =>
                    Stream.raiseError[IO](QishuiFailure("qishui_upstream", "QR status is confirmed but authorization code is missing"))
                  case Some(authCode) =>
                    Stream.eval {
                      completeCarLogin(authCode, cfg).map { cred =>
                        val vipBadge = if cred.isVip then "VIP" else "非VIP"
                        val nick = cred.nickname.filter(_.nonEmpty).getOrElse(cred.userId)
                        PlainText(s"✓ 已登录汽水音乐车机账号: $nick (userId=${cred.userId}, $vipBadge)")
                      }
                    }
              case other =>
                Stream.raiseError[IO](QishuiFailure("qishui_upstream", s"Unexpected Qishui QR status '$other'"))
        }
    }

  private def saveTempQrPng(rawBase64OrDataUrl: String): IO[Option[Path]] = IO.blocking {
    try
      val clean = rawBase64OrDataUrl.trim.stripPrefix("data:image/png;base64,").replaceAll("\\s+", "")
      val bytes = Base64.getDecoder.decode(clean)
      Files.createDirectories(grootHome)
      val dest = grootHome.resolve("qishui-login-qr.png").toAbsolutePath.normalize()
      Files.write(dest, bytes)
      Some(dest)
    catch case _: Throwable => None
  }

  private def completeCarLogin(authCode: String, cfg: QishuiConfig): IO[StoredQishuiCredentials] =
    authMutex.lock.surround {
      for
        curState <- stateRef.get
        deviceId = curState.deviceId
        accessJson <- callOpenGet(
          cfg.openQishuiHost,
          s"${QishuiCrypto.PlatformPrefix}/access/code/get/",
          deviceId,
          Vector("auth_code" -> authCode),
          cfg
        )
        acData = unwrapNestedData(accessJson)
        accessCode <- IO.fromOption(opt(acData.hcursor, "access_code"))(
          QishuiFailure("qishui_upstream", "Missing access_code from Qishui open platform")
        )
        openId = opt(acData.hcursor, "open_id").orElse(opt(acData.hcursor, "open_uid")).getOrElse("")
        rawExpires = longOpt(acData.hcursor, "expires_time")
        guard <- IO(QishuiCrypto.createGuard())
        nowMs <- clockEpochMs
        serverGuard <- exchangeAccessTicket(
          accessCode = accessCode,
          openId = openId,
          csrBase64 = Some(guard.csrBase64),
          existingCert = None,
          expectedSpki = None,
          cfg = cfg
        )
        baseExpiry = QishuiCrypto.normalizeExpiryEpochMs(rawExpires, nowMs)
        effectiveExpiry = serverGuard.certNotAfterEpochMs.fold(baseExpiry)(certExp => math.min(baseExpiry, certExp))
        provisional = StoredQishuiCredentials(
          ticket = serverGuard.ticket,
          guardKeyPem = guard.privateKeyPem,
          guardCert = serverGuard.guardCert,
          guardTsSign = serverGuard.guardTsSign,
          accessCode = accessCode,
          openId = openId,
          expiresAtEpochMs = effectiveExpiry,
          userId = "",
          updatedAt = Some(Instant.ofEpochMilli(nowMs).toString)
        )
        profile <- fetchAccountProfile(provisional, deviceId, cfg)
        finalCred = provisional.copy(
          userId = profile.userId,
          nickname = profile.nickname,
          avatarUrl = profile.avatarUrl,
          isVip = profile.isVip
        )
        nextState = curState.copy(
          credentials = Some(finalCred),
          updatedAt = Some(Instant.ofEpochMilli(nowMs).toString)
        )
        _ <- kv.putJson(StateKey, nextState) *> stateRef.set(nextState)
        _ <- likedCacheRef.set(None) *> IO(feedCounters.clear()) *> IO(playerInfoCache.clear())
      yield finalCred
    }

  def logout: IO[QishuiLogoutResult] =
    authMutex.lock.surround {
      for
        cur <- stateRef.get
        nowMs <- clockEpochMs
        next = cur.copy(credentials = None, updatedAt = Some(Instant.ofEpochMilli(nowMs).toString))
        _ <- kv.putJson(StateKey, next) *> stateRef.set(next)
        _ <- likedCacheRef.set(None) *> IO(feedCounters.clear()) *> IO(playerInfoCache.clear())
      yield QishuiLogoutResult(loggedOut = true, deviceId = cur.deviceId)
    }

  def whoami: IO[QishuiWhoami] =
    for
      cfg <- config
      st <- stateRef.get
      nowMs <- clockEpochMs
      res <- st.credentials match
        case None =>
          IO.pure(QishuiWhoami(authenticated = false, deviceId = st.deviceId))
        case Some(cred) =>
          refreshAndVerifyCredentials(cred, st.deviceId, forceCodeRefresh = cred.expiresAtEpochMs < nowMs + 3600_000L, cfg).attempt.flatMap {
            case Right(fresh) =>
              IO.pure(
                QishuiWhoami(
                  authenticated = true,
                  deviceId = st.deviceId,
                  userId = Some(fresh.userId),
                  nickname = fresh.nickname,
                  isVip = fresh.isVip,
                  avatarUrl = fresh.avatarUrl,
                  expiresAt = Some(Instant.ofEpochMilli(fresh.expiresAtEpochMs).toString),
                  updatedAt = fresh.updatedAt
                )
              )
            case Left(err) =>
              if cred.expiresAtEpochMs > nowMs then
                IO.pure(
                  QishuiWhoami(
                    authenticated = true,
                    deviceId = st.deviceId,
                    userId = Some(cred.userId),
                    nickname = cred.nickname,
                    isVip = cred.isVip,
                    avatarUrl = cred.avatarUrl,
                    expiresAt = Some(Instant.ofEpochMilli(cred.expiresAtEpochMs).toString),
                    updatedAt = cred.updatedAt,
                    warning = Some(err.getMessage)
                  )
                )
              else
                IO.pure(
                  QishuiWhoami(
                    authenticated = false,
                    deviceId = st.deviceId,
                    userId = Option(cred.userId).filter(_.nonEmpty),
                    nickname = cred.nickname,
                    warning = Some(s"Session expired: ${err.getMessage}")
                  )
                )
          }
    yield res

  // --- Search / Track / Modes / Feed / Library ---

  def search(
      keyword: String,
      kind: QishuiSearchKind,
      limit: Int,
      offset: Int
  ): IO[QishuiSearchResult] =
    val cleanKw = Option(keyword).map(_.trim).getOrElse("")
    if cleanKw.isEmpty then IO.raiseError(QishuiFailure("invalid_qishui", "keyword must not be blank"))
    else
      val safeLimit = clamp(limit, 1, 50)
      val safeOffset = math.max(0, offset)
      val typeStr = kind match
        case QishuiSearchKind.track    => "track"
        case QishuiSearchKind.playlist => "playlist"
      for
        cfg <- config
        nowMs <- clockEpochMs
        searchId = UUID.randomUUID().toString
        payload = Json.obj(
          "q" -> Json.fromString(cleanKw),
          "cursor" -> Json.fromString(safeOffset.toString),
          "search_id" -> Json.fromString(searchId),
          "from_search_id" -> Json.fromString(searchId),
          "search_method" -> Json.fromString("input"),
          "search_type" -> Json.fromString(typeStr),
          "search_scene" -> Json.fromString("normal"),
          "scene_name" -> Json.fromString("search"),
          "ab_param" -> Json.fromString(""),
          "last_viewed_media" -> Json.obj()
        )
        data <- callPlatformRead("/search/", payload, cfg)
        groups = arr(data.hcursor.downField("result_groups").focus.getOrElse(Json.arr()))
        targetGroupOpt = groups.find(g => str(g.hcursor, "id") == s"${typeStr}s").orElse(groups.headOption)
        out = targetGroupOpt match
          case None =>
            QishuiSearchResult(cleanKw, kind, safeOffset, safeOffset, hasMore = false)
          case Some(grp) =>
            val gc = grp.hcursor
            val rawRows = arr(gc.downField("data").focus.getOrElse(Json.arr()))
            val upstreamMore = bool(gc, "has_more")
            kind match
              case QishuiSearchKind.track =>
                val parsed = rawRows.flatMap { row =>
                  extractTrackEntity(row).flatMap { te =>
                    cachePlayerInfoFromEntity(te, nowMs)
                    parseTrackItem(te)
                  }
                }
                val sliced = parsed.take(safeLimit)
                val hasMore = (parsed.size > safeLimit || upstreamMore) && sliced.nonEmpty
                QishuiSearchResult(
                  keyword = cleanKw,
                  kind = kind,
                  offset = safeOffset,
                  nextOffset = safeOffset + sliced.size,
                  hasMore = hasMore,
                  tracks = sliced
                )
              case QishuiSearchKind.playlist =>
                val parsed = rawRows.flatMap { row =>
                  val plJson = row.hcursor.downField("entity").downField("playlist").focus.getOrElse(row)
                  parsePlaylistItem(plJson, isOwned = None)
                }
                val sliced = parsed.take(safeLimit)
                val hasMore = (parsed.size > safeLimit || upstreamMore) && sliced.nonEmpty
                QishuiSearchResult(
                  keyword = cleanKw,
                  kind = kind,
                  offset = safeOffset,
                  nextOffset = safeOffset + sliced.size,
                  hasMore = hasMore,
                  playlists = sliced
                )
      yield out

  def track(rawId: String, includeLyrics: Boolean = true): IO[QishuiTrackDetail] =
    for
      trackId <- IO.fromEither(extractTrackIdEither(rawId))
      cfg <- config
      nowMs <- clockEpochMs
      entity <- fetchTrackEntityWithFallback(trackId, cfg, nowMs)
      item <- IO.fromOption(parseTrackItem(entity))(
        QishuiFailure("qishui_not_found", s"Track '$trackId' not found on Qishui")
      )
      lyricOpt <-
        if !includeLyrics then IO.pure(None)
        else
          extractLrcFromTrackEntity(entity) match
            case some @ Some(_) => IO.pure(some)
            case None           => fetchH5SeoLyricOpt(trackId, cfg)
    yield QishuiTrackDetail(
      id = item.id,
      name = item.name,
      artist = item.artist,
      artists = item.artists,
      album = item.album,
      albumId = item.albumId,
      durationSec = item.durationSec,
      coverUrl = item.coverUrl,
      vipRequired = item.vipRequired,
      qualities = item.qualities,
      lyricLrc = lyricOpt
    )

  def modes: IO[Vector[QishuiFeedMode]] =
    for
      cfg <- config
      data <- callPlatformRead("/feed/mode/", Json.obj(), cfg)
      blocks = arr(data.hcursor.downField("feed_mode_block").focus.getOrElse(Json.arr()))
      parsed = blocks.flatMap { blk =>
        val groupOpt = opt(blk.hcursor, "title")
        val items = arr(blk.hcursor.downField("feed_mode").focus.getOrElse(Json.arr()))
        items.flatMap { it =>
          val fm = it.hcursor.downField("entity").downField("feed_mode")
          val idOpt = intOpt(fm.downField("scene_mode"), "scene_mode_id")
          val nameOpt = opt(fm, "text")
          (idOpt, nameOpt).mapN((id, name) => QishuiFeedMode(id, name, groupOpt))
        }
      }
    yield parsed

  def feed(sceneId: Option[Int], limit: Int, reset: Boolean): IO[QishuiFeedResult] =
    val safeLimit = clamp(limit, 1, 30)
    for
      cfg <- config
      nowMs <- clockEpochMs
      key = sceneId.fold("default")(id => s"scene:$id")
      state <- IO {
        if reset || feedCounters.size() > 64 then
          if feedCounters.size() > 64 then feedCounters.clear()
          val fresh = (1, nowMs)
          feedCounters.put(key, fresh)
          fresh
        else
          val prev = feedCounters.get(key)
          val next = if prev == null then (1, nowMs) else (prev._1 + 1, prev._2)
          feedCounters.put(key, next)
          next
      }
      (reqCount, selectedAtMs) = state
      isFirst = reqCount == 1
      prefJson = Json.obj(
        "scene_mode_id" -> sceneId.fold(Json.Null)(Json.fromInt),
        "scene_mode_select_time" -> (if sceneId.isDefined then Json.fromLong(selectedAtMs) else Json.Null),
        "preference_mode" -> Json.Null,
        "total_request_count" -> Json.fromInt(reqCount),
        "preference_mode_request_count" -> Json.fromInt(reqCount),
        "current_mode_request_count" -> Json.fromInt(reqCount)
      )
      payload = Json.obj(
        "played_media" -> Json.arr(),
        "is_first_request" -> Json.fromBoolean(isFirst),
        "with_client_cache" -> Json.fromBoolean(!isFirst),
        "is_did_first_request" -> Json.fromBoolean(false),
        "count" -> Json.fromInt(safeLimit),
        "feed_preference" -> prefJson
      )
      data <- callPlatformRead("/feed/song-tab/", payload, cfg)
      rawItems = arr(data.hcursor.downField("items").focus.getOrElse(Json.arr()))
      tracks = rawItems.flatMap { row =>
        val tpe = str(row.hcursor, "type")
        if tpe.nonEmpty && tpe != "track" then None
        else
          extractTrackEntity(row).flatMap { te =>
            cachePlayerInfoFromEntity(te, nowMs)
            parseTrackItem(te)
          }
      }
    yield QishuiFeedResult(
      sceneId = sceneId,
      hasMore = bool(data.hcursor, "has_more"),
      tracks = tracks
    )

  def playlists: IO[QishuiUserPlaylistsResult] =
    for
      cfg <- config
      credPair <- requireValidCredentials(cfg)
      (deviceId, cred) = credPair
      owned <- fetchUserPlaylistsEndpoint("/me/playlist/", "playlists", isOwned = true, deviceId, cred, cfg)
      collected <- fetchUserPlaylistsEndpoint("/me/collection/mixed/", "mixed_collections", isOwned = false, deviceId, cred, cfg)
      deduped = deduplicatePlaylists(owned ++ collected)
      likedOpt = deduped.find(_.isLikedPlaylist)
      _ <- likedOpt.traverse_(lp => likedCacheRef.set(Some((lp.id, lp.ownerId.getOrElse("")))))
    yield QishuiUserPlaylistsResult(
      total = deduped.size,
      likedPlaylistId = likedOpt.map(_.id),
      playlists = deduped
    )

  def playlist(
      rawId: String,
      ownerId: Option[String],
      limit: Int,
      offset: Int
  ): IO[QishuiPlaylistDetailResult] =
    val safeLimit = clamp(limit, 1, 100)
    val safeOffset = math.max(0, offset)
    for
      cfg <- config
      nowMs <- clockEpochMs
      resolved <- resolvePlaylistIdAndOwner(rawId, ownerId, cfg)
      (plId, effOwnerId, isLiked) = resolved
      res <- fetchPlaylistTracksPaged(plId, effOwnerId, isLiked, safeLimit, safeOffset, cfg, nowMs)
    yield res

  def recent(limit: Int, offset: Int): IO[QishuiRecentResult] =
    val safeLimit = clamp(limit, 1, 100)
    val safeOffset = math.max(0, offset)
    for
      cfg <- config
      nowMs <- clockEpochMs
      credPair <- requireValidCredentials(cfg)
      (deviceId, cred) = credPair
      res <- fetchRecentPaged(deviceId, cred, safeLimit, safeOffset, cfg, nowMs)
    yield res

  def like(rawId: String, liked: Boolean): IO[QishuiLikeResult] =
    for
      trackId <- IO.fromEither(extractTrackIdEither(rawId))
      cfg <- config
      credPair <- requireValidCredentials(cfg)
      (deviceId, cred) = credPair
      mediaRef = Json.arr(Json.obj("id" -> Json.fromString(trackId), "type" -> Json.fromString("track")))
      (subpath, payload) =
        if liked then
          ("/media/collect/", Json.obj("media" -> mediaRef, "scene" -> Json.fromString(""), "collect_action" -> Json.fromInt(1)))
        else
          ("/media/cancel/collect/", Json.obj("media" -> mediaRef))
      _ <- callPlatformAccount(subpath, payload, deviceId, cred, allowRenew = true, allowRetry = false, cfg)
    yield QishuiLikeResult(id = trackId, liked = liked)

  // --- Playback on groot.mpv with native per-track CENC decryption ---

  def play(opts: QishuiPlayOptions): IO[QishuiPlayResult] =
    val cleanIdOpt = opts.id.map(_.trim).filter(_.nonEmpty)
    val cleanPlOpt = opts.playlistId.map(_.trim).filter(_.nonEmpty)
    val cleanQueryOpt = opts.query.map(_.trim).filter(_.nonEmpty)
    val feedRequested = opts.feed || opts.sceneId.isDefined
    val sourceCount =
      (if cleanIdOpt.isDefined then 1 else 0) +
        (if cleanPlOpt.isDefined then 1 else 0) +
        (if cleanQueryOpt.isDefined then 1 else 0) +
        (if feedRequested then 1 else 0)

    if sourceCount == 0 then
      IO.raiseError(
        QishuiFailure("invalid_qishui", "Provide one playback target: id (track ID / URL / 'liked' / 'recent'), playlistId, query, or feed=true / sceneId")
      )
    else if sourceCount > 1 then
      IO.raiseError(
        QishuiFailure("invalid_qishui", "Provide only one primary target among id, playlistId, query, and feed/sceneId")
      )
    else if opts.count < 1 || opts.count > 50 then
      IO.raiseError(QishuiFailure("invalid_qishui", "count must be between 1 and 50"))
    else if opts.volume.exists(v => v < 0 || v > 150) then
      IO.raiseError(QishuiFailure("invalid_qishui", "volume must be between 0 and 150"))
    else
      for
        cfg <- config
        nowMs <- clockEpochMs
        targetMpv = opts.mpvName.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.defaultMpvName.trim)
        _ <- IO.raiseWhen(!targetMpv.matches(MpvValidation.NamePattern))(
          QishuiFailure("invalid_qishui", s"Invalid mpvName '$targetMpv'")
        )
        _ <- IO.raiseWhen(targetMpv == "cast")(
          QishuiFailure("invalid_qishui", "mpvName 'cast' is reserved for mobile wireless casting")
        )
        wantedQuality = opts.quality.getOrElse(cfg.defaultQuality)
        recalled <- recallTracksForPlay(cleanIdOpt, cleanPlOpt, cleanQueryOpt, feedRequested, opts, cfg, nowMs)
        (sourceLabel, candidateTracks, matchedQueryOpt, matchedConfOpt, decisionModelOpt) = recalled
        _ <- IO.raiseWhen(candidateTracks.isEmpty)(
          QishuiFailure("qishui_not_found", s"No Qishui tracks found for $sourceLabel")
        )
        resolvedPairs <- candidateTracks.parTraverseN(4) { item =>
          resolvePlayableStream(item, wantedQuality, cfg, nowMs).attempt.map(_.toOption)
        }
        playable = resolvedPairs.flatten
        _ <- IO.raiseWhen(playable.isEmpty)(
          QishuiFailure("qishui_not_playable", s"None of the selected Qishui tracks ($sourceLabel) returned a playable audio stream")
        )
        urls = playable.map(_.url)
        itemOpts = playable.map { rt =>
          val displayTitle =
            if rt.meta.artist.nonEmpty then s"${rt.meta.name} - ${rt.meta.artist}"
            else rt.meta.name
          val base = Map("force-media-title" -> displayTitle, "ytdl" -> "no")
          rt.spadeKeyHex match
            case Some(hex) => base + ("demuxer-lavf-o" -> s"decryption_key=$hex")
            case None      => base
        }
        _ <- playerBridge.playQueue(
          req = MpvPlayRequest(
            name = targetMpv,
            urls = urls,
            append = opts.append,
            video = opts.video,
            ytdl = false,
            volume = opts.volume,
            loop = opts.loop
          ),
          itemOptions = itemOpts
        )
        queuedMetas = playable.map(_.meta)
      yield QishuiPlayResult(
        source = sourceLabel,
        mpvName = targetMpv,
        video = opts.video,
        append = opts.append,
        queuedCount = queuedMetas.size,
        nowPlaying = queuedMetas.head,
        tracks = queuedMetas,
        matchedQuery = matchedQueryOpt,
        matchedConfidence = matchedConfOpt,
        decisionModel = decisionModelOpt
      )

  private def recallTracksForPlay(
      idOpt: Option[String],
      playlistIdOpt: Option[String],
      queryOpt: Option[String],
      feedRequested: Boolean,
      opts: QishuiPlayOptions,
      cfg: QishuiConfig,
      nowMs: Long
  ): IO[(String, Vector[QishuiTrackItem], Option[String], Option[Double], Option[String])] =
    if feedRequested then
      feed(opts.sceneId, math.min(opts.count, 30), reset = false).map { res =>
        val label = opts.sceneId.fold("feed")(sid => s"feed:scene:$sid")
        (label, res.tracks.take(opts.count), None, None, None)
      }
    else if playlistIdOpt.isDefined then
      val rawPl = playlistIdOpt.get
      playlist(rawPl, ownerId = None, limit = opts.count, offset = 0).map { res =>
        val label = if isLikedAlias(rawPl) then "liked" else s"playlist:${res.playlist.map(_.id).getOrElse(rawPl)}"
        (label, res.tracks.take(opts.count), None, None, None)
      }
    else if idOpt.isDefined then
      val raw = idOpt.get
      if isLikedAlias(raw) then
        playlist("liked", ownerId = None, limit = opts.count, offset = 0).map { res =>
          ("liked", res.tracks.take(opts.count), None, None, None)
        }
      else if raw.equalsIgnoreCase("recent") then
        recent(limit = opts.count, offset = 0).map { res =>
          ("recent", res.tracks.take(opts.count), None, None, None)
        }
      else if raw.toLowerCase(Locale.ROOT).startsWith("playlist:") || extractExplicitPlaylistUrlId(raw).isDefined then
        val plTarget = if raw.toLowerCase(Locale.ROOT).startsWith("playlist:") then raw.drop("playlist:".length).trim else raw
        playlist(plTarget, ownerId = None, limit = opts.count, offset = 0).map { res =>
          (s"playlist:${res.playlist.map(_.id).getOrElse(plTarget)}", res.tracks.take(opts.count), None, None, None)
        }
      else
        for
          tid <- IO.fromEither(extractTrackIdEither(raw))
          te <- fetchTrackEntityWithFallback(tid, cfg, nowMs)
          item <- IO.fromOption(parseTrackItem(te))(
            QishuiFailure("qishui_not_found", s"Track '$tid' not found on Qishui")
          )
        yield (s"track:$tid", Vector(item), None, None, None)
    else
      selectTrackByQuery(queryOpt.get, opts.model, cfg, nowMs)

  private def selectTrackByQuery(
      queryText: String,
      modelOverride: Option[String],
      cfg: QishuiConfig,
      nowMs: Long
  ): IO[(String, Vector[QishuiTrackItem], Option[String], Option[Double], Option[String])] =
    val searchId = UUID.randomUUID().toString
    val payload = Json.obj(
      "q" -> Json.fromString(queryText),
      "cursor" -> Json.fromString("0"),
      "search_id" -> Json.fromString(searchId),
      "from_search_id" -> Json.fromString(searchId),
      "search_method" -> Json.fromString("input"),
      "search_type" -> Json.fromString("track"),
      "search_scene" -> Json.fromString("normal"),
      "scene_name" -> Json.fromString("search"),
      "ab_param" -> Json.fromString(""),
      "last_viewed_media" -> Json.obj()
    )
    for
      data <- callPlatformRead("/search/", payload, cfg)
      groups = arr(data.hcursor.downField("result_groups").focus.getOrElse(Json.arr()))
      grpOpt = groups.find(g => str(g.hcursor, "id") == "tracks").orElse(groups.headOption)
      rawRows = grpOpt.toVector.flatMap(g => arr(g.hcursor.downField("data").focus.getOrElse(Json.arr()))).take(15)
      candidates = rawRows.flatMap { row =>
        extractTrackEntity(row).flatMap { te =>
          cachePlayerInfoFromEntity(te, nowMs)
          parseTrackItem(te).map(item => (item, te))
        }
      }
      _ <- IO.raiseWhen(candidates.isEmpty)(
        QishuiFailure("qishui_not_found", s"No Qishui songs found for '$queryText'")
      )
      decideOpts = buildSongDecideOptions(candidates)
      decision <- decideBridge.chooseCandidate(
        DecideChoiceRequest(
          question = SongDecisionPrompt,
          context = Some(s"用户搜歌关键词：$queryText"),
          options = decideOpts,
          allowNone = true,
          minConfidence = 0.15,
          model = modelOverride.map(_.trim).filter(_.nonEmpty)
        )
      )
      chosenId <- IO.fromOption(decision.selectedId)(
        QishuiFailure("qishui_not_found", s"No Qishui song matched '$queryText' with sufficient confidence")
      )
      chosenTrack <- IO.fromOption(candidates.find(_._1.id == chosenId).map(_._1))(
        QishuiFailure("qishui_not_found", s"Selected track '$chosenId' missing from recall set")
      )
    yield (s"query:$queryText", Vector(chosenTrack), Some(queryText), Some(decision.confidence), Some(decision.model))

  // --- Stream Resolution (Inline video_model -> mget -> exact search -> VOD url_player_info -> H5 SEO) ---

  private def resolvePlayableStream(
      trackItem: QishuiTrackItem,
      wantedQuality: QishuiAudioQuality,
      cfg: QishuiConfig,
      nowMs: Long
  ): IO[ResolvedStream] =
    for
      st <- stateRef.get
      hasUser = st.credentials.exists(_.userId.nonEmpty)
      cachedPiOpt = getCachedPlayerInfo(trackItem.id, nowMs)
      pi0 <- cachedPiOpt match
        case Some(pi) => IO.pure(pi)
        case None =>
          fetchTrackEntityWithFallback(trackItem.id, cfg, nowMs).map { te =>
            extractPlayerInfo(te).getOrElse(Json.obj())
          }
      pi1 <-
        if hasFullPlayerGrant(pi0) || (hasAnyPlayerGrant(pi0) && !hasUser) then IO.pure(pi0)
        else
          lookupPlayerInfoByExactSearch(trackItem, cfg, nowMs).map { searched =>
            if hasFullPlayerGrant(searched) || !hasAnyPlayerGrant(pi0) then searched else pi0
          }
      resolvedOpt <- pickBestStreamFromPlayerInfo(pi1, wantedQuality, cfg)
      resolved <- resolvedOpt match
        case Some(ok) => IO.pure(ok)
        case None     => resolveFromH5SeoFallback(trackItem.id, wantedQuality, cfg)
    yield ResolvedStream(
      url = resolved.url,
      spadeKeyHex = resolved.spadeKeyHex,
      meta = QishuiQueuedTrack(
        id = trackItem.id,
        name = trackItem.name,
        artist = trackItem.artist,
        quality = resolved.quality.toString,
        bitrateKbps = math.max(1, (resolved.bitrateBps / 1000L).toInt),
        codec = resolved.codec,
        encrypted = resolved.spadeKeyHex.isDefined,
        previewOnly = resolved.previewOnly
      )
    )

  private def pickBestStreamFromPlayerInfo(
      playerInfo: Json,
      wanted: QishuiAudioQuality,
      cfg: QishuiConfig
  ): IO[Option[StreamCandidate]] =
    def tryVariant(variant: String): IO[Option[StreamCandidate]] =
      val vc = playerInfo.hcursor.downField(variant)
      val vmi = vc.downField("video_model_info")
      vmi.focus.filter(_.isObject) match
        case None => IO.pure(None)
        case Some(_) =>
          val inlineCandidates = extractCandidatesFromVideoModel(vmi.downField("video_model").focus, previewOnly = variant == "preview", cfg)
          val hasWanted = inlineCandidates.exists(_.quality.rank >= wanted.rank)
          val allCandidatesIO: IO[Vector[StreamCandidate]] =
            if hasWanted || inlineCandidates.nonEmpty then IO.pure(inlineCandidates)
            else
              opt(vmi, "url_player_info").flatMap(u => sanitizeTrustedMediaUrl(u, cfg)) match
                case None => IO.pure(inlineCandidates)
                case Some(vodUrl) =>
                  sendRawJson(Method.GET, vodUrl, Headers(Header.Raw(CIString("User-Agent"), QishuiCrypto.CarUserAgent)), None, cfg)
                    .map { (vodJson, _) =>
                      inlineCandidates ++ extractCandidatesFromVodPlayInfo(vodJson, previewOnly = variant == "preview", cfg)
                    }
                    .handleError(_ => inlineCandidates)
          allCandidatesIO.map(cands => selectPreferredCandidate(cands, wanted))

    tryVariant("full").flatMap {
      case some @ Some(_) => IO.pure(some)
      case None           => tryVariant("preview")
    }

  private def resolveFromH5SeoFallback(
      trackId: String,
      wanted: QishuiAudioQuality,
      cfg: QishuiConfig
  ): IO[StreamCandidate] =
    val base = cfg.lunaHost.trim.stripSuffix("/")
    val url = s"$base/luna/h5/seo_track?track_id=${urlEncode(trackId)}&device_platform=web"
    sendRawJson(Method.GET, url, Headers(Header.Raw(CIString("User-Agent"), WebUserAgent)), None, cfg).flatMap { (json, _) =>
      val tp = json.hcursor.downField("track_player")
      val trackDurMs = longOpt(json.hcursor.downField("seo_track").downField("track"), "duration").getOrElse(0L)
      val vmFocus = tp.downField("video_model").focus
      val vmJsonOpt = vmFocus.flatMap { j =>
        j.asString.flatMap(s => parseJson(s).toOption).orElse(Option.when(j.isObject)(j))
      }
      val vmDurSec = vmJsonOpt.flatMap(vm => vm.hcursor.get[Double]("video_duration").toOption).getOrElse(0.0)
      val isPreview = trackDurMs > 90_000L && vmDurSec > 0.0 && vmDurSec * 1000.0 < trackDurMs - 15_000L
      val cands = extractCandidatesFromVideoModel(vmFocus, previewOnly = isPreview, cfg)
      selectPreferredCandidate(cands, wanted) match
        case Some(best) => IO.pure(best)
        case None =>
          IO.raiseError(QishuiFailure("qishui_not_playable", s"No playable stream available for track '$trackId'"))
    }

  private def lookupPlayerInfoByExactSearch(
      trackItem: QishuiTrackItem,
      cfg: QishuiConfig,
      nowMs: Long
  ): IO[Json] =
    val firstArtist = trackItem.artists.headOption.map(_.name.trim).getOrElse("")
    val queries = Vector(
      Option.when(trackItem.artist.nonEmpty)(s"${trackItem.name} ${trackItem.artist}"),
      Option.when(firstArtist.nonEmpty && firstArtist != trackItem.artist)(s"${trackItem.name} $firstArtist"),
      Some(trackItem.name)
    ).flatten.map(_.trim).filter(_.nonEmpty).distinct

    def tryQueries(rem: List[String]): IO[Json] =
      rem match
        case Nil => IO.pure(Json.obj())
        case q :: tail =>
          val payload = Json.obj(
            "q" -> Json.fromString(q),
            "cursor" -> Json.fromString("0"),
            "search_id" -> Json.fromString(UUID.randomUUID().toString),
            "from_search_id" -> Json.fromString(""),
            "search_method" -> Json.fromString("input"),
            "search_type" -> Json.fromString("track"),
            "search_scene" -> Json.fromString("normal"),
            "scene_name" -> Json.fromString("search"),
            "ab_param" -> Json.fromString(""),
            "last_viewed_media" -> Json.obj()
          )
          callPlatformRead("/search/", payload, cfg)
            .flatMap { data =>
              val groups = arr(data.hcursor.downField("result_groups").focus.getOrElse(Json.arr()))
              val rows = groups.flatMap(g => arr(g.hcursor.downField("data").focus.getOrElse(Json.arr())))
              val entities = rows.flatMap(extractTrackEntity)
              entities.foreach(te => cachePlayerInfoFromEntity(te, nowMs))
              val matchedPiOpt = entities
                .find(te => str(te.hcursor.downField("base_info"), "id") == trackItem.id)
                .flatMap(extractPlayerInfo)
                .filter(hasAnyPlayerGrant)
              matchedPiOpt match
                case Some(pi) => IO.pure(pi)
                case None     => tryQueries(tail)
            }
            .handleErrorWith(_ => tryQueries(tail))

    tryQueries(queries.toList)

  private def fetchTrackEntityWithFallback(trackId: String, cfg: QishuiConfig, nowMs: Long): IO[Json] =
    val payload = Json.obj(
      "media_list" -> Json.arr(Json.obj("id" -> Json.fromString(trackId), "type" -> Json.fromString("track"))),
      "card_context" -> Json.obj()
    )
    callPlatformRead("/media/mget/", payload, cfg).flatMap { data =>
      val list = arr(data.hcursor.downField("media_list").focus.getOrElse(Json.arr()))
      val foundOpt = list.find { row =>
        str(row.hcursor, "media_id") == trackId ||
          str(row.hcursor.downField("track_entity").downField("base_info"), "id") == trackId
      }.flatMap(extractTrackEntity)
      foundOpt match
        case Some(te) =>
          cachePlayerInfoFromEntity(te, nowMs)
          IO.pure(te)
        case None =>
          IO.raiseError(QishuiFailure("qishui_not_found", s"Track '$trackId' was not returned by Qishui"))
    }

  private def fetchH5SeoLyricOpt(trackId: String, cfg: QishuiConfig): IO[Option[String]] =
    val base = cfg.lunaHost.trim.stripSuffix("/")
    val url = s"$base/luna/h5/seo_track?track_id=${urlEncode(trackId)}&device_platform=web"
    sendRawJson(Method.GET, url, Headers(Header.Raw(CIString("User-Agent"), WebUserAgent)), None, cfg)
      .map { (json, _) =>
        opt(json.hcursor.downField("lyric"), "content").flatMap(convertQishuiLyricToLrc)
      }
      .handleError(_ => None)

  // --- Playlist & Recent Pagination Helpers ---

  private def fetchUserPlaylistsEndpoint(
      subpath: String,
      arrayField: String,
      isOwned: Boolean,
      deviceId: String,
      cred: StoredQishuiCredentials,
      cfg: QishuiConfig
  ): IO[Vector[QishuiPlaylistItem]] =
    def loop(cursor: String, seen: Set[String], acc: Vector[QishuiPlaylistItem], pageIdx: Int): IO[Vector[QishuiPlaylistItem]] =
      if pageIdx >= 10 || seen.contains(cursor) then IO.pure(acc)
      else
        val payload = Json.obj(
          "count" -> Json.fromInt(100),
          "cursor" -> Json.fromString(cursor),
          "item_types" -> Json.arr(Json.fromString("playlist"))
        )
        callPlatformAccount(subpath, payload, deviceId, cred, allowRenew = true, allowRetry = true, cfg).flatMap { data =>
          val rows = arr(
            data.hcursor
              .downField(arrayField)
              .focus
              .orElse(data.hcursor.downField("playlist_list").focus)
              .getOrElse(Json.arr())
          )
          val batch = rows.flatMap { row =>
            val plJson = row.hcursor.downField("playlist").focus.orElse(row.hcursor.downField("entity").downField("playlist").focus).getOrElse(row)
            parsePlaylistItem(plJson, Some(isOwned))
          }
          val nextAcc = acc ++ batch
          val hasMore = bool(data.hcursor, "has_more")
          val nextCur = str(data.hcursor, "next_cursor")
          if !hasMore || nextCur.isEmpty || batch.isEmpty then IO.pure(nextAcc)
          else loop(nextCur, seen + cursor, nextAcc, pageIdx + 1)
        }
    loop("", Set.empty, Vector.empty, 0)

  private def resolvePlaylistIdAndOwner(
      rawId: String,
      explicitOwnerOpt: Option[String],
      cfg: QishuiConfig
  ): IO[(String, String, Boolean)] =
    if isLikedAlias(rawId) then
      likedCacheRef.get.flatMap {
        case Some((id, owner)) => IO.pure((id, explicitOwnerOpt.map(_.trim).filter(_.nonEmpty).getOrElse(owner), true))
        case None =>
          playlists.flatMap { res =>
            res.playlists.find(_.isLikedPlaylist) match
              case Some(lp) =>
                val owner = explicitOwnerOpt.map(_.trim).filter(_.nonEmpty).orElse(lp.ownerId).getOrElse("")
                IO.pure((lp.id, owner, true))
              case None =>
                IO.raiseError(QishuiFailure("qishui_not_found", "Could not locate '我的喜欢' playlist on this Qishui account"))
          }
      }
    else
      IO.fromEither(extractPlaylistIdEither(rawId)).map { pid =>
        (pid, explicitOwnerOpt.map(_.trim).getOrElse(""), false)
      }

  private def fetchPlaylistTracksPaged(
      playlistId: String,
      ownerId: String,
      isLiked: Boolean,
      limit: Int,
      offset: Int,
      cfg: QishuiConfig,
      nowMs: Long
  ): IO[QishuiPlaylistDetailResult] =
    val initCursor = if isLiked then "" else "0"
    def loop(
        cursor: String,
        seen: Set[String],
        consumed: Int,
        acc: Vector[QishuiTrackItem],
        metaOpt: Option[QishuiPlaylistItem],
        hops: Int
    ): IO[QishuiPlaylistDetailResult] =
      if hops >= 25 || seen.contains(cursor) then
        IO.pure(QishuiPlaylistDetailResult(metaOpt, offset, offset + acc.size, hasMore = false, tracks = acc))
      else
        val pageSize = math.min(100, math.max(limit, 30))
        val payload = Json.obj(
          "playlist_id" -> Json.fromString(playlistId),
          "owner_id" -> Json.fromString(ownerId),
          "count" -> Json.fromInt(pageSize),
          "cursor" -> Json.fromString(cursor),
          "type" -> (if isLiked then Json.fromInt(1) else Json.Null)
        )
        callPlatformRead("/playlist/detail/", payload, cfg).flatMap { data =>
          val plMeta = metaOpt.orElse(
            data.hcursor.downField("playlist").focus.flatMap(j => parsePlaylistItem(j, isOwned = None))
          )
          val rows = arr(
            data.hcursor
              .downField("media_entities")
              .focus
              .orElse(data.hcursor.downField("media_list").focus)
              .getOrElse(Json.arr())
          )
          val batch = rows.flatMap { row =>
            extractTrackEntity(row).flatMap { te =>
              cachePlayerInfoFromEntity(te, nowMs)
              parseTrackItem(te)
            }
          }
          val dropCount = math.max(0, offset - consumed)
          val needed = limit - acc.size
          val added = batch.slice(dropCount, dropCount + needed)
          val nextAcc = acc ++ added
          val nextConsumed = consumed + batch.size
          val upstreamMore = bool(data.hcursor, "has_more")
          val nextCur = str(data.hcursor, "next_cursor")
          val hasMore = (nextConsumed > offset + nextAcc.size) || upstreamMore
          if nextAcc.size >= limit || !upstreamMore || nextCur.isEmpty || batch.isEmpty then
            IO.pure(QishuiPlaylistDetailResult(plMeta, offset, offset + nextAcc.size, hasMore && nextAcc.nonEmpty, nextAcc))
          else
            loop(nextCur, seen + cursor, nextConsumed, nextAcc, plMeta, hops + 1)
        }
    loop(initCursor, Set.empty, 0, Vector.empty, None, 0)

  private def fetchRecentPaged(
      deviceId: String,
      cred: StoredQishuiCredentials,
      limit: Int,
      offset: Int,
      cfg: QishuiConfig,
      nowMs: Long
  ): IO[QishuiRecentResult] =
    def loop(
        cursor: String,
        seen: Set[String],
        consumed: Int,
        acc: Vector[QishuiTrackItem],
        hops: Int
    ): IO[QishuiRecentResult] =
      if hops >= 20 || seen.contains(cursor) then
        IO.pure(QishuiRecentResult(offset, offset + acc.size, hasMore = false, tracks = acc))
      else
        val payload = Json.obj(
          "count" -> Json.fromInt(100),
          "cursor" -> Json.fromString(cursor),
          "media_type" -> Json.fromString("track"),
          "scene" -> Json.fromString("me_tab")
        )
        callPlatformAccount("/me/recent-played/", payload, deviceId, cred, allowRenew = true, allowRetry = true, cfg).flatMap { data =>
          val rows = arr(data.hcursor.downField("media").focus.getOrElse(Json.arr()))
          val batch = rows.flatMap { row =>
            val rawTs = longOpt(row.hcursor, "play_start_timestamp")
            val playedAtMs = rawTs.filter(_ > 0L).map(t => if t > 1_000_000_000_000L then t else t * 1000L)
            extractTrackEntity(row.hcursor.downField("media").focus.getOrElse(row)).flatMap { te =>
              cachePlayerInfoFromEntity(te, nowMs)
              parseTrackItem(te).map(_.copy(playedAt = playedAtMs))
            }
          }
          val dropCount = math.max(0, offset - consumed)
          val needed = limit - acc.size
          val added = batch.slice(dropCount, dropCount + needed)
          val nextAcc = acc ++ added
          val nextConsumed = consumed + batch.size
          val upstreamMore = bool(data.hcursor, "has_more")
          val nextCur = str(data.hcursor, "next_cursor")
          val hasMore = (nextConsumed > offset + nextAcc.size) || upstreamMore
          if nextAcc.size >= limit || !upstreamMore || nextCur.isEmpty || batch.isEmpty then
            IO.pure(QishuiRecentResult(offset, offset + nextAcc.size, hasMore && nextAcc.nonEmpty, nextAcc))
          else
            loop(nextCur, seen + cursor, nextConsumed, nextAcc, hops + 1)
        }
    loop("", Set.empty, 0, Vector.empty, 0)

  // --- Car Transport (Account ticket-guard vs Anonymous client_token) ---

  private def requireValidCredentials(cfg: QishuiConfig): IO[(String, StoredQishuiCredentials)] =
    for
      st <- stateRef.get
      nowMs <- clockEpochMs
      cred <- st.credentials match
        case None =>
          IO.raiseError(QishuiFailure("qishui_unauthorized", "Not logged in to Qishui Music; run 'groot qishui login' in terminal"))
        case Some(c) if c.expiresAtEpochMs < nowMs + 3600_000L =>
          refreshAndVerifyCredentials(c, st.deviceId, forceCodeRefresh = true, cfg)
        case Some(c) =>
          IO.pure(c)
    yield (st.deviceId, cred)

  // Car catalog & stream-grant read (/search/, /media/mget/, /feed/mode/, /feed/song-tab/, /playlist/detail/):
  // Douyin Car OAuth scopes bd-ticket-guard strictly to me_tab and interaction (rejecting catalog routes with
  // err_no = 28001003). Catalog & stream-grant routes instead authenticate with access-token: <client_token> plus
  // common_params.user_id set to the logged-in Car account's userId, unlocking SVIP full-length lossless tracks.
  private def callPlatformRead(subpath: String, bodyObj: Json, cfg: QishuiConfig): IO[Json] =
    for
      st <- stateRef.get
      nowMs <- clockEpochMs
      activeCredOpt <- st.credentials match
        case None => IO.pure(None)
        case Some(cred) if cred.expiresAtEpochMs < nowMs + 3600_000L =>
          refreshAndVerifyCredentials(cred, st.deviceId, forceCodeRefresh = true, cfg)
            .map(Some(_))
            .handleError(_ => Option.when(cred.expiresAtEpochMs > nowMs)(cred))
        case Some(cred) => IO.pure(Some(cred))
      userIdOpt = activeCredOpt.map(_.userId.trim).filter(_.nonEmpty)
      data <- callPlatformPublic(subpath, bodyObj, st.deviceId, userIdOpt, cfg)
    yield data

  private def callPlatformAccount(
      subpath: String,
      bodyObj: Json,
      deviceId: String,
      cred: StoredQishuiCredentials,
      allowRenew: Boolean,
      allowRetry: Boolean,
      cfg: QishuiConfig
  ): IO[Json] =
    for
      nowMs <- clockEpochMs
      guardHdrs <- IO(QishuiCrypto.guardHeaders(cred, subpath, nowMs / 1000L))
      withCommon = injectCommonParams(bodyObj, Option(cred.userId).filter(_.nonEmpty))
      url = buildCarUrl(cfg.openDouyinHost, s"${QishuiCrypto.PlatformPrefix}$subpath", deviceId, Vector.empty, nowMs)
      attempt <- sendCheckedPlatformJson(url, withCommon, guardHdrs, cfg).attempt
      data <- attempt match
        case Right(ok) => IO.pure(ok)
        case Left(err @ QishuiFailure("qishui_unauthorized", _)) if allowRenew =>
          refreshAndVerifyCredentials(cred, deviceId, forceCodeRefresh = true, cfg).flatMap { renewed =>
            if allowRetry then
              callPlatformAccount(subpath, bodyObj, deviceId, renewed, allowRenew = false, allowRetry = false, cfg)
            else IO.raiseError(err)
          }
        case Left(err) => IO.raiseError(err)
    yield data

  private def callPlatformPublic(
      subpath: String,
      bodyObj: Json,
      deviceId: String,
      userIdOpt: Option[String],
      cfg: QishuiConfig,
      isRetry: Boolean = false
  ): IO[Json] =
    for
      token <- getOrFetchClientToken(deviceId, forceNew = false, cfg)
      nowMs <- clockEpochMs
      withCommon = injectCommonParams(bodyObj, userIdOpt)
      url = buildCarUrl(cfg.openDouyinHost, s"${QishuiCrypto.PlatformPrefix}$subpath", deviceId, Vector.empty, nowMs)
      attempt <- sendCheckedPlatformJson(url, withCommon, Map("access-token" -> token), cfg).attempt
      data <- attempt match
        case Right(ok) => IO.pure(ok)
        case Left(QishuiFailure("qishui_client_token_expired", _)) if !isRetry =>
          for
            freshTok <- getOrFetchClientToken(deviceId, forceNew = true, cfg)
            now2 <- clockEpochMs
            url2 = buildCarUrl(cfg.openDouyinHost, s"${QishuiCrypto.PlatformPrefix}$subpath", deviceId, Vector.empty, now2)
            retried <- sendCheckedPlatformJson(url2, withCommon, Map("access-token" -> freshTok), cfg)
          yield retried
        case Left(QishuiFailure("qishui_client_token_expired", msg)) =>
          IO.raiseError(QishuiFailure("qishui_unauthorized", msg))
        case Left(err) =>
          IO.raiseError(err)
    yield data

  private def getOrFetchClientToken(deviceId: String, forceNew: Boolean, cfg: QishuiConfig): IO[String] =
    val fastPath = if forceNew then IO.pure(None) else clientTokenRef.get
    fastPath.flatMap {
      case Some(tok) if tok.nonEmpty => IO.pure(tok)
      case _ =>
        tokenMutex.lock.surround {
          (if forceNew then clientTokenRef.set(None).as(None) else clientTokenRef.get).flatMap {
            case Some(existing) if existing.nonEmpty => IO.pure(existing)
            case _ =>
              callOpenGet(
                cfg.openQishuiHost,
                s"${QishuiCrypto.PlatformPrefix}/client/token/get/",
                deviceId,
                Vector("trigger_type" -> "cold_start"),
                cfg
              ).flatMap { json =>
                opt(json.hcursor, "client_token").orElse(opt(json.hcursor.downField("data"), "client_token")) match
                  case Some(tok) => clientTokenRef.set(Some(tok)).as(tok)
                  case None      => IO.raiseError(QishuiFailure("qishui_upstream", "Qishui open platform did not return client_token"))
              }
          }
        }
    }

  private def refreshAndVerifyCredentials(
      old: StoredQishuiCredentials,
      deviceId: String,
      forceCodeRefresh: Boolean,
      cfg: QishuiConfig
  ): IO[StoredQishuiCredentials] =
    authMutex.lock.surround {
      stateRef.get.flatMap { curState =>
        curState.credentials match
          case None =>
            IO.raiseError(QishuiFailure("qishui_unauthorized", "Qishui session was signed out"))
          case Some(current) if current.ticket != old.ticket && current.expiresAtEpochMs > old.expiresAtEpochMs =>
            IO.pure(current)
          case Some(current) =>
            clockEpochMs.flatMap { nowMs =>
              val candidateIO: IO[StoredQishuiCredentials] =
                if !forceCodeRefresh && current.expiresAtEpochMs >= nowMs + 3600_000L then IO.pure(current)
                else
                  for
                    refreshJson <- callOpenGet(
                      cfg.openQishuiHost,
                      s"${QishuiCrypto.PlatformPrefix}/access/code/refresh/",
                      deviceId,
                      Vector("access_code" -> current.accessCode),
                      cfg
                    )
                    acData = unwrapNestedData(refreshJson)
                    newAccessCode <- IO.fromOption(opt(acData.hcursor, "access_code"))(
                      QishuiFailure("qishui_unauthorized", "Failed to refresh Qishui access_code; please run 'groot qishui login' again")
                    )
                    newOpenId = opt(acData.hcursor, "open_id").orElse(opt(acData.hcursor, "open_uid")).getOrElse(current.openId)
                    rawExp = longOpt(acData.hcursor, "expires_time")
                    freshGuard <- IO(QishuiCrypto.createGuard())
                    serverGuard <- exchangeAccessTicket(
                      accessCode = newAccessCode,
                      openId = newOpenId,
                      csrBase64 = Some(freshGuard.csrBase64),
                      existingCert = Some(current.guardCert),
                      expectedSpki = None,
                      cfg = cfg
                    )
                    baseExp = QishuiCrypto.normalizeExpiryEpochMs(rawExp, nowMs)
                    effExp = serverGuard.certNotAfterEpochMs.fold(baseExp)(ce => math.min(baseExp, ce))
                  yield current.copy(
                    ticket = serverGuard.ticket,
                    guardKeyPem = freshGuard.privateKeyPem,
                    guardCert = serverGuard.guardCert,
                    guardTsSign = serverGuard.guardTsSign,
                    accessCode = newAccessCode,
                    openId = newOpenId,
                    expiresAtEpochMs = effExp,
                    updatedAt = Some(Instant.ofEpochMilli(nowMs).toString)
                  )

              for
                candidate <- candidateIO
                profile <- fetchAccountProfile(candidate, deviceId, cfg)
                _ <- IO.raiseWhen(current.userId.nonEmpty && profile.userId != current.userId)(
                  QishuiFailure("qishui_unauthorized", "Qishui account identity changed during refresh")
                )
                updated = candidate.copy(
                  userId = profile.userId,
                  nickname = profile.nickname.orElse(current.nickname),
                  avatarUrl = profile.avatarUrl.orElse(current.avatarUrl),
                  isVip = profile.isVip
                )
                nextState = curState.copy(credentials = Some(updated), updatedAt = updated.updatedAt)
                _ <- kv.putJson(StateKey, nextState) *> stateRef.set(nextState)
              yield updated
            }
      }
    }

  private def exchangeAccessTicket(
      accessCode: String,
      openId: String,
      csrBase64: Option[String],
      existingCert: Option[String],
      expectedSpki: Option[Array[Byte]],
      cfg: QishuiConfig
  ): IO[QishuiCrypto.ServerGuardData] =
    val base = cfg.openClientHost.trim.stripSuffix("/")
    val url = s"$base/passport/open/get_access_ticket/?aid=1128&client_key=${urlEncode(QishuiCrypto.CarClientKey)}&device_platform=android"
    val formBody = s"access_code=${urlEncode(accessCode)}&open_id=${urlEncode(openId)}"
    val certHeader = csrBase64 match
      case Some(csr) => Header.Raw(CIString("bd-ticket-guard-client-csr"), csr)
      case None      => Header.Raw(CIString("bd-ticket-guard-client-cert"), existingCert.getOrElse(""))
    val hdrs = Headers(
      Header.Raw(CIString("User-Agent"), QishuiCrypto.CarUserAgent),
      Header.Raw(CIString("Content-Type"), "application/x-www-form-urlencoded"),
      Header.Raw(CIString("bd-ticket-guard-version"), "1"),
      certHeader
    )
    sendRawJson(Method.POST, url, hdrs, Some(formBody), cfg).flatMap { (json, respHeaders) =>
      val c = json.hcursor
      val errCode = intOpt(c, "err_no").orElse(intOpt(c, "error_code")).orElse(intOpt(c.downField("data"), "error_code")).getOrElse(0)
      val msgOpt = opt(c, "message")
      if errCode != 0 || msgOpt.exists(m => m != "success" && m.nonEmpty && errCode != 0) then
        val detail = opt(c.downField("data"), "description").orElse(msgOpt).getOrElse(s"code=$errCode")
        IO.raiseError(QishuiFailure("qishui_unauthorized", s"Qishui get_access_ticket rejected ($errCode): $detail"))
      else
        val guardRaw = respHeaders.get(CIString("bd-ticket-guard-server-data")).map(_.head.value)
        QishuiCrypto.readServerGuard(guardRaw, fallbackCert = existingCert, expectedSpki = expectedSpki) match
          case Right(ok) => IO.pure(ok)
          case Left(err) => IO.raiseError(QishuiFailure("qishui_upstream", s"Invalid Qishui ticket-guard response: $err"))
    }

  private def fetchAccountProfile(
      cred: StoredQishuiCredentials,
      deviceId: String,
      cfg: QishuiConfig
  ): IO[AccountProfile] =
    for
      nowMs <- clockEpochMs
      guardHdrs <- IO(QishuiCrypto.guardHeaders(cred, "/me/info/", nowMs / 1000L))
      body = injectCommonParams(Json.obj(), Option(cred.userId).filter(_.nonEmpty))
      url = buildCarUrl(cfg.openDouyinHost, s"${QishuiCrypto.PlatformPrefix}/me/info/", deviceId, Vector.empty, nowMs)
      data <- sendCheckedPlatformJson(url, body, guardHdrs, cfg)
      info = data.hcursor.downField("my_info")
      uid <- IO.fromOption(opt(info, "id").filter(id => id != "0" && id.length <= 512))(
        QishuiFailure("qishui_upstream", "Qishui /me/info/ did not return a valid user id")
      )
      nickname = opt(info, "nickname")
      isVip = bool(info, "is_vip")
      avatar = extractImageUrl(info.downField("medium_avatar_url").focus)
        .orElse(extractImageUrl(info.downField("avatar_url").focus))
        .orElse(extractImageUrl(info.downField("thumb_avatar_url").focus))
    yield AccountProfile(uid, nickname, avatar, isVip)

  private def callOAuthQr(
      stage: String,
      state: String,
      tokenOpt: Option[(String, Long)],
      cfg: QishuiConfig
  ): IO[Json] =
    val base = cfg.openDouyinHost.trim.stripSuffix("/")
    val basePairs = Vector(
      "aid" -> "1128",
      "client_key" -> QishuiCrypto.CarClientKey,
      "scope" -> QishuiCrypto.QrScope
    ) ++ tokenOpt.fold(Vector.empty[(String, String)]) { (tok, tsMs) =>
      Vector("token" -> tok, "timestamp" -> tsMs.toString)
    } ++ Vector(
      "state" -> state,
      "next" -> "",
      "jump_type" -> "native",
      "optional_scope_check" -> "",
      "optional_scope_uncheck" -> "",
      "customize_params" -> """{"source":"pc_auth","not_skip_confirm":"true"}""",
      "source_from" -> "native",
      "device_platform" -> "android",
      "app_identity" -> QishuiCrypto.CarAppIdentity,
      "signature" -> QishuiCrypto.CarSignature
    )
    val qs = basePairs.map((k, v) => s"${urlEncode(k)}=${urlEncode(v)}").mkString("&")
    val url = s"$base/oauth/$stage/?$qs"
    val hdrs = Headers(Header.Raw(CIString("User-Agent"), QishuiCrypto.CarUserAgent))
    sendRawJson(Method.GET, url, hdrs, None, cfg).flatMap { (json, _) =>
      val c = json.hcursor
      val errNo = intOpt(c, "err_no").orElse(intOpt(c, "error_code")).orElse(intOpt(c.downField("data"), "error_code")).getOrElse(0)
      if errNo != 0 then
        val desc = opt(c.downField("data"), "description").orElse(opt(c, "message")).getOrElse(s"code=$errNo")
        IO.raiseError(QishuiFailure("qishui_upstream", s"Qishui OAuth $stage failed ($errNo): $desc"))
      else
        IO.pure(unwrapNestedData(json))
    }

  private def callOpenGet(
      host: String,
      path: String,
      deviceId: String,
      extras: Vector[(String, String)],
      cfg: QishuiConfig
  ): IO[Json] =
    for
      nowMs <- clockEpochMs
      url = buildCarUrl(host, path, deviceId, extras, nowMs)
      hdrs = Headers(Header.Raw(CIString("User-Agent"), QishuiCrypto.CarUserAgent))
      pair <- sendRawJson(Method.GET, url, hdrs, None, cfg)
      (json, _) = pair
      c = json.hcursor
      errNo = intOpt(c, "err_no").orElse(intOpt(c.downField("data"), "error_code")).getOrElse(0)
      _ <-
        if errNo != 0 then
          val detail = extractUpstreamErrorMessage(c).getOrElse(s"code=$errNo")
          val code = if AuthErrorCodes.contains(errNo) then "qishui_unauthorized" else "qishui_upstream"
          IO.raiseError(QishuiFailure(code, s"Qishui open request failed ($errNo): $detail"))
        else IO.unit
    yield json

  private def sendCheckedPlatformJson(
      url: String,
      bodyObj: Json,
      extraHeaders: Map[String, String],
      cfg: QishuiConfig
  ): IO[Json] =
    val baseHdrs = Vector(
      Header.Raw(CIString("User-Agent"), QishuiCrypto.CarUserAgent),
      Header.Raw(CIString("Content-Type"), "application/json; charset=utf-8")
    ) ++ extraHeaders.toVector.map((k, v) => Header.Raw(CIString(k), v))
    sendRawJson(Method.POST, url, Headers(baseHdrs), Some(bodyObj.noSpaces), cfg).flatMap { (json, _) =>
      val c = json.hcursor
      val errNo = intOpt(c, "err_no").orElse(intOpt(c.downField("data"), "error_code")).getOrElse(0)
      if errNo == 28001008 then
        val detail = extractUpstreamErrorMessage(c).getOrElse("token expired")
        IO.raiseError(QishuiFailure("qishui_client_token_expired", s"Qishui token expired ($errNo): $detail"))
      else if AuthErrorCodes.contains(errNo) then
        val detail = extractUpstreamErrorMessage(c).getOrElse("auth required")
        IO.raiseError(QishuiFailure("qishui_unauthorized", s"Qishui authentication rejected ($errNo): $detail"))
      else if errNo != 0 then
        val detail = extractUpstreamErrorMessage(c).getOrElse(s"err_no=$errNo")
        IO.raiseError(QishuiFailure("qishui_upstream", s"Qishui rejected request ($errNo): $detail"))
      else
        c.downField("data").focus.filter(_.isObject) match
          case Some(d) => IO.pure(d)
          case None    => IO.pure(Json.obj())
    }

  private def sendRawJson(
      method: Method,
      url: String,
      headers: Headers,
      bodyTextOpt: Option[String],
      cfg: QishuiConfig
  ): IO[(Json, Headers)] =
    val timeout = Contracts.parseDuration(cfg.timeout)
    IO.defer {
      val uri = Uri.fromString(url).fold(e => throw QishuiFailure("invalid_qishui", e.message), identity)
      val finalHeaders = headers.put(
        Header.Raw(CIString("Accept"), "application/json"),
        Header.Raw(CIString("Accept-Encoding"), "gzip, deflate")
      )
      // IMPORTANT: apply .withHeaders(finalHeaders) AFTER .withEntity(b), because http4s EntityEncoder[IO, String]
      // otherwise overwrites explicit Content-Type (e.g. application/x-www-form-urlencoded) with text/plain!
      val baseReq = Request[IO](method = method, uri = uri)
      val req = bodyTextOpt.fold(baseReq)(b => baseReq.withEntity(b)).withHeaders(finalHeaders)
      http.run(req).use { resp =>
        readDecoded(resp, cfg.maxResponseBytes).flatMap { bytes =>
          val text = new String(bytes, UTF_8)
          if resp.status.code == 429 then
            IO.raiseError(QishuiFailure("qishui_rate_limited", "Qishui API rate limit triggered (HTTP 429)"))
          else if resp.status.code == 401 || resp.status.code == 403 then
            IO.raiseError(QishuiFailure("qishui_unauthorized", s"Qishui HTTP ${resp.status.code}"))
          else if resp.status.code == 404 then
            IO.raiseError(QishuiFailure("qishui_not_found", s"Qishui endpoint not found (HTTP 404)"))
          else if resp.status.code >= 400 then
            IO.raiseError(QishuiFailure("qishui_upstream", s"Qishui HTTP ${resp.status.code}: ${text.trim.take(200)}"))
          else
            parseJson(text) match
              case Right(json) => IO.pure((json, resp.headers))
              case Left(err) =>
                IO.raiseError(QishuiFailure("qishui_upstream", s"Invalid JSON from Qishui: ${err.message}"))
        }
      }
    }.timeoutTo(timeout, IO.raiseError(QishuiFailure("qishui_timeout", s"Qishui request timed out after $timeout")))
      .adaptError {
        case e: QishuiFailure => e
        case e =>
          QishuiFailure("qishui_upstream", s"Qishui transport failed: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
      }

  // --- PlayerInfo Cache ---

  private def cachePlayerInfoFromEntity(trackEntity: Json, nowMs: Long): Unit =
    val id = str(trackEntity.hcursor.downField("base_info"), "id")
    if id.nonEmpty then
      extractPlayerInfo(trackEntity).foreach { pi =>
        if hasAnyPlayerGrant(pi) then
          if playerInfoCache.size() > 512 then playerInfoCache.clear()
          val expSec = longOpt(pi.hcursor.downField("full").downField("video_model_info"), "expire_at")
            .orElse(longOpt(pi.hcursor.downField("preview").downField("video_model_info"), "expire_at"))
            .getOrElse(0L)
          val expMs = if expSec > 1_000_000_000L then expSec * 1000L else nowMs + 15L * 60_000L
          if expMs > nowMs + 5_000L then
            val existingHasFull = Option(playerInfoCache.get(id)).exists { (oldPi, oldExp) =>
              oldExp > nowMs + 10_000L && hasFullPlayerGrant(oldPi)
            }
            if !existingHasFull || hasFullPlayerGrant(pi) then
              playerInfoCache.put(id, (pi, expMs))
      }

  private def getCachedPlayerInfo(trackId: String, nowMs: Long): Option[Json] =
    Option(playerInfoCache.get(trackId)).flatMap { (pi, expMs) =>
      if expMs > nowMs + 10_000L then Some(pi)
      else
        playerInfoCache.remove(trackId)
        None
    }

object QishuiService:
  val StateKey = "qishui:state"
  private val WebUserAgent =
    "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Safari/537.36"
  private val AuthErrorCodes = Set(28001003, 28001007, 28001008, 10007)

  private val TrustedMediaHostSuffixes = Vector(
    "365yg.com", "douyinvod.com", "douyinscdn.com", "bytefcdn.com", "bytecdn.cn",
    "byteicdn.com", "ibytedtos.com", "pstatp.com", "snssdk.com", "bytedance.com",
    "bytedance.net", "bytetos.com", "volcvideo.com", "volccdn.com", "volces.com",
    "volcengineapi.com", "douyin.com", "qishui.com", "zijieapi.com"
  )

  private val SongDecisionPrompt =
    "选出最匹配用户搜歌关键词的歌曲：优先原唱官方完整可播版本（收藏与评论数高、时长正常），绝不选仅几十秒的试听残片或无关翻唱/DJ改版（除非用户明确搜翻唱/DJ）；若无匹配歌曲则选 0。"

  private final case class AccountProfile(
      userId: String,
      nickname: Option[String],
      avatarUrl: Option[String],
      isVip: Boolean
  )

  private final case class StreamCandidate(
      url: String,
      quality: QishuiAudioQuality,
      bitrateBps: Long,
      codec: String,
      spadeKeyHex: Option[String],
      previewOnly: Boolean
  )

  private final case class ResolvedStream(
      url: String,
      spadeKeyHex: Option[String],
      meta: QishuiQueuedTrack
  )

  def liveResource(ctx: ServerContext, config: IO[QishuiConfig]): Resource[IO, QishuiService] =
    for
      mpv <- MpvService.sharedResource(ctx.home, ctx.config(MpvModule.config), ctx.streams)
      decide <- DecideService.resource(
        grootHome = ctx.home,
        config = ctx.config(DecideModule.config),
        httpClient = Some(ctx.http),
        registerGlobal = false
      )
      svc <- resource(
        kv = ctx.kv,
        grootHome = ctx.home,
        config = config,
        httpClient = Some(ctx.http),
        playerBridge = QishuiPlayerBridge.live(mpv),
        decideBridge = QishuiDecideBridge.live(decide)
      )
    yield svc

  def resource(
      kv: KvService,
      grootHome: Path = groot.core.config.ApplicationConfig.defaultHome,
      config: IO[QishuiConfig] = IO.pure(QishuiConfig()),
      httpClient: Option[HttpClient] = None,
      clockEpochMs: IO[Long] = IO.realTime.map(_.toMillis),
      playerBridge: QishuiPlayerBridge = QishuiPlayerBridge.Unavailable,
      decideBridge: QishuiDecideBridge = QishuiDecideBridge.Unavailable
  ): Resource[IO, QishuiService] =
    for
      jdk <- JdkHttp.sharedOrManaged(httpClient)
      loadedOpt <- Resource.eval(kv.decodeJson[StoredQishuiState](StateKey).map(_.flatMap(_.toOption)).handleError(_ => None))
      initialState <- Resource.eval {
        loadedOpt match
          case Some(st) if QishuiCrypto.isValidDeviceId(st.deviceId) => IO.pure(st)
          case other =>
            val devId = QishuiCrypto.randomDeviceId()
            val fresh = StoredQishuiState(deviceId = devId, credentials = other.flatMap(_.credentials))
            kv.putJson(StateKey, fresh).attempt.as(fresh)
      }
      stateRef <- Resource.eval(Ref.of[IO, StoredQishuiState](initialState))
      clientTokenRef <- Resource.eval(Ref.of[IO, Option[String]](None))
      likedCacheRef <- Resource.eval(Ref.of[IO, Option[(String, String)]](None))
      authMutex <- Resource.eval(Mutex[IO])
      tokenMutex <- Resource.eval(Mutex[IO])
      feedCounters = new ConcurrentHashMap[String, (Int, Long)]()
      playerInfoCache = new ConcurrentHashMap[String, (Json, Long)]()
    yield new QishuiService(
      grootHome = grootHome,
      kv = kv,
      stateRef = stateRef,
      clientTokenRef = clientTokenRef,
      likedCacheRef = likedCacheRef,
      feedCounters = feedCounters,
      playerInfoCache = playerInfoCache,
      authMutex = authMutex,
      tokenMutex = tokenMutex,
      http = JdkHttp.fromJdkClient(jdk),
      playerBridge = playerBridge,
      decideBridge = decideBridge,
      config = config,
      clockEpochMs = clockEpochMs
    )

  // --- Parsing & Candidate Construction ---

  private[qishui] def extractTrackIdEither(raw: String): Either[QishuiFailure, String] =
    val clean = Option(raw).map(_.trim).getOrElse("")
    if clean.matches("^\\d{5,30}$") then Right(clean)
    else
      val candidates = Vector(clean, tryUrlDecode(clean)).distinct
      val TrackQueryRe = "(?:\\?|&)track_id=(\\d{5,30})(?:[&#]|$)".r
      val TrackPathRe = "/(?:track|song)/(\\d{5,30})(?:[/?#]|$)".r
      candidates
        .flatMap(s => TrackQueryRe.findFirstMatchIn(s).orElse(TrackPathRe.findFirstMatchIn(s)).map(_.group(1)))
        .headOption
        .toRight(QishuiFailure("invalid_qishui", s"Invalid Qishui track ID or URL: '$clean'"))

  private[qishui] def extractExplicitPlaylistUrlId(raw: String): Option[String] =
    val clean = Option(raw).map(_.trim).getOrElse("")
    val candidates = Vector(clean, tryUrlDecode(clean)).distinct
    val PlQueryRe = "(?:\\?|&)playlist_id=(\\d{5,30})(?:[&#]|$)".r
    val PlPathRe = "/(?:playlist|list)/(\\d{5,30})(?:[/?#]|$)".r
    candidates.flatMap(s => PlQueryRe.findFirstMatchIn(s).orElse(PlPathRe.findFirstMatchIn(s)).map(_.group(1))).headOption

  private[qishui] def extractPlaylistIdEither(raw: String): Either[QishuiFailure, String] =
    val clean = Option(raw).map(_.trim).getOrElse("")
    if clean.matches("^\\d{5,30}$") then Right(clean)
    else
      extractExplicitPlaylistUrlId(clean)
        .toRight(QishuiFailure("invalid_qishui", s"Invalid Qishui playlist ID or URL: '$clean'"))

  private def isLikedAlias(raw: String): Boolean =
    val lower = Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("")
    lower == "liked" || lower == "qishui-liked" || lower == "favorite" || lower == "favorites"

  private def extractTrackEntity(raw: Json): Option[Json] =
    val c = raw.hcursor
    val candidates = Vector(
      c.downField("track_entity").focus,
      c.downField("entity").downField("media").downField("track_entity").focus,
      c.downField("entity").downField("track").focus,
      c.downField("media").downField("track_entity").focus,
      c.downField("track").focus,
      Some(raw)
    ).flatten
    candidates.find { j =>
      j.isObject && (opt(j.hcursor.downField("base_info"), "id").isDefined || opt(j.hcursor, "id").isDefined)
    }

  private def extractPlayerInfo(trackEntity: Json): Option[Json] =
    trackEntity.hcursor.downField("player_info").focus.filter(j => j.isObject && j.asObject.exists(_.nonEmpty))

  private def hasFullPlayerGrant(playerInfo: Json): Boolean =
    playerInfo.hcursor.downField("full").downField("video_model_info").focus.exists(_.isObject)

  private def hasAnyPlayerGrant(playerInfo: Json): Boolean =
    hasFullPlayerGrant(playerInfo) ||
      playerInfo.hcursor.downField("preview").downField("video_model_info").focus.exists(_.isObject)

  private def parseTrackItem(trackEntity: Json): Option[QishuiTrackItem] =
    val c = trackEntity.hcursor
    val base = c.downField("base_info")
    val idOpt = opt(base, "id").orElse(opt(c, "id"))
    val nameOpt = opt(base, "name").orElse(opt(c, "name"))
    (idOpt, nameOpt).mapN { (id, name) =>
      val related = c.downField("related_info")
      val albumLink = related.downField("album_link")
      val artistLinks = arr(related.downField("artist_links").focus.getOrElse(Json.arr()))
      val artists = artistLinks.flatMap { a =>
        val ac = a.hcursor
        val aName = opt(ac, "name").orElse(opt(ac, "simple_display_name")).getOrElse("")
        val aId = opt(ac, "id").getOrElse("")
        Option.when(aName.nonEmpty)(QishuiArtist(aId, aName))
      }
      val durMs = longOpt(base, "duration_ms").orElse(longOpt(c, "duration")).getOrElse(0L)
      val display = c.downField("display_info")
      val coverOpt = extractImageUrl(display.downField("cover_url").focus)
        .orElse(extractImageUrl(display.downField("display").downField("cover_url").focus))
      val comm = c.downField("commerce_info")
      val playableCond = str(comm, "playable_condition").toLowerCase(Locale.ROOT)
      val payType = intOpt(comm, "payment_type").getOrElse(0)
      val vipReq = playableCond.contains("vip") || payType == 3
      val bitRates = arr(c.downField("player_info").downField("full").downField("bit_rates").focus.getOrElse(Json.arr()))
      val quals = bitRates
        .flatMap(b => opt(b.hcursor, "quality").map(normalizeQuality).map(_.toString))
        .distinct
      QishuiTrackItem(
        id = id,
        name = name,
        artist = artists.map(_.name).mkString(" / "),
        artists = artists,
        album = opt(albumLink, "name"),
        albumId = opt(albumLink, "id"),
        durationSec = math.round(durMs / 10.0) / 100.0,
        coverUrl = coverOpt,
        vipRequired = vipReq,
        qualities = quals
      )
    }

  private def parsePlaylistItem(plJson: Json, isOwned: Option[Boolean]): Option[QishuiPlaylistItem] =
    val c = plJson.hcursor
    val base = c.downField("base_info")
    val idOpt = opt(base, "id").orElse(opt(c, "id"))
    val titleOpt = opt(base, "title").orElse(opt(base, "name")).orElse(opt(c, "title")).orElse(opt(c, "name"))
    (idOpt, titleOpt).mapN { (id, title) =>
      val rc = c.downField("resource_cnt")
      val count = intOpt(rc, "track_cnt")
        .orElse(intOpt(rc, "media_count"))
        .orElse(intOpt(c.downField("stats"), "count_tracks"))
        .orElse(intOpt(c.downField("stats"), "media_count"))
        .orElse(intOpt(base, "count_tracks"))
        .orElse(intOpt(c, "count_tracks"))
        .getOrElse(0)
      val carType = intOpt(base, "type").orElse(intOpt(c, "type")).getOrElse(0)
      val display = c.downField("display_info")
      val coverOpt = extractImageUrl(display.downField("url_cover").focus)
        .orElse(extractImageUrl(display.downField("display").downField("url_cover").focus))
        .orElse(extractImageUrl(c.downField("cover_url").focus))
      QishuiPlaylistItem(
        id = id,
        title = title,
        trackCount = math.max(0, count),
        ownerId = opt(base, "owner_id").orElse(opt(c, "owner_id")),
        description = opt(base, "desc").orElse(opt(base, "description")).orElse(opt(c, "description")),
        coverUrl = coverOpt,
        isOwned = isOwned,
        isLikedPlaylist = carType == 1
      )
    }

  private def deduplicatePlaylists(items: Vector[QishuiPlaylistItem]): Vector[QishuiPlaylistItem] =
    val seen = scala.collection.mutable.HashSet.empty[String]
    items.filter(p => seen.add(p.id))

  private[qishui] def buildSongDecideOptions(candidates: Vector[(QishuiTrackItem, Json)]): Vector[DecideOption] =
    val seen = scala.collection.mutable.HashSet.empty[String]
    candidates.flatMap { (item, te) =>
      if !seen.add(item.id) then None
      else
        val pi = te.hcursor.downField("player_info")
        val hasFull = pi.downField("full").downField("video_model_info").focus.exists(_.isObject)
        val hasPreview = pi.downField("preview").downField("video_model_info").focus.exists(_.isObject)
        val playTag =
          if hasFull then
            val maxQ = if item.qualities.contains("lossless") then "无损FLAC" else "高音质"
            s"完整可播·$maxQ"
          else if hasPreview then "仅试听片段"
          else if item.vipRequired then "需VIP"
          else "歌曲"
        val stats = te.hcursor.downField("media_stats")
        val collectedOpt = longOpt(stats, "count_collected")
        val commentOpt = longOpt(stats, "count_comment")
        val durSec = item.durationSec.toLong
        val durText = s"${durSec / 60}分${durSec % 60}秒"
        val parts = Vector(
          Some(s"[$playTag] 《${item.name}》"),
          Option.when(item.artist.nonEmpty)(s"歌手:${item.artist}"),
          item.album.map(a => s"专辑:$a"),
          Some(s"时长:$durText"),
          collectedOpt.map(v => s"收藏:$v"),
          commentOpt.map(v => s"评论:$v")
        ).flatten
        Some(DecideOption(id = item.id, label = parts.mkString(" | ")))
    }

  private def extractCandidatesFromVideoModel(
      vmFocusOpt: Option[Json],
      previewOnly: Boolean,
      cfg: QishuiConfig
  ): Vector[StreamCandidate] =
    val vmJsonOpt = vmFocusOpt.flatMap { j =>
      j.asString.flatMap(s => parseJson(s).toOption).orElse(Option.when(j.isObject)(j))
    }
    vmJsonOpt match
      case None => Vector.empty
      case Some(vm) =>
        val rawList = vm.hcursor.downField("video_list").focus match
          case Some(j) if j.isArray  => arr(j)
          case Some(j) if j.isObject => j.asObject.get.values.toVector
          case _                     => Vector.empty
        rawList.flatMap { entry =>
          val ec = entry.hcursor
          val meta = ec.downField("video_meta")
          val enc = ec.downField("encrypt_info")
          val rawUrlOpt = opt(ec, "main_url").orElse(opt(ec, "backup_url"))
          val trustedUrlOpt = rawUrlOpt.flatMap(u => sanitizeTrustedMediaUrl(u, cfg))
          val isEnc = bool(enc, "encrypt") || opt(enc, "spade_a").isDefined || opt(ec, "PlayAuth").isDefined
          val method = str(enc, "encryption_method").toLowerCase(Locale.ROOT)
          val spadeRawOpt = opt(enc, "spade_a").orElse(opt(ec, "PlayAuth"))
          val keyEither: Option[Option[String]] =
            if !isEnc then Some(None)
            else if method.nonEmpty && method != "cenc-aes-ctr" then None
            else spadeRawOpt.flatMap(QishuiCrypto.decodeSpadeKey).map(Some(_))

          (trustedUrlOpt, keyEither).mapN { (url, keyOpt) =>
            val qRaw = opt(meta, "quality").orElse(opt(ec, "quality")).getOrElse("standard")
            val br = longOpt(meta, "bitrate").orElse(longOpt(ec, "bitrate")).getOrElse(0L)
            val codec = opt(meta, "codec_type").orElse(opt(meta, "vtype")).getOrElse("aac")
            StreamCandidate(
              url = url,
              quality = normalizeQuality(qRaw),
              bitrateBps = br,
              codec = codec,
              spadeKeyHex = keyOpt,
              previewOnly = previewOnly
            )
          }
        }

  private def extractCandidatesFromVodPlayInfo(
      vodJson: Json,
      previewOnly: Boolean,
      cfg: QishuiConfig
  ): Vector[StreamCandidate] =
    val c = vodJson.hcursor
    val listJson = c.downField("Result").downField("Data").downField("PlayInfoList").focus
      .orElse(c.downField("data").downField("PlayInfoList").focus)
      .orElse(c.downField("PlayInfoList").focus)
      .getOrElse(Json.arr())
    arr(listJson).flatMap { item =>
      val ic = item.hcursor
      val urlOpt = opt(ic, "MainPlayUrl").orElse(opt(ic, "BackupPlayUrl")).flatMap(u => sanitizeTrustedMediaUrl(u, cfg))
      val paOpt = opt(ic, "PlayAuth")
      val isEnc = paOpt.isDefined || intOpt(ic, "Encrypt").exists(_ != 0)
      val keyEither: Option[Option[String]] =
        if !isEnc then Some(None)
        else paOpt.flatMap(QishuiCrypto.decodeSpadeKey).map(Some(_))
      (urlOpt, keyEither).mapN { (url, keyOpt) =>
        StreamCandidate(
          url = url,
          quality = normalizeQuality(opt(ic, "Quality").getOrElse("standard")),
          bitrateBps = longOpt(ic, "Bitrate").getOrElse(0L),
          codec = opt(ic, "Codec").orElse(opt(ic, "Format")).getOrElse("aac"),
          spadeKeyHex = keyOpt,
          previewOnly = previewOnly
        )
      }
    }

  private def selectPreferredCandidate(
      candidates: Vector[StreamCandidate],
      wanted: QishuiAudioQuality
  ): Option[StreamCandidate] =
    if candidates.isEmpty then None
    else
      val withinCap = candidates.filter(_.quality.rank <= wanted.rank)
      val pool = if withinCap.nonEmpty then withinCap else candidates
      Some(
        pool.maxBy { c =>
          (if withinCap.nonEmpty then c.quality.rank else -c.quality.rank, c.bitrateBps, if c.spadeKeyHex.isEmpty then 1 else 0)
        }
      )

  private def normalizeQuality(raw: String): QishuiAudioQuality =
    Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("") match
      case "hi_res" | "hires" | "original"                     => QishuiAudioQuality.hires
      case "lossless" | "spatial" | "immersive"                => QishuiAudioQuality.lossless
      case "high" | "higher" | "higherer" | "highest" | "excellent" => QishuiAudioQuality.high
      case _                                                   => QishuiAudioQuality.standard

  private def sanitizeTrustedMediaUrl(rawUrl: String, cfg: QishuiConfig): Option[String] =
    Uri.fromString(Option(rawUrl).map(_.trim).getOrElse("")).toOption.flatMap { uri =>
      val scheme = uri.scheme.map(_.value.toLowerCase(Locale.ROOT)).getOrElse("")
      val host = uri.host.map(_.value.toLowerCase(Locale.ROOT)).getOrElse("")
      val allowLocalMock =
        cfg.openDouyinHost.contains("127.0.0.1") ||
          cfg.openDouyinHost.contains("localhost") ||
          cfg.lunaHost.contains("127.0.0.1") ||
          cfg.lunaHost.contains("localhost")
      val isLocal = allowLocalMock && (host == "127.0.0.1" || host == "localhost") && (scheme == "http" || scheme == "https")
      val isTrustedCdn =
        scheme == "https" &&
          uri.userInfo.isEmpty &&
          TrustedMediaHostSuffixes.exists(sfx => host == sfx || host.endsWith(s".$sfx"))
      Option.when(isLocal || isTrustedCdn)(uri.renderString)
    }

  private def extractImageUrl(jsonOpt: Option[Json]): Option[String] =
    jsonOpt.flatMap { j =>
      j.asString.map(_.trim).filter(_.startsWith("http")).orElse {
        val c = j.hcursor
        val urls = arr(c.downField("urls").focus.getOrElse(Json.arr())).flatMap(_.asString).filter(_.startsWith("http"))
        val uriStr = str(c, "uri")
        if urls.nonEmpty && uriStr.nonEmpty then Some(s"${urls.head}$uriStr~c5_300x300.jpeg")
        else urls.headOption
      }
    }

  // --- Qishui Mixed Line/Word Lyric -> Standard LRC Converter ---

  private val TimedLineRe = "^\\[(\\d+),(\\d+)\\](.*)$".r
  private val WordTagRe = "[<(]\\d+,\\d+,\\d+[>)]".r

  private def extractLrcFromTrackEntity(trackEntity: Json): Option[String] =
    val c = trackEntity.hcursor
    val contentOpt = opt(c.downField("display_info").downField("lyric_info").downField("lyric_entity"), "content")
      .orElse(opt(c.downField("lyric_info").downField("lyric_entity"), "content"))
    contentOpt.flatMap(convertQishuiLyricToLrc)

  private[qishui] def convertQishuiLyricToLrc(rawContent: String): Option[String] =
    val text = Option(rawContent).map(_.trim).getOrElse("")
    if text.isEmpty then None
    else if text.contains("[00:") || text.contains("[01:") then Some(text)
    else
      val lines = text.linesIterator.flatMap { rawLn =>
        rawLn.trim match
          case TimedLineRe(startStr, _, body) =>
            val startMs = startStr.toLongOption.getOrElse(0L).max(0L)
            val plain = WordTagRe.replaceAllIn(body, "").trim
            Option.when(plain.nonEmpty) {
              val mins = startMs / 60000L
              val secs = (startMs % 60000L) / 1000L
              val cs = (startMs % 1000L) / 10L
              f"[$mins%02d:$secs%02d.$cs%02d]$plain"
            }
          case _ => None
      }.toVector
      Option.when(lines.nonEmpty)(lines.mkString("\n"))

  // --- Request / Response Utilities ---

  private def buildCarUrl(
      host: String,
      path: String,
      deviceId: String,
      extras: Vector[(String, String)],
      nowMs: Long
  ): String =
    val base = host.trim.stripSuffix("/")
    val cleanPath = if path.startsWith("/") then path else s"/$path"
    val common = Vector(
      "aid" -> "765213",
      "app_id" -> "765213",
      "app_name" -> "byte_autoservice_lite",
      "version_code" -> "100010",
      "version_name" -> "1.0.10",
      "channel" -> "bydSong",
      "sdk_aid" -> "753999",
      "caller_name" -> "luna_open_sdk",
      "sdk_version_code" -> "100000100",
      "sdk_version_name" -> "0.0.1",
      "sdk_channel" -> "Test",
      "device_id" -> deviceId,
      "did" -> deviceId,
      "iid" -> deviceId,
      "vehicle_id" -> s"qishui-$deviceId",
      "vehicle_type" -> "BYD",
      "device_brand" -> "BYD",
      "device_type" -> "BYD",
      "device_platform" -> "android",
      "resolution" -> "1920x1080",
      "os_version" -> "13",
      "ac" -> "wifi",
      "_timestamp" -> (nowMs / 1000L).toString,
      "_nonce" -> QishuiCrypto.randomNonce().toString
    ) ++ extras
    val qs = common.map((k, v) => s"${urlEncode(k)}=${urlEncode(v)}").mkString("&")
    s"$base$cleanPath?$qs"

  private def injectCommonParams(bodyObj: Json, userIdOpt: Option[String]): Json =
    val common = userIdOpt match
      case Some(uid) => Json.obj("user_id" -> Json.fromString(uid))
      case None      => Json.obj()
    bodyObj.asObject match
      case Some(obj) => Json.fromJsonObject(obj.add("common_params", common))
      case None      => Json.obj("common_params" -> common)

  private def unwrapNestedData(root: Json): Json =
    val d1 = root.hcursor.downField("data").focus.filter(_.isObject).getOrElse(root)
    d1.hcursor.downField("data").focus.filter(_.isObject).getOrElse(d1)

  private def extractUpstreamErrorMessage(c: HCursor): Option[String] =
    val d = c.downField("data")
    opt(c, "status_msg")
      .orElse(opt(c, "message"))
      .orElse(opt(c, "description"))
      .orElse(opt(d, "description"))
      .orElse(opt(d, "message"))
      .orElse(opt(d, "status_msg"))
      .map(_.take(200))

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
          IO.raiseError(QishuiFailure("qishui_limit", s"Qishui response exceeds ${cap / 1024} KiB limit"))
        else IO.pure(raw)
      }

  private def urlEncode(s: String): String = URLEncoder.encode(s, UTF_8)
  private def tryUrlDecode(s: String): String =
    try URLDecoder.decode(s, UTF_8) catch case _: Throwable => s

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
