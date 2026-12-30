package groot.bilibili

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Semaphore
import cats.syntax.all.*
import framework.validation.Contracts
import fs2.compression.{Compression, InflateParams}
import groot.ServerContext
import groot.core.http.JdkHttp
import groot.decide.{DecideChoiceRequest, DecideChoiceResult, DecideFailure, DecideModule, DecideOption, DecideService}
import groot.mpv.{MpvFailure, MpvInstanceStatus, MpvModule, MpvPlayRequest, MpvService, MpvValidation}
import groot.sway.{PresentMode, SwayFailure, SwayModule, SwayService}
import io.circe.{ACursor, HCursor, Json}
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.util.Locale
import org.http4s.{Header, Headers, Method, Query, Request, Response, Uri}
import org.http4s.client.Client
import org.typelevel.ci.CIString
import scala.concurrent.duration.*

private[bilibili] trait BilibiliPlayerBridge:
  def playOnMpv(req: MpvPlayRequest): IO[MpvInstanceStatus]
  def presentOnSway(windowClass: String): IO[Vector[Long]]

private[bilibili] object BilibiliPlayerBridge:
  val Unavailable: BilibiliPlayerBridge = new BilibiliPlayerBridge:
    override def playOnMpv(req: MpvPlayRequest): IO[MpvInstanceStatus] =
      IO.raiseError(BilibiliFailure("bilibili_unavailable", "MpvService bridge is not attached to BilibiliService"))
    override def presentOnSway(windowClass: String): IO[Vector[Long]] =
      IO.pure(Vector.empty)

  def live(mpv: MpvService, sway: SwayService): BilibiliPlayerBridge = new BilibiliPlayerBridge:
    override def playOnMpv(req: MpvPlayRequest): IO[MpvInstanceStatus] =
      mpv.play(req).adaptError {
        case e: MpvFailure =>
          val mapped = e.code match
            case "invalid_mpv"     => "invalid_bilibili"
            case "mpv_unavailable" => "bilibili_unavailable"
            case "mpv_timeout"     => "bilibili_timeout"
            case _                 => "bilibili_upstream"
          BilibiliFailure(mapped, s"mpv playback failed (${e.code}): ${e.getMessage}")
      }

    override def presentOnSway(windowClass: String): IO[Vector[Long]] =
      sway
        .present(target = windowClass, mode = PresentMode.fullscreen, replaceStage = true)
        .map(_.presentedConIds)
        .adaptError {
          case e: SwayFailure =>
            BilibiliFailure("bilibili_unavailable", s"Sway present failed (${e.code}): ${e.getMessage}")
        }

private[bilibili] trait BilibiliDecideBridge:
  def chooseCandidate(req: DecideChoiceRequest): IO[DecideChoiceResult]

private[bilibili] object BilibiliDecideBridge:
  val Unavailable: BilibiliDecideBridge = new BilibiliDecideBridge:
    override def chooseCandidate(req: DecideChoiceRequest): IO[DecideChoiceResult] =
      IO.raiseError(BilibiliFailure("bilibili_unavailable", "Local DecideService is not attached to BilibiliService"))

  def live(decide: DecideService): BilibiliDecideBridge = new BilibiliDecideBridge:
    override def chooseCandidate(req: DecideChoiceRequest): IO[DecideChoiceResult] =
      decide.choice(req).adaptError {
        case e: DecideFailure =>
          val mapped = e.code match
            case "invalid_decide"     => "invalid_bilibili"
            case "decide_unavailable" => "bilibili_unavailable"
            case "decide_timeout"     => "bilibili_timeout"
            case _                    => "bilibili_upstream"
          BilibiliFailure(mapped, s"Decision model failed (${e.code}): ${e.getMessage}")
      }

final class BilibiliService private (
    http: Client[IO],
    cookieStore: BilibiliCookieStore,
    playerBridge: BilibiliPlayerBridge,
    decideBridge: BilibiliDecideBridge,
    wbiRef: Ref[IO, Option[BilibiliService.CachedWbi]],
    wbiGate: Semaphore[IO],
    config: IO[BilibiliConfig],
    clockEpochMs: IO[Long]
):
  import BilibiliService.*

  def search(
      keyword: String,
      kind: BilibiliSearchKind,
      order: BilibiliSearchOrder,
      page: Int,
      limit: Int
  ): IO[BilibiliSearchResult] =
    val cleanKeyword = Option(keyword).map(_.trim).getOrElse("")
    if cleanKeyword.isEmpty then IO.raiseError(BilibiliFailure("invalid_bilibili", "keyword must not be blank"))
    else
      val safePage = clamp(page, 1, 50)
      val safeLimit = clamp(limit, 1, 50)
      val searchType = kind match
        case BilibiliSearchKind.video   => "video"
        case BilibiliSearchKind.bangumi => "media_bangumi"
        case BilibiliSearchKind.media   => "media_ft"
      val baseParams = Map(
        "search_type" -> searchType,
        "keyword" -> cleanKeyword,
        "page" -> safePage.toString,
        "page_size" -> safeLimit.toString
      ) ++ (if kind == BilibiliSearchKind.video then Map("order" -> order.toString) else Map.empty)

      for
        cfg <- config
        cookies <- cookieStore.loadCookies(cfg)
        authed = BilibiliCookieStore.hasLogin(cookies)
        data <- getWbiData("/x/web-interface/wbi/search/type", baseParams, cfg, cookies)
        c = data.hcursor
        total = int(c, "numResults")
        rawItems = arr(c.downField("result").focus.getOrElse(Json.arr())).take(safeLimit)
        items = rawItems.flatMap(item => parseSearchItem(item.hcursor, kind))
      yield BilibiliSearchResult(
        keyword = cleanKeyword,
        kind = kind,
        order = order,
        page = safePage,
        totalResults = total,
        authenticated = authed,
        items = items
      )

  def video(rawId: String): IO[BilibiliVideo] =
    for
      cfg <- config
      cookies <- cookieStore.loadCookies(cfg)
      authed = BilibiliCookieStore.hasLogin(cookies)
      resolved <- resolveVideoTarget(rawId, cfg, cookies)
      (target, _) = resolved
      result <- fetchVideoByTarget(target, cfg, cookies, authed)
    yield result

  def play(opts: BilibiliPlayOptions): IO[BilibiliPlayResult] =
    val cleanMpvName = Option(opts.mpvName).map(_.trim).getOrElse("")
    val cleanIdOpt = opts.id.map(_.trim).filter(_.nonEmpty)
    val cleanQueryOpt = opts.query.map(_.trim).filter(_.nonEmpty)
    if cleanIdOpt.isDefined == cleanQueryOpt.isDefined then
      IO.raiseError(BilibiliFailure("invalid_bilibili", "Provide either id (e.g. BV.../ss...) OR query (search keyword), not both"))
    else if !cleanMpvName.matches(MpvValidation.NamePattern) then
      IO.raiseError(BilibiliFailure("invalid_bilibili", s"Invalid mpvName '$cleanMpvName'"))
    else if cleanMpvName == "cast" then
      IO.raiseError(BilibiliFailure("invalid_bilibili", "mpvName 'cast' is reserved for mobile casting; use 'main' or another name"))
    else if opts.page.exists(_ < 1) then
      IO.raiseError(BilibiliFailure("invalid_bilibili", "page must be >= 1"))
    else if opts.startSec.exists(s => !s.isFinite || s < 0.0) then
      IO.raiseError(BilibiliFailure("invalid_bilibili", "startSec must be >= 0"))
    else if opts.volume.exists(v => v < 0 || v > 150) then
      IO.raiseError(BilibiliFailure("invalid_bilibili", "volume must be between 0 and 150"))
    else if opts.speed.exists(s => !s.isFinite || s < 0.25 || s > 4.0) then
      IO.raiseError(BilibiliFailure("invalid_bilibili", "speed must be between 0.25 and 4.0"))
    else
      for
        cfg <- config
        cookies <- cookieStore.loadCookies(cfg)
        authed = BilibiliCookieStore.hasLogin(cookies)
        selection <- cleanIdOpt match
          case Some(explicitId) =>
            IO.pure((explicitId, None, None, None))
          case None =>
            selectTargetByQuery(cleanQueryOpt.get, opts.model).map { (chosenId, conf, mdl) =>
              (chosenId, cleanQueryOpt, Some(conf), Some(mdl))
            }
        (effectiveTargetId, matchedQueryOpt, matchedConfOpt, decisionModelOpt) = selection
        resolved <- resolveVideoTarget(effectiveTargetId, cfg, cookies)
        (target, urlPageOpt) = resolved
        videoInfo <- fetchVideoByTarget(target, cfg, cookies, authed)
        plan <- IO.fromEither(buildPlaybackPlan(videoInfo, target, urlPageOpt, opts))
        mpvStatus <- playerBridge.playOnMpv(
          MpvPlayRequest(
            name = cleanMpvName,
            urls = plan.queuedUrls,
            append = false,
            video = opts.video,
            ytdl = true,
            startSec = Option.when(plan.startSec > 0.0)(plan.startSec),
            volume = opts.volume,
            speed = opts.speed
          )
        )
        winClassOpt = mpvStatus.windowClass.orElse(Option.when(opts.video)(MpvValidation.windowClassFor(cleanMpvName)))
        presentedConIds <- (winClassOpt, opts.video && opts.present) match
          case (Some(wc), true) => playerBridge.presentOnSway(wc)
          case _                => IO.pure(Vector.empty[Long])
      yield BilibiliPlayResult(
        kind = videoInfo.kind,
        title = videoInfo.title,
        partTitle = plan.selectedPart.title,
        bvid = plan.selectedPart.bvid.orElse(videoInfo.bvid),
        aid = plan.selectedPart.aid.orElse(videoInfo.aid),
        seasonId = videoInfo.seasonId,
        epId = plan.selectedPart.epId.orElse(videoInfo.epId),
        ugcSeasonId = videoInfo.ugcSeasonId,
        ugcSeasonTitle = videoInfo.ugcSeasonTitle,
        selectedPage = plan.selectedPart.page,
        totalPages = plan.totalPages,
        resumedFromHistory = plan.resumedFromHistory,
        startSec = plan.startSec,
        currentUrl = plan.queuedUrls.head,
        queuedCount = plan.queuedUrls.size,
        mpvName = cleanMpvName,
        windowClass = winClassOpt,
        presented = presentedConIds.nonEmpty,
        presentedConIds = presentedConIds,
        matchedQuery = matchedQueryOpt,
        matchedConfidence = matchedConfOpt,
        decisionModel = decisionModelOpt
      )

  private def selectTargetByQuery(
      queryText: String,
      modelOverride: Option[String]
  ): IO[(String, Double, String)] =
    val coreQuery = stripGenreQualifiers(queryText)
    for
      recalls <- (
        search(coreQuery, BilibiliSearchKind.media, BilibiliSearchOrder.totalrank, page = 1, limit = 5).attempt,
        search(coreQuery, BilibiliSearchKind.bangumi, BilibiliSearchOrder.totalrank, page = 1, limit = 5).attempt,
        search(queryText, BilibiliSearchKind.video, BilibiliSearchOrder.totalrank, page = 1, limit = 12).attempt
      ).parTupled
      (mediaEi, bangumiEi, videoEi) = recalls
      _ <-
        if mediaEi.isLeft && bangumiEi.isLeft && videoEi.isLeft then
          IO.raiseError(videoEi.swap.toOption.get)
        else IO.unit
      officialItems = sortOfficialSeasons(
        mediaEi.toOption.toVector.flatMap(_.items) ++ bangumiEi.toOption.toVector.flatMap(_.items)
      )
      merged = officialItems ++ videoEi.toOption.toVector.flatMap(_.items)
      options = buildCandidateOptions(merged)
      _ <- IO.raiseWhen(options.isEmpty)(
        BilibiliFailure("bilibili_not_found", s"No Bilibili search results found for '$queryText'")
      )
      decision <- decideBridge.chooseCandidate(
        DecideChoiceRequest(
          question = SearchPlayDecisionPrompt,
          context = Some(s"用户搜索词：$queryText"),
          options = options,
          allowNone = true,
          minConfidence = 0.2,
          model = modelOverride.map(_.trim).filter(_.nonEmpty)
        )
      )
      chosenId <- IO.fromOption(decision.selectedId)(
        BilibiliFailure(
          "bilibili_not_found",
          s"No candidate matched '$queryText' with sufficient confidence (noneProbability=${decision.noneProbability})"
        )
      )
    yield (chosenId, decision.confidence, decision.model)

  def history(
      limit: Int,
      business: BilibiliHistoryType,
      max: Option[Long],
      viewAt: Option[Long],
      cursorBusiness: Option[String]
  ): IO[BilibiliHistoryPage] =
    val safeLimit = clamp(limit, 1, 50)
    for
      cfg <- config
      cookies <- requireAuthenticatedCookies(cfg)
      typeParam = business match
        case BilibiliHistoryType.all     => Map.empty[String, String]
        case BilibiliHistoryType.archive => Map("type" -> "archive")
        case BilibiliHistoryType.pgc     => Map("type" -> "pgc")
        case BilibiliHistoryType.live    => Map("type" -> "live")
      cursorParams =
        max.filter(_ > 0L).map(v => "max" -> v.toString).toMap ++
          viewAt.filter(_ > 0L).map(v => "view_at" -> v.toString).toMap ++
          cursorBusiness.map(_.trim).filter(_.nonEmpty).map(v => "business" -> v).toMap
      data <- getPlainData(
        "/x/web-interface/history/cursor",
        Map("ps" -> safeLimit.toString) ++ typeParam ++ cursorParams,
        cfg,
        cookies
      )
      c = data.hcursor
      rawList = arr(c.downField("list").focus.getOrElse(Json.arr())).take(safeLimit)
      items = rawList.flatMap(j => parseHistoryItem(j.hcursor))
      cur = c.downField("cursor")
      curMax = long(cur, "max")
      curViewAt = long(cur, "view_at")
      curBiz = str(cur, "business")
      nextCur = Option.when(items.nonEmpty && (curMax > 0L || curViewAt > 0L))(
        BilibiliHistoryCursor(curMax, curViewAt, curBiz)
      )
    yield BilibiliHistoryPage(items, nextCur)

  def feed(
      source: BilibiliFeedSource,
      limit: Int,
      page: Int,
      offset: Option[String]
  ): IO[BilibiliFeedPage] =
    val safeLimit = clamp(limit, 1, 30)
    val safePage = clamp(page, 1, 50)
    config.flatMap { cfg =>
      source match
        case BilibiliFeedSource.recommend =>
          for
            cookies <- cookieStore.loadCookies(cfg)
            authed = BilibiliCookieStore.hasLogin(cookies)
            params = Map(
              "ps" -> safeLimit.toString,
              "fresh_idx" -> safePage.toString,
              "fresh_idx_1h" -> safePage.toString,
              "feed_version" -> "V8"
            )
            data <- getWbiData("/x/web-interface/wbi/index/top/feed/rcmd", params, cfg, cookies)
            items = arr(data.hcursor.downField("item").focus.getOrElse(Json.arr()))
              .flatMap(j => parseRecommendItem(j.hcursor))
              .take(safeLimit)
          yield BilibiliFeedPage(source, safePage, authed, hasMore = items.nonEmpty, nextOffset = None, items = items)

        case BilibiliFeedSource.following =>
          for
            cookies <- requireAuthenticatedCookies(cfg)
            params = Map("type" -> "video", "page" -> safePage.toString) ++
              offset.map(_.trim).filter(_.nonEmpty).map("offset" -> _).toMap
            data <- getPlainData("/x/polymer/web-dynamic/v1/feed/all", params, cfg, cookies)
            c = data.hcursor
            hasMore = bool(c, "has_more")
            nextOff = opt(c, "offset")
            items = arr(c.downField("items").focus.getOrElse(Json.arr()))
              .flatMap(j => parseFollowingDynamicItem(j.hcursor))
              .take(safeLimit)
          yield BilibiliFeedPage(source, safePage, authenticated = true, hasMore = hasMore, nextOffset = nextOff, items = items)

        case BilibiliFeedSource.popular =>
          for
            cookies <- cookieStore.loadCookies(cfg)
            authed = BilibiliCookieStore.hasLogin(cookies)
            params = Map("ps" -> safeLimit.toString, "pn" -> safePage.toString)
            data <- getPlainData("/x/web-interface/popular", params, cfg, cookies)
            c = data.hcursor
            noMore = bool(c, "no_more")
            items = arr(c.downField("list").focus.getOrElse(Json.arr()))
              .flatMap(j => parsePopularItem(j.hcursor))
              .take(safeLimit)
          yield BilibiliFeedPage(source, safePage, authed, hasMore = !noMore && items.nonEmpty, nextOffset = None, items = items)
    }

  private def fetchVideoByTarget(
      target: VideoTarget,
      cfg: BilibiliConfig,
      cookies: Map[String, String],
      authed: Boolean
  ): IO[BilibiliVideo] =
    target match
      case VideoTarget.Bvid(bvid)  => fetchUgcVideo(Map("bvid" -> bvid), cfg, cookies, authed)
      case VideoTarget.Aid(aid)    => fetchUgcVideo(Map("aid" -> aid.toString), cfg, cookies, authed)
      case VideoTarget.Season(ss)  => fetchPgcVideo(Map("season_id" -> ss.toString), None, cfg, cookies, authed)
      case VideoTarget.Episode(ep) => fetchPgcVideo(Map("ep_id" -> ep.toString), Some(ep), cfg, cookies, authed)

  private def fetchUgcVideo(
      idParams: Map[String, String],
      cfg: BilibiliConfig,
      cookies: Map[String, String],
      authed: Boolean
  ): IO[BilibiliVideo] =
    for
      data <- getWbiData("/x/web-interface/wbi/view", idParams, cfg, cookies)
      c = data.hcursor
      bvidOpt = opt(c, "bvid")
      aidOpt = longOpt(c, "aid")
      cidOpt = longOpt(c, "cid")
      canonicalUrl = bvidOpt
        .map(bv => s"https://www.bilibili.com/video/$bv")
        .orElse(aidOpt.map(av => s"https://www.bilibili.com/video/av$av"))
        .getOrElse("https://www.bilibili.com")
      rawPages = arr(c.downField("pages").focus.getOrElse(Json.arr()))
      totalPages = rawPages.size
      pages = rawPages.flatMap { pj =>
        val pc = pj.hcursor
        longOpt(pc, "cid").map { cid =>
          val pg = math.max(1, int(pc, "page", 1))
          val part = cleanText(str(pc, "part"))
          val pUrl = if totalPages > 1 then s"$canonicalUrl?p=$pg" else canonicalUrl
          BilibiliVideoPage(
            page = pg,
            cid = cid,
            title = if part.nonEmpty then part else s"P$pg",
            durationSec = math.max(0L, long(pc, "duration")),
            bvid = bvidOpt,
            aid = aidOpt,
            playUrl = pUrl
          )
        }
      }
      (ugcSeasonIdOpt, ugcSeasonTitleOpt, seasonEps) = parseUgcSeason(c.downField("ugc_season"), bvidOpt, aidOpt)
      progressTriple <- (aidOpt, cidOpt) match
        case (Some(aid), Some(cid)) if authed =>
          getWbiData("/x/player/wbi/v2", Map("aid" -> aid.toString, "cid" -> cid.toString), cfg, cookies)
            .map { pData =>
              val pc = pData.hcursor
              val playTimeMs = long(pc, "last_play_time")
              val playCidOpt = longOpt(pc, "last_play_cid").filter(_ > 0L)
              val progSecOpt = Option.when(playTimeMs > 0L)(playTimeMs / 1000L)
              val playPageOpt = playCidOpt.flatMap(lcid => pages.find(_.cid == lcid).map(_.page))
              (progSecOpt, playCidOpt, playPageOpt)
            }
            .recover(_ => (None, None, None))
        case _ => IO.pure((None, None, None))
      (progressSecOpt, lastPlayCidOpt, lastPlayPageOpt) = progressTriple
      owner = c.downField("owner")
      stat = c.downField("stat")
    yield BilibiliVideo(
      kind = "video",
      bvid = bvidOpt,
      aid = aidOpt,
      cid = cidOpt,
      ugcSeasonId = ugcSeasonIdOpt,
      ugcSeasonTitle = ugcSeasonTitleOpt,
      title = cleanText(str(c, "title")),
      description = cleanText(str(c, "desc")),
      author = opt(owner, "name").map(cleanText),
      authorMid = longOpt(owner, "mid"),
      durationSec = math.max(0L, long(c, "duration")),
      publishedAt = longOpt(c, "pubdate"),
      views = longOpt(stat, "view"),
      danmaku = longOpt(stat, "danmaku"),
      likes = longOpt(stat, "like"),
      coins = longOpt(stat, "coin"),
      favorites = longOpt(stat, "favorite"),
      coverUrl = normalizeUrl(opt(c, "pic")),
      playUrl = canonicalUrl,
      authenticated = authed,
      progressSec = progressSecOpt,
      lastPlayCid = lastPlayCidOpt,
      lastPlayPage = lastPlayPageOpt,
      pages = pages,
      seasonEpisodes = seasonEps
    )

  private def fetchPgcVideo(
      queryParams: Map[String, String],
      requestedEpId: Option[Long],
      cfg: BilibiliConfig,
      cookies: Map[String, String],
      authed: Boolean
  ): IO[BilibiliVideo] =
    for
      res <- getPlainResult("/pgc/view/web/season", queryParams, cfg, cookies)
      c = res.hcursor
      seasonIdOpt = longOpt(c, "season_id")
      rawEps = arr(c.downField("episodes").focus.getOrElse(Json.arr()))
      pages = rawEps.zipWithIndex.flatMap { (ej, idx) =>
        val ec = ej.hcursor
        val epIdOpt = longOpt(ec, "id")
        val cidOpt = longOpt(ec, "cid").orElse(epIdOpt)
        cidOpt.map { cid =>
          val shortTitle = cleanText(str(ec, "title"))
          val longTitle = cleanText(str(ec, "long_title"))
          val fullTitle =
            if shortTitle.nonEmpty && longTitle.nonEmpty then s"$shortTitle $longTitle"
            else if longTitle.nonEmpty then longTitle
            else if shortTitle.nonEmpty then shortTitle
            else s"EP${idx + 1}"
          val rawDur = long(ec, "duration")
          val durSec = if rawDur >= 100000L then rawDur / 1000L else math.max(0L, rawDur)
          val epUrl = epIdOpt
            .map(id => s"https://www.bilibili.com/bangumi/play/ep$id")
            .orElse(normalizeUrl(opt(ec, "share_url").orElse(opt(ec, "link"))))
            .getOrElse("https://www.bilibili.com")
          BilibiliVideoPage(
            page = idx + 1,
            cid = cid,
            title = fullTitle,
            durationSec = durSec,
            bvid = opt(ec, "bvid"),
            aid = longOpt(ec, "aid"),
            epId = epIdOpt,
            badge = opt(ec, "badge").filter(_.nonEmpty),
            playUrl = epUrl
          )
        }
      }
      selectedPage = requestedEpId
        .flatMap(ep => pages.find(_.epId.contains(ep)))
        .orElse(pages.headOption)
      progCursor = c.downField("user_status").downField("progress")
      lastEpIdOpt = longOpt(progCursor, "last_ep_id").filter(_ > 0L)
      lastTimeSecOpt = longOpt(progCursor, "last_time").filter(_ > 0L)
      matchedProgPage = lastEpIdOpt.flatMap(ep => pages.find(_.epId.contains(ep)))
      stat = c.downField("stat")
      rating = c.downField("rating")
      canonicalUrl = requestedEpId
        .map(ep => s"https://www.bilibili.com/bangumi/play/ep$ep")
        .orElse(seasonIdOpt.map(ss => s"https://www.bilibili.com/bangumi/play/ss$ss"))
        .orElse(selectedPage.map(_.playUrl))
        .getOrElse("https://www.bilibili.com")
      totalDuration = selectedPage.map(_.durationSec).getOrElse(pages.map(_.durationSec).sum)
    yield BilibiliVideo(
      kind = "pgc",
      bvid = selectedPage.flatMap(_.bvid),
      aid = selectedPage.flatMap(_.aid),
      cid = selectedPage.map(_.cid),
      seasonId = seasonIdOpt,
      epId = selectedPage.flatMap(_.epId),
      title = cleanText(str(c, "season_title").nonEmptyOr(str(c, "title"))),
      description = cleanText(str(c, "evaluate")),
      author = opt(c.downField("up_info"), "uname").map(cleanText),
      authorMid = longOpt(c.downField("up_info"), "mid"),
      durationSec = totalDuration,
      views = longOpt(stat, "views").orElse(longOpt(stat, "view")),
      danmaku = longOpt(stat, "danmakus").orElse(longOpt(stat, "danmaku")),
      likes = longOpt(stat, "likes"),
      coins = longOpt(stat, "coins"),
      favorites = longOpt(stat, "favorites"),
      score = rating.get[Double]("score").toOption,
      coverUrl = normalizeUrl(opt(c, "cover")),
      playUrl = canonicalUrl,
      authenticated = authed,
      progressSec = lastTimeSecOpt,
      lastPlayCid = matchedProgPage.map(_.cid),
      lastPlayPage = matchedProgPage.map(_.page),
      pages = pages
    )

  private def requireAuthenticatedCookies(cfg: BilibiliConfig): IO[Map[String, String]] =
    cookieStore.loadCookies(cfg).flatMap { cookies =>
      if BilibiliCookieStore.hasLogin(cookies) then IO.pure(cookies)
      else
        IO.raiseError(
          BilibiliFailure(
            "bilibili_unauthorized",
            s"No logged-in Bilibili SESSDATA cookie found in Chrome instance '${cfg.chromeInstance}'; log in via groot.chrome first"
          )
        )
    }

  private def resolveVideoTarget(
      rawId: String,
      cfg: BilibiliConfig,
      cookies: Map[String, String]
  ): IO[(VideoTarget, Option[Int])] =
    val trimmed = Option(rawId).map(_.trim).getOrElse("")
    parseVideoTargetOpt(trimmed) match
      case Some(t) => IO.pure((t, extractUrlPageOpt(trimmed)))
      case None if isB23ShortUrl(trimmed) =>
        resolveShortLink(trimmed, cfg, cookies).flatMap { redirected =>
          IO.fromOption(parseVideoTargetOpt(redirected).map(t => (t, extractUrlPageOpt(redirected))))(
            BilibiliFailure("invalid_bilibili", s"Could not extract Bilibili video/bangumi ID from short URL '$rawId'")
          )
        }
      case None =>
        IO.raiseError(
          BilibiliFailure(
            "invalid_bilibili",
            s"Invalid Bilibili video identifier '$rawId': expected BV..., av..., ss..., ep..., numeric aid or bilibili.com URL"
          )
        )

  private def resolveShortLink(shortUrl: String, cfg: BilibiliConfig, cookies: Map[String, String]): IO[String] =
    val timeout = Contracts.parseDuration(cfg.timeout)
    IO.defer {
      val uri = Uri.fromString(shortUrl).fold(e => throw BilibiliFailure("invalid_bilibili", e.message), identity)
      val req = Request[IO](
        method = Method.GET,
        uri = uri,
        headers = buildHeaders(cfg, cookies)
      )
      http.run(req).use { resp =>
        val locOpt = normalizeUrl(resp.headers.get(CIString("Location")).map(_.head.value))
        locOpt match
          case Some(loc) => IO.pure(loc)
          case None =>
            IO.raiseError(BilibiliFailure("invalid_bilibili", s"Short link '$shortUrl' did not redirect to a Bilibili video"))
      }
    }.timeoutTo(timeout, IO.raiseError(BilibiliFailure("bilibili_timeout", s"Bilibili short link timed out after $timeout")))

  private def obtainWbiMixinKey(cfg: BilibiliConfig, cookies: Map[String, String], forceRefresh: Boolean): IO[String] =
    for
      now <- clockEpochMs
      existing <- if forceRefresh then IO.pure(None) else wbiRef.get.map(_.filter(_.expiresAtMs > now))
      key <- existing match
        case Some(cached) => IO.pure(cached.mixinKey)
        case None =>
          wbiGate.permit.use { _ =>
            for
              now2 <- clockEpochMs
              recheck <- if forceRefresh then IO.pure(None) else wbiRef.get.map(_.filter(_.expiresAtMs > now2))
              resolved <- recheck match
                case Some(c) => IO.pure(c.mixinKey)
                case None =>
                  for
                    envelope <- sendGetJson("/x/web-interface/nav", Vector.empty, cfg, cookies, allowUnloggedCode = true)
                    wbiCursor = envelope.hcursor.downField("data").downField("wbi_img")
                    imgKey <- IO.fromOption(opt(wbiCursor, "img_url").flatMap(BilibiliWbi.extractKeyFromUrl))(
                      BilibiliFailure("bilibili_upstream", "Missing wbi_img.img_url in Bilibili nav response")
                    )
                    subKey <- IO.fromOption(opt(wbiCursor, "sub_url").flatMap(BilibiliWbi.extractKeyFromUrl))(
                      BilibiliFailure("bilibili_upstream", "Missing wbi_img.sub_url in Bilibili nav response")
                    )
                    mixin = BilibiliWbi.deriveMixinKey(imgKey, subKey)
                    ttlMs = Contracts.parseDuration(cfg.wbiCacheTtl).toMillis
                    _ <- wbiRef.set(Some(CachedWbi(mixin, now2 + ttlMs)))
                  yield mixin
            yield resolved
          }
    yield key

  private def getWbiData(
      path: String,
      params: Map[String, String],
      cfg: BilibiliConfig,
      cookies: Map[String, String]
  ): IO[Json] =
    def attemptOnce(forceRefreshWbi: Boolean): IO[Json] =
      for
        mixin <- obtainWbiMixinKey(cfg, cookies, forceRefreshWbi)
        nowMs <- clockEpochMs
        signedPairs = BilibiliWbi.signQuery(params, mixin, nowMs / 1000L)
        envelope <- sendGetJson(path, signedPairs, cfg, cookies, allowUnloggedCode = false)
      yield envelope.hcursor.downField("data").focus.getOrElse(Json.Null)

    attemptOnce(forceRefreshWbi = false).redeemWith(
      {
        case e: BilibiliFailure if e.code == "bilibili_wbi_stale" =>
          attemptOnce(forceRefreshWbi = true)
        case other => IO.raiseError(other)
      },
      IO.pure
    )

  private def getPlainData(
      path: String,
      params: Map[String, String],
      cfg: BilibiliConfig,
      cookies: Map[String, String]
  ): IO[Json] =
    sendGetJson(path, params.toVector.sortBy(_._1), cfg, cookies, allowUnloggedCode = false)
      .map(_.hcursor.downField("data").focus.getOrElse(Json.Null))

  private def getPlainResult(
      path: String,
      params: Map[String, String],
      cfg: BilibiliConfig,
      cookies: Map[String, String]
  ): IO[Json] =
    sendGetJson(path, params.toVector.sortBy(_._1), cfg, cookies, allowUnloggedCode = false)
      .map { env =>
        val c = env.hcursor
        c.downField("result").focus.filterNot(_.isNull)
          .orElse(c.downField("data").focus.filterNot(_.isNull))
          .getOrElse(Json.Null)
      }

  private def sendGetJson(
      path: String,
      queryPairs: Vector[(String, String)],
      cfg: BilibiliConfig,
      cookies: Map[String, String],
      allowUnloggedCode: Boolean
  ): IO[Json] =
    val timeout = Contracts.parseDuration(cfg.timeout)
    IO.defer {
      val cleanPath = if path.startsWith("/") then path else s"/$path"
      val baseStr = cfg.apiBaseUrl.trim.stripSuffix("/") + cleanPath
      val baseUri = Uri.fromString(baseStr).fold(e => throw BilibiliFailure("invalid_bilibili", e.message), identity)
      val uri =
        if queryPairs.isEmpty then baseUri
        else baseUri.copy(query = Query.fromVector(queryPairs.map((k, v) => k -> Some(v))))
      val req = Request[IO](
        method = Method.GET,
        uri = uri,
        headers = buildHeaders(cfg, cookies)
      )
      http.run(req).use { resp =>
        readDecoded(resp, cfg.maxResponseBytes).flatMap { bytes =>
          val bodyText = new String(bytes, UTF_8)
          if resp.status.code == 412 || resp.status.code == 429 then
            IO.raiseError(BilibiliFailure("bilibili_rate_limited", s"Bilibili rate/risk limit triggered (HTTP ${resp.status.code})"))
          else if resp.status.code >= 400 then
            IO.raiseError(classifyHttpError(resp.status.code, bodyText.trim.take(240)))
          else
            parse(bodyText) match
              case Left(err) =>
                IO.raiseError(BilibiliFailure("bilibili_upstream", s"Invalid JSON from Bilibili: ${err.message}"))
              case Right(json) =>
                val c = json.hcursor
                val apiCode = c.get[Int]("code").getOrElse(0)
                if apiCode == 0 || (allowUnloggedCode && apiCode == -101) then IO.pure(json)
                else
                  val msg = opt(c, "message").orElse(opt(c, "msg")).getOrElse(s"Bilibili code $apiCode")
                  IO.raiseError(classifyApiCode(apiCode, msg))
        }
      }
    }.timeoutTo(timeout, IO.raiseError(BilibiliFailure("bilibili_timeout", s"Bilibili request timed out after $timeout")))
      .adaptError {
        case e: BilibiliFailure => e
        case e =>
          BilibiliFailure("bilibili_upstream", s"Bilibili request failed: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
      }

  private def buildHeaders(cfg: BilibiliConfig, cookies: Map[String, String]): Headers =
    val base = Vector(
      Header.Raw(CIString("Accept"), "application/json, text/plain, */*"),
      Header.Raw(CIString("User-Agent"), cfg.userAgent.trim),
      Header.Raw(CIString("Referer"), "https://www.bilibili.com/"),
      Header.Raw(CIString("Origin"), "https://www.bilibili.com"),
      Header.Raw(CIString("Accept-Encoding"), "gzip, deflate")
    )
    val withCookie = BilibiliCookieStore.formatCookieHeader(cookies) match
      case Some(hdr) => base :+ Header.Raw(CIString("Cookie"), hdr)
      case None      => base
    Headers(withCookie)

object BilibiliService:
  private final case class CachedWbi(mixinKey: String, expiresAtMs: Long)

  private[bilibili] final case class PlaybackPlan(
      selectedPart: BilibiliVideoPage,
      totalPages: Int,
      startSec: Double,
      resumedFromHistory: Boolean,
      queuedUrls: Vector[String]
  )

  private[bilibili] enum VideoTarget:
    case Bvid(value: String)
    case Aid(value: Long)
    case Season(value: Long)
    case Episode(value: Long)

  private val BvidExactRe = "(?i)^(BV[0-9A-Za-z]{10})$".r
  private val AvExactRe = "(?i)^av(\\d{1,20})$".r
  private val DigitsExactRe = "^(\\d{1,20})$".r
  private val SsExactRe = "(?i)^ss(\\d{1,20})$".r
  private val EpExactRe = "(?i)^ep(\\d{1,20})$".r

  private val UrlBvidRe = "(?i)/(BV[0-9A-Za-z]{10})(?:[/?#]|$)".r
  private val UrlAvRe = "(?i)/av(\\d{1,20})(?:[/?#]|$)".r
  private val UrlEpRe = "(?i)/ep(\\d{1,20})(?:[/?#]|$)".r
  private val UrlSsRe = "(?i)/ss(\\d{1,20})(?:[/?#]|$)".r
  private val UrlPageParamRe = "(?:\\?|&)p=(\\d{1,5})(?:[&#]|$)".r

  private val SearchPlayDecisionPrompt =
    "选出最匹配用户搜索词的原版完整正片：优先官方正版剧集或电影（用户未指定第几季时，第一季优先于第二季）；若无官方正版，则选完整正片投稿；绝不选解说剪辑、速看、短片或极短无效视频（若用户未主动搜解说/短片且无完整正片，则选 0）。"

  private val GenreQualifierTokens = Set(
    "美剧", "英剧", "日剧", "韩剧", "泰剧", "国产剧", "电视剧", "网剧", "电影", "番剧",
    "动漫", "动画", "国漫", "日漫", "新番", "纪录片", "综艺", "正片", "全集", "完整版",
    "未删减版", "未删减", "中英字幕", "中字", "国语", "粤语", "超清", "高清", "蓝光",
    "4k", "1080p", "hdr", "imax"
  )

  private val RecapTitleKeywords = Vector(
    "一口气看完", "分钟看完", "影视解说", "电影解说", "解说", "速看", "混剪", "盘点", "弃用片段", "预告", "花絮"
  )

  private val SpamTitleKeywords = Vector(
    "需要自取", "主页自取", "主页领取", "评论区自取", "置顶自取", "无偿分享"
  )

  /** Strips generic genre/quality qualifiers (e.g. '美剧 洛基' -> '洛基') so Bilibili's exact-title PGC search recalls official seasons. */
  private[bilibili] def stripGenreQualifiers(rawQuery: String): String =
    val trimmed = Option(rawQuery).map(_.trim).getOrElse("")
    if trimmed.isEmpty then ""
    else
      val tokens = trimmed.split("[\\s,，/]+").filter(_.nonEmpty)
      val filtered = tokens.filterNot(t => GenreQualifierTokens.contains(t.toLowerCase(Locale.ROOT)))
      val joined =
        if filtered.nonEmpty && !(tokens.length == 1 && filtered.length == 1) then filtered.mkString(" ")
        else
          val candidate = if filtered.nonEmpty then filtered.head else trimmed
          GenreQualifierTokens
            .filter(_.length >= 2)
            .toVector
            .sortBy(-_.length)
            .collectFirst {
              case prefix if candidate.toLowerCase(Locale.ROOT).startsWith(prefix) && candidate.length > prefix.length =>
                candidate.drop(prefix.length).trim
            }
            .getOrElse(if filtered.nonEmpty then filtered.mkString(" ") else trimmed)
      if joined.nonEmpty then joined else trimmed

  private def seasonOrderRank(title: String): Int =
    if title.contains("第一季") || title.contains("第1季") || title.contains("第一部") then 1
    else if title.contains("第二季") || title.contains("第2季") || title.contains("第二部") then 2
    else if title.contains("第三季") || title.contains("第3季") || title.contains("第三部") then 3
    else if title.contains("第四季") || title.contains("第4季") || title.contains("第四部") then 4
    else if title.contains("第五季") || title.contains("第5季") || title.contains("第五部") then 5
    else 50

  private def sortOfficialSeasons(items: Vector[BilibiliSearchItem]): Vector[BilibiliSearchItem] =
    items.zipWithIndex.sortBy { (it, idx) =>
      (seasonOrderRank(it.title), idx)
    }.map(_._1)

  def liveResource(ctx: ServerContext, config: IO[BilibiliConfig]): Resource[IO, BilibiliService] =
    val sway = new SwayService(ctx.home, ctx.config(SwayModule.config))
    for
      mpv <- MpvService.sharedResource(ctx.home, ctx.config(MpvModule.config), ctx.streams)
      decide <- DecideService.resource(
        grootHome = ctx.home,
        config = ctx.config(DecideModule.config),
        httpClient = Some(ctx.http),
        registerGlobal = false
      )
      svc <- resource(
        grootHome = ctx.home,
        config = config,
        httpClient = Some(ctx.http),
        playerBridge = BilibiliPlayerBridge.live(mpv, sway),
        decideBridge = BilibiliDecideBridge.live(decide)
      )
    yield svc

  def resource(
      grootHome: Path = groot.core.config.ApplicationConfig.defaultHome,
      config: IO[BilibiliConfig] = IO.pure(BilibiliConfig()),
      httpClient: Option[java.net.http.HttpClient] = None,
      clockEpochMs: IO[Long] = IO.realTime.map(_.toMillis),
      playerBridge: BilibiliPlayerBridge = BilibiliPlayerBridge.Unavailable,
      decideBridge: BilibiliDecideBridge = BilibiliDecideBridge.Unavailable
  ): Resource[IO, BilibiliService] =
    for
      jdk <- JdkHttp.sharedOrManaged(httpClient)
      wbiRef <- Resource.eval(Ref.of[IO, Option[CachedWbi]](None))
      wbiGate <- Resource.eval(Semaphore[IO](1))
      cookieStore = new BilibiliCookieStore(grootHome)
    yield new BilibiliService(JdkHttp.fromJdkClient(jdk), cookieStore, playerBridge, decideBridge, wbiRef, wbiGate, config, clockEpochMs)

  private[bilibili] def buildCandidateOptions(items: Vector[BilibiliSearchItem]): Vector[DecideOption] =
    val seen = scala.collection.mutable.HashSet.empty[String]
    val out = Vector.newBuilder[DecideOption]
    items.foreach { item =>
      val targetIdOpt =
        item.seasonId
          .filter(_ > 0L)
          .map(ss => s"ss$ss")
          .orElse(item.bvid.map(_.trim).filter(_.nonEmpty))
          .orElse(item.aid.filter(_ > 0L).map(av => s"av$av"))
      targetIdOpt.foreach { tid =>
        if !seen.contains(tid) && seen.size < 18 then
          seen += tid
          val label = item.kind match
            case "media" | "bangumi" =>
              val tagKind = if item.kind == "media" then "官方正版影视" else "官方正版番剧"
              val parts = Vector(
                Some(s"[$tagKind] 《${item.title}》"),
                item.subtitle.map(s => s"类型:$s"),
                item.episodeCount.map(n => s"共${n}集"),
                item.score.map(sc => f"评分:$sc%.1f"),
                item.badge.map(b => s"标签:$b")
              ).flatten
              parts.mkString(" | ")
            case _ =>
              val durSec = item.durationSec.getOrElse(0L)
              val durText = item.durationSec match
                case Some(sec) => s"${sec / 60}分${sec % 60}秒"
                case None      => "未知"
              val ugcTag =
                if (durSec > 0L && durSec < 60L) || SpamTitleKeywords.exists(item.title.contains) then "UP主投稿·极短无效"
                else if RecapTitleKeywords.exists(item.title.contains) then "UP主投稿·解说剪辑"
                else if durSec > 0L && durSec < 600L then "UP主投稿·短片"
                else "UP主投稿视频"
              val parts = Vector(
                Some(s"[$ugcTag] 《${item.title}》"),
                Some(s"时长:$durText"),
                item.views.map(v => s"播放:$v"),
                item.danmaku.map(d => s"弹幕:$d"),
                item.favorites.map(f => s"收藏:$f"),
                item.author.map(a => s"UP主:$a"),
                item.subtitle.map(s => s"分区:$s")
              ).flatten
              parts.mkString(" | ")
          out += DecideOption(id = tid, label = label)
      }
    }
    out.result()

  private[bilibili] def extractUrlPageOpt(raw: String): Option[Int] =
    val t = Option(raw).map(_.trim).getOrElse("")
    if t.startsWith("http://") || t.startsWith("https://") then
      UrlPageParamRe.findFirstMatchIn(t).flatMap(_.group(1).toIntOption).filter(_ >= 1)
    else None

  private[bilibili] def parseVideoTargetOpt(raw: String): Option[VideoTarget] =
    val t = Option(raw).map(_.trim).getOrElse("")
    if t.isEmpty then None
    else
      t match
        case BvidExactRe(bv)               => Some(VideoTarget.Bvid("BV" + bv.drop(2)))
        case AvExactRe(av)                 => av.toLongOption.filter(_ > 0L).map(VideoTarget.Aid.apply)
        case DigitsExactRe(d)              => d.toLongOption.filter(_ > 0L).map(VideoTarget.Aid.apply)
        case SsExactRe(ss)                 => ss.toLongOption.filter(_ > 0L).map(VideoTarget.Season.apply)
        case EpExactRe(ep)                 => ep.toLongOption.filter(_ > 0L).map(VideoTarget.Episode.apply)
        case s if s.startsWith("http://") || s.startsWith("https://") =>
          UrlEpRe
            .findFirstMatchIn(s)
            .flatMap(_.group(1).toLongOption.filter(_ > 0L).map(VideoTarget.Episode.apply))
            .orElse(UrlSsRe.findFirstMatchIn(s).flatMap(_.group(1).toLongOption.filter(_ > 0L).map(VideoTarget.Season.apply)))
            .orElse(UrlBvidRe.findFirstMatchIn(s).map(m => VideoTarget.Bvid("BV" + m.group(1).drop(2))))
            .orElse(UrlAvRe.findFirstMatchIn(s).flatMap(_.group(1).toLongOption.filter(_ > 0L).map(VideoTarget.Aid.apply)))
        case _ => None

  private[bilibili] def buildPlaybackPlan(
      videoInfo: BilibiliVideo,
      target: VideoTarget,
      urlPageOpt: Option[Int],
      opts: BilibiliPlayOptions
  ): Either[BilibiliFailure, PlaybackPlan] =
    val pages =
      if videoInfo.pages.nonEmpty then videoInfo.pages
      else
        Vector(
          BilibiliVideoPage(
            page = 1,
            cid = videoInfo.cid.getOrElse(0L),
            title = videoInfo.title,
            durationSec = videoInfo.durationSec,
            bvid = videoInfo.bvid,
            aid = videoInfo.aid,
            epId = videoInfo.epId,
            playUrl = videoInfo.playUrl
          )
        )

    def unfinishedHistorySec(part: BilibiliVideoPage): Option[Double] =
      videoInfo.progressSec.filter { sec =>
        sec > 0L && (part.durationSec <= 30L || sec < part.durationSec - 15L)
      }.map(_.toDouble)

    val requestedEpPageOpt = target match
      case VideoTarget.Episode(ep) => pages.find(_.epId.contains(ep)).map(_.page)
      case _                       => None

    val explicitPageOpt = opts.page.orElse(urlPageOpt).orElse(requestedEpPageOpt)

    val selectionEither: Either[BilibiliFailure, (BilibiliVideoPage, Double, Boolean)] =
      explicitPageOpt match
        case Some(reqPage) =>
          pages.find(_.page == reqPage).orElse(pages.lift(reqPage - 1)) match
            case None =>
              Left(BilibiliFailure("invalid_bilibili", s"Requested page $reqPage is out of range (1..${pages.size})"))
            case Some(part) =>
              val (sec, resumed) = opts.startSec match
                case Some(s) => (s, false)
                case None if opts.resume && videoInfo.lastPlayPage.contains(part.page) =>
                  unfinishedHistorySec(part).map(s => (s, true)).getOrElse((0.0, false))
                case None => (0.0, false)
              Right((part, sec, resumed))

        case None =>
          opts.startSec match
            case Some(s) =>
              Right((pages.head, s, false))
            case None if opts.resume =>
              val histPageOpt = videoInfo.lastPlayPage.flatMap(lp => pages.find(_.page == lp).orElse(pages.lift(lp - 1)))
              histPageOpt match
                case Some(histPart) =>
                  val prog = videoInfo.progressSec.getOrElse(0L)
                  val alreadyFinished = histPart.durationSec > 30L && prog >= histPart.durationSec - 15L
                  if alreadyFinished then
                    val idx = pages.indexWhere(_.page == histPart.page)
                    if opts.autoNext && idx >= 0 && idx + 1 < pages.size then
                      Right((pages(idx + 1), 0.0, true))
                    else
                      Right((pages.head, 0.0, false))
                  else if prog > 0L then
                    Right((histPart, prog.toDouble, true))
                  else
                    Right((histPart, 0.0, histPart.page > 1))
                case None =>
                  unfinishedHistorySec(pages.head) match
                    case Some(s) => Right((pages.head, s, true))
                    case None    => Right((pages.head, 0.0, false))
            case None =>
              Right((pages.head, 0.0, false))

    selectionEither.map { (selectedPart, effectiveStartSec, resumed) =>
      def directPartUrl(p: BilibiliVideoPage): String =
        if videoInfo.kind == "video" then
          p.bvid
            .map(bv => s"https://www.bilibili.com/video/$bv?p=${p.page}")
            .orElse(p.aid.map(av => s"https://www.bilibili.com/video/av$av?p=${p.page}"))
            .getOrElse(p.playUrl)
        else p.playUrl

      val startIdx = math.max(0, pages.indexWhere(_.page == selectedPart.page))
      val currentVideoUrls =
        if opts.autoNext then pages.drop(startIdx).map(directPartUrl)
        else Vector(directPartUrl(selectedPart))

      val subsequentSeasonUrls =
        if opts.autoNext && opts.includeSeason && videoInfo.seasonEpisodes.nonEmpty then
          val curSeasonIdx = videoInfo.seasonEpisodes.indexWhere(_.current)
          if curSeasonIdx >= 0 then
            videoInfo.seasonEpisodes.drop(curSeasonIdx + 1).flatMap { ep =>
              val count = math.max(1, ep.pageCount)
              (1 to count).toVector.map { pg =>
                ep.bvid
                  .map(bv => s"https://www.bilibili.com/video/$bv?p=$pg")
                  .orElse(ep.aid.map(av => s"https://www.bilibili.com/video/av$av?p=$pg"))
                  .getOrElse(ep.playUrl)
              }
            }
          else Vector.empty
        else Vector.empty

      val queuedUrls = (currentVideoUrls ++ subsequentSeasonUrls).take(256)
      PlaybackPlan(
        selectedPart = selectedPart,
        totalPages = pages.size,
        startSec = effectiveStartSec,
        resumedFromHistory = resumed,
        queuedUrls = queuedUrls
      )
    }

  private def parseUgcSeason(
      seasonCursor: ACursor,
      currentBvid: Option[String],
      currentAid: Option[Long]
  ): (Option[Long], Option[String], Vector[BilibiliSeasonEpisode]) =
    seasonCursor.focus.filterNot(_.isNull) match
      case None => (None, None, Vector.empty)
      case Some(sj) =>
        val sc = sj.hcursor
        val sId = longOpt(sc, "id").filter(_ > 0L)
        val sTitle = opt(sc, "title").map(cleanText).filter(_.nonEmpty)
        val sections = arr(sc.downField("sections").focus.getOrElse(Json.arr()))
        val buf = Vector.newBuilder[BilibiliSeasonEpisode]
        var idx = 0
        sections.foreach { secJson =>
          val secC = secJson.hcursor
          val secTitle = opt(secC, "title").map(cleanText).filter(_.nonEmpty)
          val eps = arr(secC.downField("episodes").focus.getOrElse(Json.arr()))
          eps.foreach { epJson =>
            val ec = epJson.hcursor
            val epBvid = opt(ec, "bvid")
            val epAid = longOpt(ec, "aid").filter(_ > 0L)
            val epCid = longOpt(ec, "cid").getOrElse(0L)
            val epTitle = cleanText(str(ec, "title").nonEmptyOr(str(ec.downField("arc"), "title")))
            if epTitle.nonEmpty && (epBvid.nonEmpty || epAid.nonEmpty) then
              idx += 1
              val epPages = arr(ec.downField("pages").focus.getOrElse(Json.arr()))
              val pageCount = math.max(1, epPages.size)
              val durSec = longOpt(ec.downField("arc"), "duration")
                .orElse(longOpt(ec.downField("page"), "duration"))
                .getOrElse(0L)
              val isCurrent =
                (currentBvid.nonEmpty && epBvid == currentBvid) ||
                  (currentAid.nonEmpty && epAid == currentAid)
              val playUrl = epBvid
                .map(bv => s"https://www.bilibili.com/video/$bv")
                .orElse(epAid.map(av => s"https://www.bilibili.com/video/av$av"))
                .get
              buf += BilibiliSeasonEpisode(
                index = idx,
                sectionTitle = secTitle,
                bvid = epBvid,
                aid = epAid,
                cid = epCid,
                title = epTitle,
                durationSec = math.max(0L, durSec),
                pageCount = pageCount,
                current = isCurrent,
                playUrl = playUrl
              )
          }
        }
        (sId, sTitle, buf.result())

  private def isB23ShortUrl(raw: String): Boolean =
    Uri.fromString(raw).toOption.exists { uri =>
      uri.host.exists(h => h.value.equalsIgnoreCase("b23.tv") || h.value.toLowerCase(Locale.ROOT).endsWith(".b23.tv"))
    }

  private[bilibili] def cleanText(raw: String): String =
    if raw == null || raw.isEmpty then ""
    else
      val stripped = raw.replaceAll("<[^>]+>", "")
      stripped
        .replace("&quot;", "\"")
        .replace("&#34;", "\"")
        .replace("&#39;", "'")
        .replace("&#x27;", "'")
        .replace("&apos;", "'")
        .replace("&lt;", "<")
        .replace("&gt;", ">")
        .replace("&nbsp;", " ")
        .replace("&amp;", "&")
        .trim

  private[bilibili] def parseDurationText(raw: String): Option[Long] =
    val t = Option(raw).map(_.trim).getOrElse("")
    if t.isEmpty then None
    else if t.forall(_.isDigit) then t.toLongOption
    else
      val parts = t.split(':')
      if parts.length == 2 && parts.forall(p => p.nonEmpty && p.forall(_.isDigit)) then
        for
          m <- parts(0).toLongOption
          s <- parts(1).toLongOption
        yield m * 60L + s
      else if parts.length == 3 && parts.forall(p => p.nonEmpty && p.forall(_.isDigit)) then
        for
          h <- parts(0).toLongOption
          m <- parts(1).toLongOption
          s <- parts(2).toLongOption
        yield h * 3600L + m * 60L + s
      else None

  private[bilibili] def parseCountOpt(c: ACursor, key: String): Option[Long] =
    c.get[Long](key).toOption
      .orElse(c.get[Double](key).toOption.map(_.toLong))
      .orElse {
        c.get[String](key).toOption.map(_.trim).filter(_.nonEmpty).flatMap { s =>
          if s.endsWith("万") then s.dropRight(1).trim.toDoubleOption.map(v => (v * 10000.0).toLong)
          else if s.endsWith("亿") then s.dropRight(1).trim.toDoubleOption.map(v => (v * 100000000.0).toLong)
          else s.replace(",", "").toLongOption
        }
      }

  private def normalizeUrl(rawOpt: Option[String]): Option[String] =
    rawOpt.map(_.trim).filter(_.nonEmpty).map { u =>
      if u.startsWith("//") then "https:" + u
      else if u.startsWith("http://www.bilibili.com/") then "https://" + u.drop("http://".length)
      else if u.startsWith("http://i") && u.contains(".hdslb.com/") then "https://" + u.drop("http://".length)
      else u
    }

  private def truncateOpt(rawOpt: Option[String], maxChars: Int): Option[String] =
    rawOpt.map(cleanText).filter(_.nonEmpty).map { s =>
      if s.length <= maxChars then s else s.take(maxChars) + "..."
    }

  private def parseSearchItem(c: HCursor, kind: BilibiliSearchKind): Option[BilibiliSearchItem] =
    kind match
      case BilibiliSearchKind.video =>
        val bvidOpt = opt(c, "bvid")
        val aidOpt = longOpt(c, "aid").orElse(longOpt(c, "id"))
        val title = cleanText(str(c, "title"))
        if title.isEmpty || (bvidOpt.isEmpty && aidOpt.isEmpty) then None
        else
          val playUrl = bvidOpt
            .map(bv => s"https://www.bilibili.com/video/$bv")
            .orElse(aidOpt.map(av => s"https://www.bilibili.com/video/av$av"))
            .orElse(normalizeUrl(opt(c, "arcurl")))
            .get
          val durOpt = opt(c, "duration").flatMap(parseDurationText).orElse(longOpt(c, "duration"))
          Some(
            BilibiliSearchItem(
              kind = "video",
              bvid = bvidOpt,
              aid = aidOpt,
              title = title,
              subtitle = opt(c, "typename").map(cleanText).filter(_.nonEmpty),
              author = opt(c, "author").map(cleanText).filter(_.nonEmpty),
              authorMid = longOpt(c, "mid"),
              durationSec = durOpt,
              views = parseCountOpt(c, "play"),
              danmaku = parseCountOpt(c, "video_review").orElse(parseCountOpt(c, "danmaku")),
              favorites = parseCountOpt(c, "favorites"),
              publishedAt = longOpt(c, "pubdate"),
              tags = opt(c, "tag").map(cleanText).filter(_.nonEmpty),
              description = truncateOpt(opt(c, "description"), 200),
              coverUrl = normalizeUrl(opt(c, "pic")),
              playUrl = playUrl
            )
          )

      case BilibiliSearchKind.bangumi | BilibiliSearchKind.media =>
        val seasonIdOpt = longOpt(c, "season_id")
        val mediaIdOpt = longOpt(c, "media_id")
        val title = cleanText(str(c, "title"))
        if title.isEmpty || (seasonIdOpt.isEmpty && mediaIdOpt.isEmpty) then None
        else
          val playUrl = seasonIdOpt
            .map(ss => s"https://www.bilibili.com/bangumi/play/ss$ss")
            .orElse(normalizeUrl(opt(c, "url")).orElse(normalizeUrl(opt(c, "goto_url"))))
            .getOrElse("https://www.bilibili.com")
          val badges = arr(c.downField("badges").focus.getOrElse(Json.arr()))
            .flatMap(b => opt(b.hcursor, "text"))
          val subParts = Vector(
            opt(c, "season_type_name").map(cleanText),
            opt(c, "org_title").map(cleanText),
            opt(c, "styles").map(cleanText)
          ).flatten.filter(_.nonEmpty)
          Some(
            BilibiliSearchItem(
              kind = kind.toString,
              seasonId = seasonIdOpt,
              mediaId = mediaIdOpt,
              title = title,
              subtitle = Option.when(subParts.nonEmpty)(subParts.distinct.mkString(" · ")),
              episodeCount = c.get[Int]("ep_size").toOption.filter(_ > 0),
              score = c.downField("media_score").get[Double]("score").toOption.filter(_ > 0.0),
              badge = Option.when(badges.nonEmpty)(badges.mkString("/")),
              publishedAt = longOpt(c, "pubtime"),
              description = truncateOpt(opt(c, "desc"), 200),
              coverUrl = normalizeUrl(opt(c, "cover")),
              playUrl = playUrl
            )
          )

  private def parseHistoryItem(c: HCursor): Option[BilibiliHistoryItem] =
    val hc = c.downField("history")
    val biz = str(hc, "business", "archive")
    val title = cleanText(str(c, "title"))
    if title.isEmpty then None
    else
      val bvidOpt = opt(hc, "bvid")
      val oidOpt = longOpt(hc, "oid").filter(_ > 0L)
      val epIdOpt = longOpt(hc, "epid").filter(_ > 0L)
      val cidOpt = longOpt(hc, "cid").filter(_ > 0L)
      val pageOpt = hc.get[Int]("page").toOption.filter(_ > 0)
      val rawProg = long(c, "progress")
      val durSec = math.max(0L, long(c, "duration"))
      val finished = int(c, "is_finish") == 1 || rawProg < 0L
      val normProg = if rawProg < 0L then durSec else rawProg
      val partOpt = opt(c, "show_title")
        .orElse(opt(hc, "part"))
        .map(cleanText)
        .filter(p => p.nonEmpty && p != title)
      val playUrl = epIdOpt
        .map(ep => s"https://www.bilibili.com/bangumi/play/ep$ep")
        .orElse {
          bvidOpt.map { bv =>
            pageOpt match
              case Some(p) if p > 1 => s"https://www.bilibili.com/video/$bv?p=$p"
              case _                => s"https://www.bilibili.com/video/$bv"
          }
        }
        .orElse(normalizeUrl(opt(c, "uri")))
        .orElse(oidOpt.map(av => s"https://www.bilibili.com/video/av$av"))
        .getOrElse("https://www.bilibili.com")

      Some(
        BilibiliHistoryItem(
          business = biz,
          title = title,
          partTitle = partOpt,
          bvid = bvidOpt,
          aid = oidOpt,
          cid = cidOpt,
          epId = epIdOpt,
          page = pageOpt,
          author = opt(c, "author_name").map(cleanText).filter(_.nonEmpty),
          authorMid = longOpt(c, "author_mid").filter(_ > 0L),
          viewedAt = long(c, "view_at"),
          progressSec = normProg,
          durationSec = durSec,
          finished = finished,
          badge = opt(c, "badge").map(cleanText).filter(_.nonEmpty),
          coverUrl = normalizeUrl(opt(c, "cover")),
          playUrl = playUrl
        )
      )

  private def parseRecommendItem(c: HCursor): Option[BilibiliFeedItem] =
    val bvidOpt = opt(c, "bvid")
    val aidOpt = longOpt(c, "id").filter(_ > 0L)
    val title = cleanText(str(c, "title"))
    if title.isEmpty || (bvidOpt.isEmpty && aidOpt.isEmpty && opt(c, "uri").isEmpty) then None
    else
      val owner = c.downField("owner")
      val stat = c.downField("stat")
      val playUrl = bvidOpt
        .map(bv => s"https://www.bilibili.com/video/$bv")
        .orElse(normalizeUrl(opt(c, "uri")))
        .orElse(aidOpt.map(av => s"https://www.bilibili.com/video/av$av"))
        .get
      Some(
        BilibiliFeedItem(
          kind = str(c, "goto", "av") match
            case "av" => "video"
            case g    => g,
          bvid = bvidOpt,
          aid = aidOpt,
          cid = longOpt(c, "cid").filter(_ > 0L),
          title = title,
          author = opt(owner, "name").map(cleanText).filter(_.nonEmpty),
          authorMid = longOpt(owner, "mid").filter(_ > 0L),
          durationSec = longOpt(c, "duration"),
          views = parseCountOpt(stat, "view"),
          danmaku = parseCountOpt(stat, "danmaku"),
          publishedAt = longOpt(c, "pubdate"),
          reason = opt(c.downField("rcmd_reason"), "content").map(cleanText).filter(_.nonEmpty),
          coverUrl = normalizeUrl(opt(c, "pic")),
          playUrl = playUrl
        )
      )

  private def parseFollowingDynamicItem(c: HCursor): Option[BilibiliFeedItem] =
    val modules = c.downField("modules")
    val author = modules.downField("module_author")
    val major = modules.downField("module_dynamic").downField("major")
    val majorType = str(major, "type")
    val authorName = opt(author, "name").map(cleanText).filter(_.nonEmpty)
    val authorMid = longOpt(author, "mid").filter(_ > 0L)
    val pubTs = longOpt(author, "pub_ts")

    majorType match
      case "MAJOR_TYPE_ARCHIVE" =>
        val arc = major.downField("archive")
        val title = cleanText(str(arc, "title"))
        val bvidOpt = opt(arc, "bvid")
        val aidOpt = longOpt(arc, "aid")
        if title.isEmpty || (bvidOpt.isEmpty && aidOpt.isEmpty) then None
        else
          val stat = arc.downField("stat")
          val playUrl = bvidOpt
            .map(bv => s"https://www.bilibili.com/video/$bv")
            .orElse(normalizeUrl(opt(arc, "jump_url")))
            .orElse(aidOpt.map(av => s"https://www.bilibili.com/video/av$av"))
            .get
          Some(
            BilibiliFeedItem(
              kind = "video",
              bvid = bvidOpt,
              aid = aidOpt,
              title = title,
              author = authorName,
              authorMid = authorMid,
              durationSec = opt(arc, "duration_text").flatMap(parseDurationText),
              views = parseCountOpt(stat, "play"),
              danmaku = parseCountOpt(stat, "danmaku"),
              publishedAt = pubTs,
              reason = opt(arc.downField("badge"), "text").map(cleanText).filter(_.nonEmpty),
              coverUrl = normalizeUrl(opt(arc, "cover")),
              playUrl = playUrl
            )
          )

      case "MAJOR_TYPE_PGC" =>
        val pgc = major.downField("pgc")
        val title = cleanText(str(pgc, "title"))
        val epIdOpt = longOpt(pgc, "epid").filter(_ > 0L)
        if title.isEmpty then None
        else
          val stat = pgc.downField("stat")
          val playUrl = epIdOpt
            .map(ep => s"https://www.bilibili.com/bangumi/play/ep$ep")
            .orElse(normalizeUrl(opt(pgc, "jump_url")))
            .getOrElse("https://www.bilibili.com")
          Some(
            BilibiliFeedItem(
              kind = "pgc",
              epId = epIdOpt,
              title = title,
              author = authorName,
              authorMid = authorMid,
              views = parseCountOpt(stat, "play"),
              danmaku = parseCountOpt(stat, "danmaku"),
              publishedAt = pubTs,
              reason = opt(pgc.downField("badge"), "text").map(cleanText).filter(_.nonEmpty),
              coverUrl = normalizeUrl(opt(pgc, "cover")),
              playUrl = playUrl
            )
          )

      case _ => None

  private def parsePopularItem(c: HCursor): Option[BilibiliFeedItem] =
    val bvidOpt = opt(c, "bvid")
    val aidOpt = longOpt(c, "aid")
    val title = cleanText(str(c, "title"))
    if title.isEmpty || (bvidOpt.isEmpty && aidOpt.isEmpty) then None
    else
      val owner = c.downField("owner")
      val stat = c.downField("stat")
      val playUrl = bvidOpt
        .map(bv => s"https://www.bilibili.com/video/$bv")
        .orElse(aidOpt.map(av => s"https://www.bilibili.com/video/av$av"))
        .get
      val reason = opt(c.downField("rcmd_reason"), "content")
        .orElse(opt(c, "rcmd_reason"))
        .map(cleanText)
        .filter(_.nonEmpty)
      Some(
        BilibiliFeedItem(
          kind = "video",
          bvid = bvidOpt,
          aid = aidOpt,
          cid = longOpt(c, "cid").filter(_ > 0L),
          title = title,
          author = opt(owner, "name").map(cleanText).filter(_.nonEmpty),
          authorMid = longOpt(owner, "mid").filter(_ > 0L),
          durationSec = longOpt(c, "duration"),
          views = parseCountOpt(stat, "view"),
          danmaku = parseCountOpt(stat, "danmaku"),
          publishedAt = longOpt(c, "pubdate"),
          reason = reason,
          coverUrl = normalizeUrl(opt(c, "pic")),
          playUrl = playUrl
        )
      )

  private def classifyHttpError(status: Int, msg: String): BilibiliFailure = status match
    case 400       => BilibiliFailure("invalid_bilibili", msg)
    case 401       => BilibiliFailure("bilibili_unauthorized", msg)
    case 403       => BilibiliFailure("bilibili_forbidden", msg)
    case 404       => BilibiliFailure("bilibili_not_found", msg)
    case 412 | 429 => BilibiliFailure("bilibili_rate_limited", msg)
    case s         => BilibiliFailure("bilibili_upstream", s"Bilibili HTTP $s: $msg")

  private def classifyApiCode(code: Int, msg: String): BilibiliFailure = code match
    case -101                => BilibiliFailure("bilibili_unauthorized", s"Bilibili login required ($code): $msg")
    case -400                => BilibiliFailure("invalid_bilibili", msg)
    case -403 if msg.toLowerCase(Locale.ROOT).contains("wbi") =>
      BilibiliFailure("bilibili_wbi_stale", msg)
    case -352 | -412 | -799  => BilibiliFailure("bilibili_rate_limited", s"Bilibili risk/rate limit ($code): $msg")
    case -403                => BilibiliFailure("bilibili_forbidden", msg)
    case -404 | 62002 | 62004 | 62012 => BilibiliFailure("bilibili_not_found", msg)
    case _                   => BilibiliFailure("bilibili_upstream", s"Bilibili API error ($code): $msg")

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
          IO.raiseError(BilibiliFailure("bilibili_limit", s"Bilibili response exceeds ${cap / 1024} KiB limit"))
        else IO.pure(raw)
      }

  extension (s: String)
    private def nonEmptyOr(fallback: => String): String =
      if s != null && s.trim.nonEmpty then s else fallback

  private def clamp(v: Int, min: Int, max: Int): Int = math.max(min, math.min(max, v))
  private def str(c: ACursor, k: String, fallback: String = ""): String =
    c.get[Option[String]](k).toOption.flatten.getOrElse(fallback)
  private def opt(c: ACursor, k: String): Option[String] =
    c.get[Option[String]](k).toOption.flatten.map(_.trim).filter(_.nonEmpty)
  private def int(c: ACursor, k: String, fallback: Int = 0): Int =
    c.get[Int](k)
      .orElse(c.get[Long](k).map(_.toInt))
      .orElse(c.get[String](k).flatMap(s => s.trim.toIntOption.toRight(io.circe.DecodingFailure("int", c.history))))
      .getOrElse(fallback)
  private def long(c: ACursor, k: String): Long =
    longOpt(c, k).getOrElse(0L)
  private def longOpt(c: ACursor, k: String): Option[Long] =
    c.get[Long](k).toOption
      .orElse(c.get[Double](k).toOption.map(_.toLong))
      .orElse(c.get[String](k).toOption.flatMap(_.trim.toLongOption))
  private def bool(c: ACursor, k: String): Boolean =
    c.get[Boolean](k).orElse(c.get[Int](k).map(_ != 0)).getOrElse(false)
  private def arr(j: Json): Vector[Json] = j.asArray.getOrElse(Vector.empty)
