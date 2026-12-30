package groot.bilibili

import framework.model.JsonModel
import framework.validation.*

final case class BilibiliConfig(
    @httpUrl apiBaseUrl: String = "https://api.bilibili.com",
    @contract[String](
      s => s.matches("^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$"),
      "must be a valid Chrome instance name (1-64 alphanumeric, '.', '_' or '-')"
    )
    chromeInstance: String = "bilibili",
    @contract[String](
      s => !s.contains('\u0000') && (s.isEmpty || s.trim.nonEmpty),
      "must not be blank or contain NUL"
    )
    cookiesDbPath: String = "",
    @nonBlank userAgent: String =
      "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Safari/537.36",
    @duration timeout: String = "20s",
    @duration wbiCacheTtl: String = "6h",
    @range(4096, 33554432) maxResponseBytes: Int = 4 * 1024 * 1024
) derives JsonModel, Validator

final case class BilibiliFailure(code: String, message: String) extends RuntimeException(message)

enum BilibiliSearchKind derives JsonModel:
  case video, bangumi, media

enum BilibiliSearchOrder derives JsonModel:
  case totalrank, click, pubdate, dm, stow

enum BilibiliHistoryType derives JsonModel:
  case all, archive, pgc, live

enum BilibiliFeedSource derives JsonModel:
  case recommend, following, popular

final case class BilibiliSearchItem(
    kind: String,
    bvid: Option[String] = None,
    aid: Option[Long] = None,
    seasonId: Option[Long] = None,
    mediaId: Option[Long] = None,
    title: String,
    subtitle: Option[String] = None,
    author: Option[String] = None,
    authorMid: Option[Long] = None,
    durationSec: Option[Long] = None,
    episodeCount: Option[Int] = None,
    views: Option[Long] = None,
    danmaku: Option[Long] = None,
    favorites: Option[Long] = None,
    score: Option[Double] = None,
    badge: Option[String] = None,
    publishedAt: Option[Long] = None,
    tags: Option[String] = None,
    description: Option[String] = None,
    coverUrl: Option[String] = None,
    playUrl: String
) derives JsonModel

final case class BilibiliSearchResult(
    keyword: String,
    kind: BilibiliSearchKind,
    order: BilibiliSearchOrder,
    page: Int,
    totalResults: Int,
    authenticated: Boolean,
    items: Vector[BilibiliSearchItem]
) derives JsonModel

final case class BilibiliVideoPage(
    page: Int,
    cid: Long,
    title: String,
    durationSec: Long,
    bvid: Option[String] = None,
    aid: Option[Long] = None,
    epId: Option[Long] = None,
    badge: Option[String] = None,
    playUrl: String
) derives JsonModel

final case class BilibiliSeasonEpisode(
    index: Int,
    sectionTitle: Option[String] = None,
    bvid: Option[String] = None,
    aid: Option[Long] = None,
    cid: Long,
    title: String,
    durationSec: Long,
    pageCount: Int = 1,
    current: Boolean = false,
    playUrl: String
) derives JsonModel

final case class BilibiliVideo(
    kind: String,
    bvid: Option[String] = None,
    aid: Option[Long] = None,
    cid: Option[Long] = None,
    seasonId: Option[Long] = None,
    epId: Option[Long] = None,
    ugcSeasonId: Option[Long] = None,
    ugcSeasonTitle: Option[String] = None,
    title: String,
    description: String = "",
    author: Option[String] = None,
    authorMid: Option[Long] = None,
    durationSec: Long = 0L,
    publishedAt: Option[Long] = None,
    views: Option[Long] = None,
    danmaku: Option[Long] = None,
    likes: Option[Long] = None,
    coins: Option[Long] = None,
    favorites: Option[Long] = None,
    score: Option[Double] = None,
    badge: Option[String] = None,
    coverUrl: Option[String] = None,
    playUrl: String,
    authenticated: Boolean,
    progressSec: Option[Long] = None,
    lastPlayCid: Option[Long] = None,
    lastPlayPage: Option[Int] = None,
    pages: Vector[BilibiliVideoPage] = Vector.empty,
    seasonEpisodes: Vector[BilibiliSeasonEpisode] = Vector.empty
) derives JsonModel

final case class BilibiliPlayOptions(
    id: Option[String] = None,
    query: Option[String] = None,
    model: Option[String] = None,
    page: Option[Int] = None,
    startSec: Option[Double] = None,
    resume: Boolean = true,
    autoNext: Boolean = true,
    includeSeason: Boolean = true,
    mpvName: String = "main",
    video: Boolean = true,
    volume: Option[Int] = None,
    speed: Option[Double] = None,
    present: Boolean = true
)

final case class BilibiliPlayResult(
    kind: String,
    title: String,
    partTitle: String,
    bvid: Option[String] = None,
    aid: Option[Long] = None,
    seasonId: Option[Long] = None,
    epId: Option[Long] = None,
    ugcSeasonId: Option[Long] = None,
    ugcSeasonTitle: Option[String] = None,
    selectedPage: Int,
    totalPages: Int,
    resumedFromHistory: Boolean,
    startSec: Double,
    currentUrl: String,
    queuedCount: Int,
    mpvName: String,
    windowClass: Option[String] = None,
    presented: Boolean,
    presentedConIds: Vector[Long] = Vector.empty,
    matchedQuery: Option[String] = None,
    matchedConfidence: Option[Double] = None,
    decisionModel: Option[String] = None
) derives JsonModel

final case class BilibiliHistoryCursor(
    max: Long,
    viewAt: Long,
    business: String
) derives JsonModel

final case class BilibiliHistoryItem(
    business: String,
    title: String,
    partTitle: Option[String] = None,
    bvid: Option[String] = None,
    aid: Option[Long] = None,
    cid: Option[Long] = None,
    epId: Option[Long] = None,
    page: Option[Int] = None,
    author: Option[String] = None,
    authorMid: Option[Long] = None,
    viewedAt: Long,
    progressSec: Long,
    durationSec: Long,
    finished: Boolean,
    badge: Option[String] = None,
    coverUrl: Option[String] = None,
    playUrl: String
) derives JsonModel

final case class BilibiliHistoryPage(
    items: Vector[BilibiliHistoryItem],
    nextCursor: Option[BilibiliHistoryCursor] = None
) derives JsonModel

final case class BilibiliFeedItem(
    kind: String,
    bvid: Option[String] = None,
    aid: Option[Long] = None,
    cid: Option[Long] = None,
    epId: Option[Long] = None,
    title: String,
    author: Option[String] = None,
    authorMid: Option[Long] = None,
    durationSec: Option[Long] = None,
    views: Option[Long] = None,
    danmaku: Option[Long] = None,
    publishedAt: Option[Long] = None,
    reason: Option[String] = None,
    coverUrl: Option[String] = None,
    playUrl: String
) derives JsonModel

final case class BilibiliFeedPage(
    source: BilibiliFeedSource,
    page: Int,
    authenticated: Boolean,
    hasMore: Boolean,
    nextOffset: Option[String] = None,
    items: Vector[BilibiliFeedItem]
) derives JsonModel
