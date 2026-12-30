package groot.mgtv

import framework.model.JsonModel
import framework.validation.*

enum MgtvVideoQuality derives JsonModel:
  case sd, hd, qhd, fhd

  def rank: Int = this match
    case MgtvVideoQuality.sd  => 1 // 标清 480P (def=1)
    case MgtvVideoQuality.hd  => 2 // 高清 576P (def=2)
    case MgtvVideoQuality.qhd => 3 // 超清 720P (def=3)
    case MgtvVideoQuality.fhd => 4 // 蓝光 1080P (def=4)

enum MgtvChannel derives JsonModel:
  case variety, drama, movie, anime, documentary

  def channelId: Int = this match
    case MgtvChannel.variety     => 1
    case MgtvChannel.drama       => 2
    case MgtvChannel.movie       => 3
    case MgtvChannel.anime       => 50
    case MgtvChannel.documentary => 51

enum MgtvFeedSort derives JsonModel:
  case hot, newest

  def sortCode: String = this match
    case MgtvFeedSort.hot    => "c2"
    case MgtvFeedSort.newest => "c1"

final case class MgtvConfig(
    @httpUrl pcwebHost: String = "https://pcweb.api.mgtv.com",
    @httpUrl searchHost: String = "https://mobileso.bz.mgtv.com",
    @httpUrl nucHost: String = "https://nuc.api.mgtv.com",
    @httpUrl piankuHost: String = "https://pianku.api.mgtv.com",
    @httpUrl historyHost: String = "https://playhistory.bz.mgtv.com",
    defaultQuality: MgtvVideoQuality = MgtvVideoQuality.fhd,
    @nonBlank userAgent: String =
      "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/135.0.0.0 Safari/537.36",
    @duration timeout: String = "20s",
    @range(65536, 16777216) maxResponseBytes: Int = 4 * 1024 * 1024
) derives JsonModel, Validator

final case class MgtvFailure(code: String, message: String) extends RuntimeException(message)

// --- Persisted KV State (mgtv:state) ---

private[mgtv] final case class StoredMgtvCredentials(
    uuid: String,
    ticket: String,
    cookies: Map[String, String] = Map.empty,
    nickname: Option[String] = None,
    avatarUrl: Option[String] = None,
    isVip: Boolean = false,
    updatedAt: Option[String] = None
) derives JsonModel

private[mgtv] final case class StoredMgtvState(
    deviceId: String,
    credentials: Option[StoredMgtvCredentials] = None,
    updatedAt: Option[String] = None
) derives JsonModel

// --- Public API Models ---

final case class MgtvWhoami(
    authenticated: Boolean,
    deviceId: String,
    userId: Option[String] = None,
    nickname: Option[String] = None,
    isVip: Boolean = false,
    avatarUrl: Option[String] = None,
    updatedAt: Option[String] = None,
    warning: Option[String] = None
) derives JsonModel

final case class MgtvLogoutResult(
    loggedOut: Boolean,
    deviceId: String
) derives JsonModel

final case class MgtvSearchItem(
    kind: String,
    cid: Option[String] = None,
    vid: Option[String] = None,
    title: String,
    subtitle: Option[String] = None,
    year: Option[String] = None,
    category: Option[String] = None,
    episodeCount: Option[Int] = None,
    updateInfo: Option[String] = None,
    vipBadge: Option[String] = None,
    score: Option[String] = None,
    description: Option[String] = None,
    coverUrl: Option[String] = None,
    playUrl: String
) derives JsonModel

final case class MgtvSearchResult(
    keyword: String,
    page: Int,
    totalHits: Int,
    items: Vector[MgtvSearchItem]
) derives JsonModel

final case class MgtvEpisode(
    index: Int,
    vid: String,
    cid: Option[String] = None,
    episodeNumber: Option[String] = None,
    title: String,
    subtitle: Option[String] = None,
    durationSec: Long,
    vipRequired: Boolean = false,
    isIntact: Boolean = true,
    publishedAt: Option[String] = None,
    playUrl: String
) derives JsonModel

final case class MgtvVideo(
    cid: Option[String] = None,
    vid: String,
    title: String,
    videoTitle: String,
    category: Option[String] = None,
    description: String = "",
    updateInfo: Option[String] = None,
    durationSec: Long = 0L,
    vipRequired: Boolean = false,
    coverUrl: Option[String] = None,
    playUrl: String,
    authenticated: Boolean,
    requestedVid: Option[String] = None,
    progressSec: Option[Long] = None,
    lastPlayVid: Option[String] = None,
    lastPlayIndex: Option[Int] = None,
    episodes: Vector[MgtvEpisode] = Vector.empty
) derives JsonModel

final case class MgtvHistoryItem(
    vid: String,
    cid: Option[String] = None,
    title: String,
    watchSec: Long,
    durationSec: Long,
    finished: Boolean,
    nextVid: Option[String] = None,
    viewedAt: Long,
    playUrl: String
) derives JsonModel

final case class MgtvHistoryPage(
    items: Vector[MgtvHistoryItem]
) derives JsonModel

final case class MgtvFeedItem(
    cid: Option[String] = None,
    vid: Option[String] = None,
    title: String,
    subtitle: Option[String] = None,
    updateInfo: Option[String] = None,
    vipBadge: Option[String] = None,
    coverUrl: Option[String] = None,
    playUrl: String
) derives JsonModel

final case class MgtvFeedPage(
    channel: MgtvChannel,
    sort: MgtvFeedSort,
    page: Int,
    hasMore: Boolean,
    items: Vector[MgtvFeedItem]
) derives JsonModel

final case class MgtvSubtitleTrack(
    lang: String,
    name: String,
    url: String
) derives JsonModel

final case class MgtvResolvedStream(
    vid: String,
    cid: Option[String] = None,
    title: String,
    durationSec: Long,
    url: String,
    quality: MgtvVideoQuality,
    qualityLabel: String,
    bitrateKbps: Int,
    codec: String,
    vipRequired: Boolean,
    subtitles: Vector[MgtvSubtitleTrack] = Vector.empty
) derives JsonModel

final case class MgtvStreamResult(
    requestedCount: Int,
    resolvedCount: Int,
    referer: String,
    streams: Vector[MgtvResolvedStream],
    skippedIds: Vector[String] = Vector.empty
) derives JsonModel
