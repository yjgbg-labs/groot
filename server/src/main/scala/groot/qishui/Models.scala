package groot.qishui

import framework.model.JsonModel
import framework.validation.*
import groot.mpv.{MpvLoopMode, MpvValidation}

enum QishuiAudioQuality derives JsonModel:
  case standard, high, lossless, hires

  def rank: Int = this match
    case QishuiAudioQuality.standard => 0
    case QishuiAudioQuality.high     => 1
    case QishuiAudioQuality.lossless => 2
    case QishuiAudioQuality.hires    => 3

enum QishuiSearchKind derives JsonModel:
  case track, playlist

final case class QishuiConfig(
    @httpUrl openQishuiHost: String = "https://open.qishui.com",
    @httpUrl openDouyinHost: String = "https://open.douyin.com",
    @httpUrl openClientHost: String = "https://open-client.douyin.com",
    @httpUrl lunaHost: String = "https://beta-luna.douyin.com",
    defaultQuality: QishuiAudioQuality = QishuiAudioQuality.lossless,
    @pattern(MpvValidation.NamePattern)
    defaultMpvName: String = "music",
    @duration timeout: String = "20s",
    @range(65536, 16777216) maxResponseBytes: Int = 4 * 1024 * 1024
) derives JsonModel, Validator

final case class QishuiFailure(code: String, message: String) extends RuntimeException(message)

// --- Persisted KV State (qishui:state) ---

private[qishui] final case class StoredQishuiCredentials(
    ticket: String,
    guardKeyPem: String,
    guardCert: String,
    guardTsSign: String,
    accessCode: String,
    openId: String,
    expiresAtEpochMs: Long,
    userId: String,
    nickname: Option[String] = None,
    avatarUrl: Option[String] = None,
    isVip: Boolean = false,
    updatedAt: Option[String] = None
) derives JsonModel

private[qishui] final case class StoredQishuiState(
    deviceId: String,
    credentials: Option[StoredQishuiCredentials] = None,
    updatedAt: Option[String] = None
) derives JsonModel

// --- Public API Models ---

final case class QishuiWhoami(
    authenticated: Boolean,
    deviceId: String,
    userId: Option[String] = None,
    nickname: Option[String] = None,
    isVip: Boolean = false,
    avatarUrl: Option[String] = None,
    expiresAt: Option[String] = None,
    updatedAt: Option[String] = None,
    warning: Option[String] = None
) derives JsonModel

final case class QishuiLogoutResult(
    loggedOut: Boolean,
    deviceId: String
) derives JsonModel

final case class QishuiArtist(
    id: String,
    name: String
) derives JsonModel

final case class QishuiTrackItem(
    id: String,
    name: String,
    artist: String,
    artists: Vector[QishuiArtist],
    album: Option[String] = None,
    albumId: Option[String] = None,
    durationSec: Double,
    coverUrl: Option[String] = None,
    vipRequired: Boolean = false,
    qualities: Vector[String] = Vector.empty,
    playedAt: Option[Long] = None
) derives JsonModel

final case class QishuiPlaylistItem(
    id: String,
    title: String,
    trackCount: Int,
    ownerId: Option[String] = None,
    description: Option[String] = None,
    coverUrl: Option[String] = None,
    isOwned: Option[Boolean] = None,
    isLikedPlaylist: Boolean = false
) derives JsonModel

final case class QishuiSearchResult(
    keyword: String,
    kind: QishuiSearchKind,
    offset: Int,
    nextOffset: Int,
    hasMore: Boolean,
    tracks: Vector[QishuiTrackItem] = Vector.empty,
    playlists: Vector[QishuiPlaylistItem] = Vector.empty
) derives JsonModel

final case class QishuiTrackDetail(
    id: String,
    name: String,
    artist: String,
    artists: Vector[QishuiArtist],
    album: Option[String] = None,
    albumId: Option[String] = None,
    durationSec: Double,
    coverUrl: Option[String] = None,
    vipRequired: Boolean = false,
    qualities: Vector[String] = Vector.empty,
    lyricLrc: Option[String] = None
) derives JsonModel

final case class QishuiFeedMode(
    id: Int,
    name: String,
    group: Option[String] = None
) derives JsonModel

final case class QishuiFeedResult(
    sceneId: Option[Int] = None,
    hasMore: Boolean,
    tracks: Vector[QishuiTrackItem]
) derives JsonModel

final case class QishuiUserPlaylistsResult(
    total: Int,
    likedPlaylistId: Option[String] = None,
    playlists: Vector[QishuiPlaylistItem]
) derives JsonModel

final case class QishuiPlaylistDetailResult(
    playlist: Option[QishuiPlaylistItem] = None,
    offset: Int,
    nextOffset: Int,
    hasMore: Boolean,
    tracks: Vector[QishuiTrackItem]
) derives JsonModel

final case class QishuiRecentResult(
    offset: Int,
    nextOffset: Int,
    hasMore: Boolean,
    tracks: Vector[QishuiTrackItem]
) derives JsonModel

final case class QishuiLikeResult(
    id: String,
    liked: Boolean
) derives JsonModel

final case class QishuiPlayOptions(
    id: Option[String] = None,
    playlistId: Option[String] = None,
    query: Option[String] = None,
    feed: Boolean = false,
    sceneId: Option[Int] = None,
    model: Option[String] = None,
    quality: Option[QishuiAudioQuality] = None,
    count: Int = 15,
    append: Boolean = false,
    mpvName: Option[String] = None,
    video: Boolean = false,
    volume: Option[Int] = None,
    loop: Option[MpvLoopMode] = None
)

final case class QishuiQueuedTrack(
    id: String,
    name: String,
    artist: String,
    quality: String,
    bitrateKbps: Int,
    codec: String,
    encrypted: Boolean,
    previewOnly: Boolean
) derives JsonModel

final case class QishuiPlayResult(
    source: String,
    mpvName: String,
    video: Boolean,
    append: Boolean,
    queuedCount: Int,
    nowPlaying: QishuiQueuedTrack,
    tracks: Vector[QishuiQueuedTrack],
    matchedQuery: Option[String] = None,
    matchedConfidence: Option[Double] = None,
    decisionModel: Option[String] = None
) derives JsonModel
