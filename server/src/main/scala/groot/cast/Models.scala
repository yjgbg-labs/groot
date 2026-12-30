package groot.cast

import framework.model.JsonModel
import framework.validation.*
import groot.mpv.MpvPlaylistStep

final case class CastConfig(
    enabled: Boolean = true,
    @nonBlank deviceName: String = "Groot投屏",
    @range(0, 65535) httpPort: Int = 9960,
    @range(0, 65535) ssdpPort: Int = 1900,
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    bindHost: String = "0.0.0.0",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    advertiseIp: String = "",
    @pattern("^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$")
    mpvInstance: String = "cast",
    @range(0, 100) defaultVolume: Int = 85,
    autoPresent: Boolean = true,
    autoFreezeGamescope: Boolean = true,
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    adbTarget: String = "xiaomitv",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    adbHdmiCommand: String =
      "dumpsys activity activities | grep -q 'com.xiaomi.mitv.tvplayer.ExternalSourceActivity' || am start -a com.xiaomi.mitv.tvplayer.EXTSRC_PLAY -n com.xiaomi.mitv.tvplayer/com.xiaomi.mitv.tvplayer.ExternalSourceActivity --ei input 23",
    @duration eofGraceTimeout: String = "5s"
) derives JsonModel, Validator

final case class CastFailure(code: String, message: String) extends RuntimeException(message)

private[cast] final case class StoredCastReceiver(
    enabled: Option[Boolean] = None,
    deviceName: Option[String] = None
) derives JsonModel

final case class CastStatus(
    enabled: Boolean,
    online: Boolean,
    ssdpOnline: Boolean,
    deviceName: String,
    ip: String,
    port: Int,
    uuid: String,
    active: Boolean,
    phase: String,
    protocol: Option[String],
    sourceApp: Option[String],
    title: Option[String],
    url: Option[String],
    hasNextUri: Boolean,
    positionSec: Double,
    durationSec: Double,
    volume: Int,
    muted: Boolean,
    speed: Double,
    mpvInstance: String,
    windowClass: String,
    error: Option[String] = None
) derives JsonModel

final case class CastControlOptions(
    paused: Option[Boolean] = None,
    muted: Option[Boolean] = None,
    volume: Option[String] = None,
    speed: Option[Double] = None,
    seek: Option[String] = None,
    playlistStep: Option[MpvPlaylistStep] = None,
    osdText: Option[String] = None,
    osdDurationMs: Int = 2500
):
  def isEmpty: Boolean =
    paused.isEmpty &&
      muted.isEmpty &&
      volume.isEmpty &&
      speed.isEmpty &&
      seek.isEmpty &&
      playlistStep.isEmpty &&
      osdText.isEmpty

  def requiresActiveSession: Boolean =
    paused.isDefined ||
      speed.isDefined ||
      seek.isDefined ||
      playlistStep.isDefined ||
      osdText.isDefined
