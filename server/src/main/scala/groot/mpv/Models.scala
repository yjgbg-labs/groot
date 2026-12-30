package groot.mpv

import framework.model.JsonModel
import framework.validation.*
import io.circe.Json

object MpvValidation:
  val NamePattern = "^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$"

  def windowClassFor(name: String): String = s"groot-mpv-$name"

  enum SeekSpec:
    case Relative(deltaSec: Double)
    case Absolute(targetSec: Double)

  enum VolumeSpec:
    case Relative(delta: Double)
    case Absolute(volume: Double)

  def parseHmsSeconds(raw: String): Option[Double] =
    val text = Option(raw).map(_.trim).getOrElse("")
    if text.isEmpty then None
    else
      val parts = text.split(":")
      parts.length match
        case 1 =>
          text.toDoubleOption.filter(d => d.isFinite && d >= 0.0)
        case 2 =>
          for
            m <- parts(0).toIntOption.filter(_ >= 0)
            s <- parts(1).toDoubleOption.filter(d => d.isFinite && d >= 0.0 && d < 60.0)
          yield m * 60.0 + s
        case 3 =>
          for
            h <- parts(0).toIntOption.filter(_ >= 0)
            m <- parts(1).toIntOption.filter(v => v >= 0 && v < 60)
            s <- parts(2).toDoubleOption.filter(d => d.isFinite && d >= 0.0 && d < 60.0)
          yield h * 3600.0 + m * 60.0 + s
        case _ => None

  def parseSeek(raw: String): Either[String, SeekSpec] =
    val text = Option(raw).map(_.trim).getOrElse("")
    if text.isEmpty then Left("seek must not be blank")
    else if text.startsWith("+") || text.startsWith("-") then
      val sign = if text.charAt(0) == '-' then -1.0 else 1.0
      parseHmsSeconds(text.substring(1)) match
        case Some(sec) => Right(SeekSpec.Relative(sign * sec))
        case None      => Left(s"Invalid relative seek '$text'; expected +seconds/-seconds or +MM:SS/-MM:SS")
    else
      parseHmsSeconds(text) match
        case Some(sec) => Right(SeekSpec.Absolute(sec))
        case None      => Left(s"Invalid seek '$text'; expected seconds, MM:SS, HH:MM:SS, or signed +/- offset")

  def parseVolume(raw: String, maxVolume: Double = 150.0): Either[String, VolumeSpec] =
    val text = Option(raw).map(_.trim).getOrElse("")
    if text.isEmpty then Left("volume must not be blank")
    else if text.startsWith("+") || text.startsWith("-") then
      text.toDoubleOption.filter(d => d.isFinite && math.abs(d) <= maxVolume) match
        case Some(delta) => Right(VolumeSpec.Relative(delta))
        case None        => Left(s"Invalid relative volume '$text'; expected signed delta within +/-${maxVolume.toInt}")
    else
      text.toDoubleOption.filter(v => v.isFinite && v >= 0.0 && v <= maxVolume) match
        case Some(vol) => Right(VolumeSpec.Absolute(vol))
        case None      => Left(s"Invalid volume '$text'; expected 0..${maxVolume.toInt} or signed +/- delta")

final case class MpvConfig(
    @nonBlank binary: String = "/usr/bin/mpv",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    swaySocketPath: String = "",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    waylandDisplay: String = "",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    x11Display: String = "",
    @range(0, 150) defaultVolume: Int = 85,
    @range(1, 128) maxInstances: Int = 16,
    @range(8, 2000) maxLogLines: Int = 128,
    @duration ipcTimeout: String = "5s",
    @duration stopTimeout: String = "3s"
) derives JsonModel, Validator

final case class MpvFailure(code: String, message: String) extends RuntimeException(message)

enum MpvLoopMode derives JsonModel:
  case none, track, playlist

enum MpvPlaylistStep derives JsonModel:
  case next, previous

final case class MpvPlayItem(
    @nonBlank url: String,
    @nonBlank title: Option[String] = None,
    @pattern("^[0-9A-Fa-f]{32}$") decryptionKey: Option[String] = None,
    ytdl: Option[Boolean] = None,
    @contract[Map[String, String]](
      m =>
        m.size <= 16 && m.forall { (k, v) =>
          k != null && v != null &&
          Contracts.nonBlank(k) &&
          !k.exists(c => c == '=' || c == '\r' || c == '\n') &&
          !v.exists(c => c == '\r' || c == '\n' || c == '\u0000')
        },
      "options must contain at most 16 valid mpv per-file option entries"
    )
    options: Map[String, String] = Map.empty
) derives JsonModel, Validator

@contract[MpvPlayRequest](
  r => (r.urls.size + r.items.size) >= 1 && (r.urls.size + r.items.size) <= 256,
  "Provide 1..256 total media entries across urls and items"
)
final case class MpvPlayRequest(
    @pattern("^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$")
    name: String = "main",
    @contract[Vector[String]](
      v => v.size <= 256 && v.forall(u => u != null && Contracts.nonBlank(u)),
      "urls must contain non-blank media URLs or file paths without NUL"
    )
    urls: Vector[String] = Vector.empty,
    items: Vector[MpvPlayItem] = Vector.empty,
    append: Boolean = false,
    video: Boolean = true,
    ytdl: Boolean = true,
    @nonBlank title: Option[String] = None,
    @contract[Option[Double]](_.forall(d => d.isFinite && d >= 0.0), "startSec must be >= 0")
    startSec: Option[Double] = None,
    @range(0, 150) volume: Option[Int] = None,
    muted: Option[Boolean] = None,
    @contract[Option[Double]](_.forall(s => s.isFinite && s >= 0.25 && s <= 4.0), "speed must be in 0.25..4.0")
    speed: Option[Double] = None,
    loop: Option[MpvLoopMode] = None,
    @nonBlank userAgent: Option[String] = None,
    @contract[Map[String, String]](
      m =>
        m.size <= 64 && m.forall { (k, v) =>
          k != null && v != null &&
          Contracts.nonBlank(k) &&
          !k.exists(c => c == ':' || c == '\r' || c == '\n') &&
          !v.exists(c => c == '\r' || c == '\n' || c == '\u0000')
        },
      "headers must contain at most 64 valid HTTP header names and single-line values"
    )
    headers: Map[String, String] = Map.empty,
    @nonBlank subFile: Option[String] = None,
    @range(0, 30000) waitWindowMs: Int = 5000
) derives JsonModel, Validator

final case class MpvControlOptions(
    name: String = "main",
    paused: Option[Boolean] = None,
    muted: Option[Boolean] = None,
    volume: Option[String] = None,
    speed: Option[Double] = None,
    seek: Option[String] = None,
    loop: Option[MpvLoopMode] = None,
    playlistStep: Option[MpvPlaylistStep] = None,
    audioTrack: Option[Int] = None,
    subTrack: Option[Int] = None,
    osdText: Option[String] = None,
    osdDurationMs: Int = 2500
):
  def isEmpty: Boolean =
    paused.isEmpty &&
      muted.isEmpty &&
      volume.isEmpty &&
      speed.isEmpty &&
      seek.isEmpty &&
      loop.isEmpty &&
      playlistStep.isEmpty &&
      audioTrack.isEmpty &&
      subTrack.isEmpty &&
      osdText.isEmpty

final case class MpvTrack(
    id: Int,
    trackType: String,
    title: Option[String],
    lang: Option[String],
    codec: Option[String],
    selected: Boolean
) derives JsonModel

final case class MpvPlaylistItem(
    index: Int,
    filename: String,
    title: Option[String],
    current: Boolean,
    playing: Boolean
) derives JsonModel

final case class MpvInstanceStatus(
    name: String,
    windowClass: Option[String],
    video: Boolean,
    state: String,
    pid: Option[Long],
    conId: Option[Long],
    title: Option[String],
    path: Option[String],
    positionSec: Double,
    durationSec: Double,
    paused: Boolean,
    volume: Double,
    muted: Boolean,
    speed: Double,
    loop: MpvLoopMode,
    playlistPos: Int,
    playlistCount: Int,
    startedAt: String,
    tracks: Option[Vector[MpvTrack]] = None,
    playlist: Option[Vector[MpvPlaylistItem]] = None,
    recentLogs: Option[Vector[String]] = None
) derives JsonModel

final case class MpvIpcRequest(
    @contract[Vector[Json]](v => v.nonEmpty && v.size <= 64, "command must contain 1..64 JSON arguments")
    command: Vector[Json]
) derives JsonModel, Validator

final case class MpvIpcResult(
    name: String,
    error: String,
    data: Json
) derives JsonModel

private[groot] enum MpvInstanceEvent:
  case PropertyChanged(instance: String, property: String, value: Json)
  case FileLoaded(instance: String)
  case EndFile(instance: String, reason: String, fileError: Option[String])
  case Exited(instance: String, exitCode: Int)
