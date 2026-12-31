package groot.mpv

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import groot.{BlockingStreamPool, Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry

object MpvModule extends GrootModule[(GrootHome, BlockingStreamPool), MpvService], Configured["mpv", MpvConfig]:
  override def service(in: (GrootHome, BlockingStreamPool)): ConfigRegistry ?=> Resource[IO, MpvService] =
    val (home, streams) = in
    MpvService.resource(home.path, currentConfig, streams = streams)

  override def routes(service: MpvService): CommandsScope ?=> Unit = commands("mpv") {
    description("Play local or streaming audio/video via named Wayland/headless mpv instances (windowClass = groot-mpv-<name>) controlled over Unix JSON IPC")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid mpv instance name, media items list, seek/volume syntax or control option") }
    val missing = response.json[ErrorBody](404) { description("Named mpv instance not found") }
    val conflict = response.json[ErrorBody](409) { description("Active mpv instance limit reached") }
    val upstream = response.json[ErrorBody](502) { description("mpv process crashed on startup or returned an IPC error") }
    val unavailable = response.json[ErrorBody](503) { description("mpv executable or graphical display unavailable") }
    val timedOut = response.json[ErrorBody](504) { description("mpv Unix JSON IPC request timed out") }

    recover { case e: MpvFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_mpv"     => invalid(b)
        case "mpv_not_found"   => missing(b)
        case "mpv_conflict"    => conflict(b)
        case "mpv_unavailable" => unavailable(b)
        case "mpv_timeout"     => timedOut(b)
        case _                 => upstream(b)
    }

    def nameParam(desc: String)(using CommandsScope): Input[String] =
      param[String]("name", desc) {
        default("main")
        pattern(MpvValidation.NamePattern)
      }

    command[MpvInstanceStatus]("play") {
      description("Start or reuse a named mpv instance to play 1..256 media items (each with url, ytdl toggle, and optional per-track title, AES-128 CENC decryptionKey and per-file options; video=true lands in Sway backstage as groot-mpv-<name>, video=false runs headless audio)")
      val req = body[MpvPlayRequest]("Instance name, media items (1..256), append mode, video/headless toggle, headers/userAgent, initial seek/volume/speed/loop and window wait") {
        logSkip()
      }
      handle { service.play(req.value) }
    }

    command[MpvInstanceStatus]("control") {
      description("Combinable property and playback controls for a running mpv instance; supply any combination of paused, muted, volume, speed, seek, loop, playlistStep, audioTrack, subTrack or osdText")
      val name = nameParam("Target mpv instance name")
      val paused = param[Option[Boolean]]("paused", "Set pause state explicitly: true pauses, false resumes")
      val muted = param[Option[Boolean]]("muted", "Set audio mute state explicitly: true mutes, false unmutes")
      val volume = param[Option[String]]("volume", "Absolute volume '0'..'150' (e.g. '80') or signed relative delta (e.g. '+10', '-15')") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val speed = param[Option[Double]]("speed", "Playback speed multiplier (0.25..4.0)") {
        constraint("Must be in 0.25..4.0")(_.forall(s => s.isFinite && s >= 0.25 && s <= 4.0))
      }
      val seek = param[Option[String]]("seek", "Signed relative offset (e.g. '-15', '+30', '-01:00') or absolute position ('0', '90', '01:30', '01:02:03')") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val loop = param[Option[MpvLoopMode]]("loop", "Loop mode: none, track or playlist")
      val playlistStep = param[Option[MpvPlaylistStep]]("playlistStep", "Advance or rewind playlist item: next or previous")
      val audioTrack = param[Option[Int]]("audioTrack", "Audio track ID (1..N, or 0 to disable audio)") {
        constraint("Must be >= 0")(_.forall(_ >= 0))
      }
      val subTrack = param[Option[Int]]("subTrack", "Subtitle track ID (1..N, or 0 to hide subtitles)") {
        constraint("Must be >= 0")(_.forall(_ >= 0))
      }
      val osdText = param[Option[String]]("osdText", "Optional OSD message banner to display on the video surface") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val osdDurationMs = param[Int]("osdDurationMs", "OSD banner display duration in milliseconds") {
        default(2500); minimum(100); maximum(60000)
      }
      handle {
        service.control(
          MpvControlOptions(
            name = name.value,
            paused = paused.value,
            muted = muted.value,
            volume = volume.value,
            speed = speed.value,
            seek = seek.value,
            loop = loop.value,
            playlistStep = playlistStep.value,
            audioTrack = audioTrack.value,
            subTrack = subTrack.value,
            osdText = osdText.value,
            osdDurationMs = osdDurationMs.value
          )
        )
      }
    }

    command[MpvInstanceStatus]("status") {
      description("Inspect live playback state, position/duration, volume, speed and optional track/playlist details of a running mpv instance")
      val name = nameParam("Target mpv instance name")
      val includeTracks = param[Boolean]("includeTracks", "Query audio/video/subtitle track list via IPC") { default(false) }
      val includePlaylist = param[Boolean]("includePlaylist", "Query active playlist items via IPC") { default(false) }
      val includeLogs = param[Boolean]("includeLogs", "Include ring-buffered mpv stdout/stderr lines") { default(false) }
      handle { service.status(name.value, includeTracks.value, includePlaylist.value, includeLogs.value) }
    }

    command[Vector[MpvInstanceStatus]]("list") {
      description("List all currently running managed mpv instances")
      val includeLogs = param[Boolean]("includeLogs", "Include ring-buffered stdout/stderr lines for each instance") { default(false) }
      handle { service.list(includeLogs.value) }
    }

    command[MpvInstanceStatus]("stop") {
      description("Quit and clean up a running mpv instance")
      val name = nameParam("Target mpv instance name")
      val force = param[Boolean]("force", "Kill immediately without sending IPC quit first") { default(false) }
      handle { service.stop(name.value, force.value) }
    }

    command[MpvIpcResult]("ipc") {
      description("Send a raw mpv JSON IPC command array (e.g. ['get_property', 'video-params']) as an escape hatch")
      val name = nameParam("Target mpv instance name")
      val req = body[MpvIpcRequest]("Raw mpv JSON IPC command array")
      handle { service.ipc(name.value, req.value) }
    }
  }
