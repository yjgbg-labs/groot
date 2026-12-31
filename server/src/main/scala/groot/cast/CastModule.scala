package groot.cast

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.validation.Contracts
import groot.{Configured, GrootModule}
import groot.adb.AdbService
import groot.core.config.ConfigRegistry
import groot.core.kv.KvService
import groot.gamescope.GamescopeService
import groot.mpv.{MpvPlaylistStep, MpvService}
import groot.sway.SwayService

object CastModule
    extends GrootModule[(KvService, MpvService, SwayService, AdbService, GamescopeService), CastService],
      Configured["cast", CastConfig]:
  override def service(
      in: (KvService, MpvService, SwayService, AdbService, GamescopeService)
  ): ConfigRegistry ?=> Resource[IO, CastService] =
    val (kv, mpv, sway, adb, gamescope) = in
    CastService.resource(kv, mpv, sway, adb, gamescope, currentConfig)

  override def routes(service: CastService): CommandsScope ?=> Unit = commands("cast") {
    description("Always-on UPnP/DLNA and Bilibili NirvanaControl (NVA/1.0) mobile casting receiver that drives groot.mpv ('groot-mpv-cast') and auto-stages on Sway")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid cast control parameter or receiver deviceName") }
    val conflict = response.json[ErrorBody](409) { description("No active casting session to control") }
    val upstream = response.json[ErrorBody](502) { description("Cast stream playback failed") }

    recover { case e: CastFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_cast"  => invalid(b)
        case "cast_inactive" => conflict(b)
        case _               => upstream(b)
    }

    command[CastStatus]("status") {
      description("Inspect mobile cast receiver discovery state (SSDP/HTTP/UUID) and active cast playback session telemetry")
      handle { service.status }
    }

    command[CastStatus]("control") {
      description("Control an active cast session and sync updated playback/volume state back to the mobile phone via GENA and Bilibili NVA push frames")
      val paused = param[Option[Boolean]]("paused", "Set pause state explicitly: true pauses, false resumes")
      val muted = param[Option[Boolean]]("muted", "Set audio mute state explicitly: true mutes, false unmutes")
      val volume = param[Option[String]]("volume", "Absolute volume '0'..'100' (e.g. '80') or signed relative delta (e.g. '+10', '-15')") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val speed = param[Option[Double]]("speed", "Playback speed multiplier (0.25..4.0)") {
        constraint("Must be in 0.25..4.0")(_.forall(s => s.isFinite && s >= 0.25 && s <= 4.0))
      }
      val seek = param[Option[String]]("seek", "Signed relative offset (e.g. '-15', '+30') or absolute position ('0', '90', '01:30', '01:02:03')") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val playlistStep = param[Option[MpvPlaylistStep]]("playlistStep", "Switch to phone-queued next episode ('next') or restart current item ('previous')")
      val osdText = param[Option[String]]("osdText", "Optional OSD banner to show on the cast video surface") {
        constraint("Must not be blank or contain NUL")(_.forall(Contracts.nonBlank))
      }
      val osdDurationMs = param[Int]("osdDurationMs", "OSD banner display duration in milliseconds") {
        default(2500); minimum(100); maximum(60000)
      }
      handle {
        service.control(
          CastControlOptions(
            paused = paused.value,
            muted = muted.value,
            volume = volume.value,
            speed = speed.value,
            seek = seek.value,
            playlistStep = playlistStep.value,
            osdText = osdText.value,
            osdDurationMs = osdDurationMs.value
          )
        )
      }
    }

    command[CastStatus]("stop") {
      description("Stop the active mobile cast session, push exit state to the phone app, quit groot-mpv-cast and dismiss stage")
      handle { service.stop }
    }

    command[CastStatus]("receiver") {
      description("Dynamically enable/disable the cast receiver (sending ssdp:byebye/ssdp:alive) or rename the advertised TV device name, persisted in KV 'cast:receiver'")
      val enabled = param[Option[Boolean]]("enabled", "Enable (true) or disable (false) SSDP/DLNA/NVA discovery and HTTP listener")
      val deviceName = param[Option[String]]("deviceName", "Friendly TV name shown in phone casting lists (1..64 chars)") {
        constraint("Must be 1..64 printable characters")(_.forall(n => Contracts.nonBlank(n) && n.trim.length <= 64 && !n.exists(_.isControl)))
      }
      handle { service.receiver(enabled.value, deviceName.value) }
    }
  }
