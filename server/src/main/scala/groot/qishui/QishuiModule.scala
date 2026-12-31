package groot.qishui

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.{CommandsScope, PlainText, SSE}
import framework.rpcDsl.*
import groot.{Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.kv.KvService
import java.net.http.HttpClient

object QishuiModule extends GrootModule[(KvService, GrootHome, HttpClient), QishuiService], Configured["qishui", QishuiConfig]:
  override def service(in: (KvService, GrootHome, HttpClient)): ConfigRegistry ?=> Resource[IO, QishuiService] =
    val (kv, home, http) = in
    QishuiService.resource(kv = kv, grootHome = home.path, config = currentConfig, httpClient = Some(http))

  override def routes(service: QishuiService): CommandsScope ?=> Unit = commands("qishui") {
    description("Search Qishui Music (汽水音乐) via Car OpenSDK protocol, log in via Douyin QR code, browse recommendations/playlists/recent tracks, and resolve up to 24-bit Lossless FLAC stream URLs and AES-128 CENC decryption keys")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Qishui ID or parameter") }
    val unauthorized = response.json[ErrorBody](401) { description("Not logged in to Qishui Music or Car ticket expired") }
    val forbidden = response.json[ErrorBody](403) { description("Qishui authorization refused or VIP permission required") }
    val missing = response.json[ErrorBody](404) { description("Qishui track, playlist or stream not found") }
    val unprocessable = response.json[ErrorBody](422) { description("Selected track has no playable audio stream") }
    val large = response.json[ErrorBody](413) { description("Qishui upstream response exceeds configured maxResponseBytes") }
    val rateLimited = response.json[ErrorBody](429) { description("Qishui upstream rate limit triggered") }
    val upstream = response.json[ErrorBody](502) { description("Qishui upstream API failed") }
    val unavailable = response.json[ErrorBody](503) { description("Qishui service unavailable") }
    val timedOut = response.json[ErrorBody](504) { description("Qishui upstream request or QR scan timed out") }

    recover { case e: QishuiFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_qishui"      => invalid(b)
        case "qishui_unauthorized" => unauthorized(b)
        case "qishui_forbidden"    => forbidden(b)
        case "qishui_not_found"    => missing(b)
        case "qishui_not_playable" => unprocessable(b)
        case "qishui_limit"        => large(b)
        case "qishui_rate_limited" => rateLimited(b)
        case "qishui_unavailable"  => unavailable(b)
        case "qishui_timeout"      => timedOut(b)
        case _                     => upstream(b)
    }

    command[SSE[PlainText]]("login") {
      exposeOn(cli)
      description("Log in to Qishui Music Car protocol via Douyin QR code scan in terminal and persist ticket-guard credentials to KV (qishui:state)")
      handle { service.login }
    }

    command[QishuiLogoutResult]("logout") {
      exposeOn(cli)
      description("Clear persisted Qishui Music Car credentials from KV (qishui:state)")
      handle { service.logout }
    }

    command[QishuiWhoami]("whoami") {
      description("Inspect Qishui Music Car login status, user profile, VIP state, device ID and ticket expiry")
      handle { service.whoami }
    }

    command[QishuiSearchResult]("search") {
      description("Search Qishui Music songs or playlists via Car OpenSDK protocol")
      val keyword = param[String]("keyword", "Search keyword (song title, artist or playlist)") {
        minLength(1)
        maxLength(128)
      }
      val kind = param[QishuiSearchKind]("kind", "Search target type: track or playlist") {
        default(QishuiSearchKind.track)
      }
      val limit = param[Int]("limit", "Maximum items to return") { default(15); minimum(1); maximum(50) }
      val offset = param[Int]("offset", "0-based pagination offset") { default(0); minimum(0); maximum(500) }
      handle { service.search(keyword.value, kind.value, limit.value, offset.value) }
    }

    command[QishuiTrackDetail]("track") {
      description("Inspect full song metadata, available audio qualities, VIP status and LRC lyrics by track ID or share URL")
      val id = param[String]("id", "Numeric Qishui track ID or share URL") { minLength(5); maxLength(512) }
      val includeLyrics = param[Boolean]("includeLyrics", "Include parsed standard LRC lyrics when available") {
        default(true)
      }
      handle { service.track(id.value, includeLyrics.value) }
    }

    command[Vector[QishuiFeedMode]]("modes") {
      description("List Qishui Music scene radio modes (e.g. 专注模式, 摸鱼, 驾车, 通勤必听, 深夜 EMO, 助眠模式) and their sceneId values")
      handle { service.modes }
    }

    command[QishuiFeedResult]("feed") {
      description("Fetch Qishui Music personalized or scene-mode algorithmic recommendation songs")
      val sceneId = param[Option[Int]]("sceneId", "Optional scene radio mode ID from qishui.modes (omit for default personalized FM)")
      val limit = param[Int]("limit", "Number of recommended tracks to fetch") { default(15); minimum(1); maximum(30) }
      val reset = param[Boolean]("reset", "Reset feed session counter as a cold-start request") { default(false) }
      handle { service.feed(sceneId.value, limit.value, reset.value) }
    }

    command[QishuiUserPlaylistsResult]("playlists") {
      description("List the logged-in user's created and collected Qishui playlists (marks '我的喜欢' with isLikedPlaylist=true)")
      handle { service.playlists }
    }

    command[QishuiPlaylistDetailResult]("playlist") {
      description("Inspect tracks inside a Qishui playlist by numeric ID, share URL, or 'liked' ('我的喜欢')")
      val id = param[String]("id", "Numeric playlist ID, Qishui playlist share URL, or 'liked'") {
        minLength(3)
        maxLength(512)
      }
      val ownerId = param[Option[String]]("ownerId", "Optional playlist owner user ID")
      val limit = param[Int]("limit", "Maximum tracks to return") { default(30); minimum(1); maximum(100) }
      val offset = param[Int]("offset", "0-based track offset") { default(0); minimum(0); maximum(5000) }
      handle { service.playlist(id.value, ownerId.value, limit.value, offset.value) }
    }

    command[QishuiRecentResult]("recent") {
      description("List the logged-in user's recently played Qishui songs")
      val limit = param[Int]("limit", "Maximum recent tracks to return") { default(20); minimum(1); maximum(100) }
      val offset = param[Int]("offset", "0-based offset") { default(0); minimum(0); maximum(2000) }
      handle { service.recent(limit.value, offset.value) }
    }

    command[QishuiLikeResult]("like") {
      description("Add a song to or remove a song from Qishui '我的喜欢' (requires login)")
      val id = param[String]("id", "Numeric track ID or Qishui track URL") { minLength(5); maxLength(512) }
      val liked = param[Boolean]("liked", "true to like/collect, false to unlike") { default(true) }
      handle { service.like(id.value, liked.value) }
    }

    command[QishuiStreamResult]("stream") {
      description("Resolve 1..50 Qishui track IDs or share URLs into playable stream URLs and decoded 32-hex AES-128 CENC decryption keys (up to 24-bit Lossless FLAC when logged in)")
      val ids = param[List[String]]("ids", "1..50 Qishui track IDs or share URLs") {
        constraint("Must contain 1..50 non-blank track IDs or URLs")(xs => xs.nonEmpty && xs.size <= 50 && xs.forall(s => s != null && s.trim.nonEmpty))
      }
      val quality = param[Option[QishuiAudioQuality]]("quality", "Preferred audio quality ceiling: standard, high, lossless or hires (defaults to qishui.defaultQuality)")
      handle { service.stream(ids.value, quality.value) }
    }
  }
