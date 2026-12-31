package groot.mgtv

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.{CommandsScope, PlainText, SSE}
import framework.rpcDsl.*
import groot.{Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.kv.KvService
import java.net.http.HttpClient

object MgtvModule extends GrootModule[(KvService, GrootHome, HttpClient), MgtvService], Configured["mgtv", MgtvConfig]:
  override def service(in: (KvService, GrootHome, HttpClient)): ConfigRegistry ?=> Resource[IO, MgtvService] =
    val (kv, home, http) = in
    MgtvService.resource(kv = kv, grootHome = home.path, config = currentConfig, httpClient = Some(http))

  override def routes(service: MgtvService): CommandsScope ?=> Unit = commands("mgtv") {
    description("Search Mango TV (芒果TV) shows/dramas/movies, log in via terminal QR code, inspect full season episodes and cloud watch history, browse channel feeds, and resolve direct HLS m3u8 streams up to 1080P")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Mango TV identifier or query parameter") }
    val unauthorized = response.json[ErrorBody](401) { description("Not logged in to Mango TV or session expired") }
    val forbidden = response.json[ErrorBody](403) { description("Mango TV VIP membership required, authorization refused, or regional restriction") }
    val missing = response.json[ErrorBody](404) { description("Mango TV video or collection not found") }
    val large = response.json[ErrorBody](413) { description("Mango TV upstream response exceeds configured maxResponseBytes") }
    val unprocessable = response.json[ErrorBody](422) { description("Selected Mango TV video has no playable HLS stream") }
    val rateLimited = response.json[ErrorBody](429) { description("Mango TV upstream rate limit triggered") }
    val upstream = response.json[ErrorBody](502) { description("Mango TV upstream API failed") }
    val unavailable = response.json[ErrorBody](503) { description("Mango TV service unavailable") }
    val timedOut = response.json[ErrorBody](504) { description("Mango TV upstream request or QR scan timed out") }

    recover { case e: MgtvFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_mgtv"      => invalid(b)
        case "mgtv_unauthorized" => unauthorized(b)
        case "mgtv_forbidden" | "mgtv_vip_required" => forbidden(b)
        case "mgtv_not_found"    => missing(b)
        case "mgtv_limit"        => large(b)
        case "mgtv_not_playable" => unprocessable(b)
        case "mgtv_rate_limited" => rateLimited(b)
        case "mgtv_unavailable"  => unavailable(b)
        case "mgtv_timeout"      => timedOut(b)
        case _                   => upstream(b)
    }

    command[SSE[PlainText]]("login") {
      exposeOn(cli)
      description("Log in to Mango TV via terminal QR code scan with the Mango TV mobile App and persist session credentials to KV (mgtv:state)")
      handle { service.login }
    }

    command[MgtvLogoutResult]("logout") {
      exposeOn(cli)
      description("Clear persisted Mango TV login credentials from KV (mgtv:state)")
      handle { service.logout }
    }

    command[MgtvWhoami]("whoami") {
      description("Inspect Mango TV login status, user profile, VIP state and device ID")
      handle { service.whoami }
    }

    command[MgtvSearchResult]("search") {
      description("Search Mango TV first-party variety shows, dramas, movies and videos via signed pc/search/v2 protocol")
      val keyword = param[String]("keyword", "Search keyword (show, drama, movie or episode title)") {
        minLength(1)
        maxLength(128)
      }
      val page = param[Int]("page", "1-based result page number") { default(1); minimum(1); maximum(50) }
      val limit = param[Int]("limit", "Maximum items to return") { default(15); minimum(1); maximum(50) }
      handle { service.search(keyword.value, page.value, limit.value) }
    }

    command[MgtvVideo]("video") {
      description("Inspect Mango TV show/movie metadata, full-season positive episode list, and logged-in cloud watch-history resume progress")
      val id = param[String]("id", "Episode vid, 'cid:<collectionId>', episode URL (/b/<cid>/<vid>.html) or collection URL (/h/<cid>.html)") {
        minLength(3)
        maxLength(512)
      }
      val includeExtras = param[Boolean]("includeExtras", "Include short preview trailers and non-intact extras in episodes list") {
        default(false)
      }
      handle { service.video(id.value, includeExtras.value) }
    }

    command[MgtvHistoryPage]("history") {
      description("List logged-in Mango TV cloud watch history with resume progress in seconds and next episode vid")
      val limit = param[Int]("limit", "Maximum history entries to return") { default(20); minimum(1); maximum(50) }
      val unfinishedOnly = param[Boolean]("unfinishedOnly", "Filter out already finished episodes") { default(false) }
      handle { service.history(limit.value, unfinishedOnly.value) }
    }

    command[MgtvFeedPage]("feed") {
      description("Browse Mango TV channel catalog and trending shows by channel (variety, drama, movie, anime, documentary)")
      val channel = param[MgtvChannel]("channel", "Target channel: variety (综艺), drama (电视剧), movie (电影), anime (动漫) or documentary (纪录片)") {
        default(MgtvChannel.variety)
      }
      val sort = param[MgtvFeedSort]("sort", "Sort order: hot (最热) or newest (最新)") {
        default(MgtvFeedSort.hot)
      }
      val page = param[Int]("page", "1-based page number") { default(1); minimum(1); maximum(50) }
      val limit = param[Int]("limit", "Maximum items to return") { default(20); minimum(1); maximum(50) }
      handle { service.feed(channel.value, sort.value, page.value, limit.value) }
    }

    command[MgtvStreamResult]("stream") {
      description("Resolve 1..20 Mango TV video IDs or URLs via domestic pcweb gateway into direct HLS m3u8 stream URLs (up to 1080P when logged in with VIP) and optional SRT subtitles")
      val ids = param[List[String]]("ids", "1..20 Mango TV video IDs, cid:<id>, or mgtv.com URLs") {
        constraint("Must contain 1..20 non-blank Mango TV IDs or URLs")(xs =>
          xs.nonEmpty && xs.size <= 20 && xs.forall(s => s != null && s.trim.nonEmpty)
        )
      }
      val quality = param[Option[MgtvVideoQuality]]("quality", "Preferred video quality ceiling: sd (480P), hd (576P), qhd (720P) or fhd (1080P, defaults to mgtv.defaultQuality)")
      handle { service.stream(ids.value, quality.value) }
    }
  }
