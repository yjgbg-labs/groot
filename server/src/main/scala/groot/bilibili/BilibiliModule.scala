package groot.bilibili

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import groot.mpv.MpvValidation

object BilibiliModule extends GrootModule[BilibiliService, BilibiliConfig]("bilibili", BilibiliConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, BilibiliConfig]): Resource[IO, BilibiliService] =
    BilibiliService.liveResource(ctx, cfg.get)

  override def routes(service: BilibiliService): CommandsScope ?=> Unit = commands("bilibili") {
    description("Search Bilibili videos/anime/movies, inspect multi-part/anthology metadata, read watch history/feeds, and play with automatic multi-part/season queueing and history resume")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Bilibili identifier, page number or playback parameter") }
    val unauthorized = response.json[ErrorBody](401) { description("Missing or expired Bilibili login cookies") }
    val forbidden = response.json[ErrorBody](403) { description("Access denied by Bilibili upstream") }
    val missing = response.json[ErrorBody](404) { description("Bilibili video or season not found") }
    val large = response.json[ErrorBody](413) { description("Upstream Bilibili response exceeds size limit") }
    val rateLimited = response.json[ErrorBody](429) { description("Bilibili rate or risk-control limit triggered") }
    val upstream = response.json[ErrorBody](502) { description("Bilibili upstream API or mpv playback failed") }
    val unavailable = response.json[ErrorBody](503) { description("Local mpv or Sway display session unavailable") }
    val timedOut = response.json[ErrorBody](504) { description("Bilibili upstream or playback request timed out") }

    recover { case e: BilibiliFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_bilibili"      => invalid(b)
        case "bilibili_unauthorized" => unauthorized(b)
        case "bilibili_forbidden"    => forbidden(b)
        case "bilibili_not_found"    => missing(b)
        case "bilibili_limit"        => large(b)
        case "bilibili_rate_limited" => rateLimited(b)
        case "bilibili_unavailable"  => unavailable(b)
        case "bilibili_timeout"      => timedOut(b)
        case _                       => upstream(b)
    }

    command[BilibiliSearchResult]("search") {
      description("Search Bilibili videos, anime/bangumi or movies/TV with WBI signing and return bvid/seasonId and playUrl")
      val keyword = param[String]("keyword", "Search keyword") { minLength(1); maxLength(128) }
      val kind = param[BilibiliSearchKind]("kind", "Search category: video (UGC uploads), bangumi (anime/series) or media (movies/documentaries/TV)") {
        default(BilibiliSearchKind.video)
      }
      val order = param[BilibiliSearchOrder]("order", "Sort order when kind=video: totalrank, click, pubdate, dm or stow") {
        default(BilibiliSearchOrder.totalrank)
      }
      val page = param[Int]("page", "1-based result page number") { default(1); minimum(1); maximum(50) }
      val limit = param[Int]("limit", "Maximum items to return") { default(15); minimum(1); maximum(50) }
      handle { service.search(keyword.value, kind.value, order.value, page.value, limit.value) }
    }

    command[BilibiliVideo]("video") {
      description("Inspect full metadata, multi-part/episode list, UP-owner anthology (ugc_season) episodes, and account watch progress for a Bilibili video (BV.../av...) or bangumi/movie (ss.../ep...) or URL")
      val id = param[String]("id", "BV ID (e.g. BV1x2S7zBEfq), av ID, numeric aid, ss/ep ID or bilibili.com URL") {
        minLength(2)
        maxLength(512)
      }
      handle { service.video(id.value) }
    }

    command[BilibiliPlayResult]("play") {
      description("Play a Bilibili video, multi-part series, UP-owner anthology or bangumi/movie on groot.mpv either by explicit id (BV.../ss.../ep.../URL) OR one-click search query (judged by groot.decide)")
      val id = param[Option[String]]("id", "BV ID, av ID, numeric aid, ss/ep ID, bilibili.com URL (with optional ?p=N) or b23.tv short link (mutually exclusive with query)") {
        constraint("Must be 2..512 non-blank characters")(_.forall(s => s.trim.length >= 2 && s.trim.length <= 512))
      }
      val query = param[Option[String]]("query", "One-click search keyword: concurrently recalls media/bangumi/video candidates and uses groot.decide to pick and play the best match (mutually exclusive with id)") {
        constraint("Must be 1..128 non-blank characters")(_.forall(s => s.trim.nonEmpty && s.trim.length <= 128))
      }
      val model = param[Option[String]]("model", "Optional decision model override when query is used (e.g. Qwen3-4B-Q4_K_M.gguf)") {
        constraint("Must not be blank")(_.forall(_.trim.nonEmpty))
      }
      val page = param[Option[Int]]("page", "Optional 1-based part/episode number to start from; overrides URL ?p=N and saved watch history") {
        constraint("Must be >= 1")(_.forall(_ >= 1))
      }
      val startSec = param[Option[Double]]("startSec", "Optional start timestamp in seconds; overrides saved watch history") {
        constraint("Must be >= 0")(_.forall(s => s.isFinite && s >= 0.0))
      }
      val resume = param[Boolean]("resume", "Automatically resume from saved Bilibili watch-history part and timestamp when page/startSec are omitted") {
        default(true)
      }
      val autoNext = param[Boolean]("autoNext", "Automatically queue subsequent parts/episodes into mpv playlist for continuous playback") {
        default(true)
      }
      val includeSeason = param[Boolean]("includeSeason", "When autoNext=true and the video belongs to an UP-owner anthology (ugc_season), also queue subsequent anthology episodes") {
        default(true)
      }
      val mpvName = param[String]("mpvName", "Target groot.mpv instance name ('cast' is reserved for mobile casting)") {
        default("main")
        pattern(MpvValidation.NamePattern)
      }
      val video = param[Boolean]("video", "Enable video window output (false runs headless background audio)") {
        default(true)
      }
      val volume = param[Option[Int]]("volume", "Optional initial mpv volume (0..150)") {
        constraint("Must be between 0 and 150")(_.forall(v => v >= 0 && v <= 150))
      }
      val speed = param[Option[Double]]("speed", "Optional playback speed multiplier (0.25..4.0)") {
        constraint("Must be between 0.25 and 4.0")(_.forall(s => s.isFinite && s >= 0.25 && s <= 4.0))
      }
      val present = param[Boolean]("present", "Automatically present groot-mpv-<mpvName> fullscreen onto Sway stage when video=true") {
        default(true)
      }
      handle {
        service.play(
          BilibiliPlayOptions(
            id = id.value,
            query = query.value,
            model = model.value,
            page = page.value,
            startSec = startSec.value,
            resume = resume.value,
            autoNext = autoNext.value,
            includeSeason = includeSeason.value,
            mpvName = mpvName.value,
            video = video.value,
            volume = volume.value,
            speed = speed.value,
            present = present.value
          )
        )
      }
    }

    command[BilibiliHistoryPage]("history") {
      description("List recent Bilibili watch history with resume progress in seconds and playUrl (requires logged-in bilibili Chrome profile cookies)")
      val limit = param[Int]("limit", "Number of history entries to return") { default(20); minimum(1); maximum(50) }
      val business = param[BilibiliHistoryType]("business", "Filter by content type: all, archive (videos), pgc (bangumi/movies) or live") {
        default(BilibiliHistoryType.all)
      }
      val max = param[Option[Long]]("max", "Pagination cursor max from previous nextCursor.max")
      val viewAt = param[Option[Long]]("viewAt", "Pagination cursor timestamp from previous nextCursor.viewAt")
      val cursorBusiness = param[Option[String]]("cursorBusiness", "Pagination cursor business type from previous nextCursor.business")
      handle { service.history(limit.value, business.value, max.value, viewAt.value, cursorBusiness.value) }
    }

    command[BilibiliFeedPage]("feed") {
      description("Read personalized home recommendations (recommend), subscribed UP-owner video updates (following), or site-wide trending videos (popular)")
      val source = param[BilibiliFeedSource]("source", "Feed source: recommend, following or popular") {
        default(BilibiliFeedSource.recommend)
      }
      val limit = param[Int]("limit", "Maximum items to return") { default(15); minimum(1); maximum(30) }
      val page = param[Int]("page", "1-based page or refresh index") { default(1); minimum(1); maximum(50) }
      val offset = param[Option[String]]("offset", "Dynamic cursor nextOffset from previous following feed call")
      handle { service.feed(source.value, limit.value, page.value, offset.value) }
    }
  }
