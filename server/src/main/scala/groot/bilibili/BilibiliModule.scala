package groot.bilibili

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry
import java.net.http.HttpClient

object BilibiliModule extends GrootModule[(GrootHome, HttpClient), BilibiliService], Configured["bilibili", BilibiliConfig]:
  override def service(in: (GrootHome, HttpClient)): ConfigRegistry ?=> Resource[IO, BilibiliService] =
    val (home, http) = in
    BilibiliService.resource(grootHome = home.path, config = currentConfig, httpClient = Some(http))

  override def routes(service: BilibiliService): CommandsScope ?=> Unit = commands("bilibili") {
    description("Search Bilibili videos/anime/movies, inspect multi-part/anthology metadata and account watch progress, and read watch history and feeds")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Bilibili identifier, page number or query parameter") }
    val unauthorized = response.json[ErrorBody](401) { description("Missing or expired Bilibili login cookies") }
    val forbidden = response.json[ErrorBody](403) { description("Access denied by Bilibili upstream") }
    val missing = response.json[ErrorBody](404) { description("Bilibili video or season not found") }
    val large = response.json[ErrorBody](413) { description("Upstream Bilibili response exceeds size limit") }
    val rateLimited = response.json[ErrorBody](429) { description("Bilibili rate or risk-control limit triggered") }
    val upstream = response.json[ErrorBody](502) { description("Bilibili upstream API failed") }
    val unavailable = response.json[ErrorBody](503) { description("Bilibili service unavailable") }
    val timedOut = response.json[ErrorBody](504) { description("Bilibili upstream request timed out") }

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
      val id = param[String]("id", "BV ID (e.g. BV1x2S7zBEfq), av ID, numeric aid, ss/ep ID, bilibili.com URL or b23.tv short link") {
        minLength(2)
        maxLength(512)
      }
      handle { service.video(id.value) }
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
