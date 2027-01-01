package groot.vod

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import groot.sqlite.SqliteService
import java.net.http.HttpClient

object VodModule
    extends GrootModule[(SqliteService, HttpClient), VodService],
      Configured["vod", VodConfig]:
  override def service(in: (SqliteService, HttpClient)): ConfigRegistry ?=> Resource[IO, VodService] =
    val (sqlite, http) = in
    VodService.resource(sqlite = sqlite, config = currentConfig, httpClient = Some(http))

  override def routes(service: VodService): CommandsScope ?=> Unit = commands("vod") {
    description("Polite MacCMS (苹果CMS) VOD catalog harvester: configure upstream sources, probe connectivity, and incrementally or historically sync raw categories and video metadata into managed SQLite")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid VOD sync parameter or URL") }
    val missing = response.json[ErrorBody](404) { description("Configured VOD source not found") }
    val conflict = response.json[ErrorBody](409) { description("VOD sync already running for the requested source") }
    val large = response.json[ErrorBody](413) { description("Upstream VOD response exceeds configured maxResponseBytes") }
    val rateLimited = response.json[ErrorBody](429) { description("Upstream VOD source rate limit triggered") }
    val upstream = response.json[ErrorBody](502) { description("Upstream VOD API failed or returned invalid payload") }
    val unavailable = response.json[ErrorBody](503) { description("VOD SQLite storage or service unavailable") }
    val timedOut = response.json[ErrorBody](504) { description("Upstream VOD request timed out") }

    recover { case e: VodFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_vod"      => invalid(b)
        case "vod_not_found"    => missing(b)
        case "vod_conflict"     => conflict(b)
        case "vod_limit"        => large(b)
        case "vod_rate_limited" => rateLimited(b)
        case "vod_unavailable"  => unavailable(b)
        case "vod_timeout"      => timedOut(b)
        case _                  => upstream(b)
    }

    command[VodStatus]("status") {
      description("Inspect configured VOD sources, managed SQLite database size, local video/category counts, backfill progress percentage, and sync watermarks")
      handle { service.status }
    }

    command[VodProbeResult]("probe") {
      description("Probe live connectivity, HTTP latency, remote catalog total, and category count for one or all configured VOD sources without writing to SQLite")
      val source = param[Option[String]]("source", "Optional configured source name; omit to probe all configured sources")
      handle { service.probe(source.value) }
    }

    command[VodCategoriesResult]("categories") {
      description("List synced raw MacCMS categories and per-category local video counts")
      val source = param[Option[String]]("source", "Optional configured source name filter")
      handle { service.categories(source.value) }
    }

    command[VodSyncResult]("sync") {
      description("Run a bounded, rate-limited sync step (categories, incremental h-hour updates, and/or reverse historical backfill) into managed SQLite")
      val source = param[Option[String]]("source", "Optional configured source name; omit to sync all enabled sources concurrently")
      val mode = param[VodSyncMode]("mode", "Sync mode: auto (categories + incremental + backfill), incremental, backfill, or categories") {
        default(VodSyncMode.auto)
      }
      val maxPages = param[Option[Int]]("maxPages", "Maximum pages to fetch per source in this step (1..500; defaults to vod.defaultMaxPages)") {
        constraint("Must be between 1 and 500")(_.forall(n => n >= 1 && n <= 500))
      }
      val hours = param[Option[Int]]("hours", "Lookback window in hours for incremental updates (1..168; defaults to vod.defaultIncrementalHours)") {
        constraint("Must be between 1 and 168")(_.forall(n => n >= 1 && n <= 168))
      }
      handle { service.sync(source.value, mode.value, maxPages.value, hours.value) }
    }
  }
