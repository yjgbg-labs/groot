package groot.vod

import framework.model.JsonModel
import framework.validation.*

enum VodSyncMode derives JsonModel:
  case auto, incremental, backfill, categories

final case class VodSourceConfig(
    @nonBlank name: String,
    @httpUrl apiUrl: String,
    enabled: Boolean = true
) derives JsonModel, Validator

@contract[VodConfig](
  cfg => {
    val names = cfg.sources.map(s => if s == null || s.name == null then "" else s.name.trim)
    names.distinct.size == names.size
  },
  "sources must have unique names"
)
final case class VodConfig(
    @nonBlank sqliteEnv: String = "vod",
    @range(0, 60000) minIntervalMs: Int = 700,
    @range(0, 60000) jitterMs: Int = 500,
    @range(0, 60000) retryBaseDelayMs: Int = 3000,
    @duration timeout: String = "20s",
    @range(65536, 67108864) maxResponseBytes: Int = 16 * 1024 * 1024,
    @range(1, 500) defaultMaxPages: Int = 50,
    @range(1, 168) defaultIncrementalHours: Int = 6,
    storePlayM3u8: Boolean = true,
    @nonBlank userAgent: String =
      "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/135.0.0.0 Safari/537.36",
    sources: Vector[VodSourceConfig] = Vector.empty
) derives JsonModel, Validator

final case class VodFailure(code: String, message: String) extends RuntimeException(message)

final case class VodSourceStatus(
    name: String,
    apiUrl: String,
    enabled: Boolean,
    running: Boolean,
    localVideos: Long,
    localCategories: Int,
    remoteTotal: Option[Long] = None,
    backfillPage: Option[Int] = None,
    backfillComplete: Boolean,
    backfillProgressPct: Option[Double] = None,
    categoriesSyncedAt: Option[String] = None,
    lastSyncAt: Option[String] = None,
    lastVodTime: Option[String] = None,
    lastError: Option[String] = None
) derives JsonModel

final case class VodStatus(
    sqliteEnv: String,
    databasePath: String,
    databaseBytes: Long,
    configuredSources: Int,
    enabledSources: Int,
    totalLocalVideos: Long,
    totalLocalCategories: Int,
    sources: Vector[VodSourceStatus]
) derives JsonModel

final case class VodSourceProbe(
    name: String,
    apiUrl: String,
    enabled: Boolean,
    reachable: Boolean,
    latencyMs: Long,
    remoteTotal: Option[Long] = None,
    pageCount: Option[Int] = None,
    categoryCount: Option[Int] = None,
    latestVodName: Option[String] = None,
    latestVodTime: Option[String] = None,
    error: Option[String] = None
) derives JsonModel

final case class VodProbeResult(
    totalSources: Int,
    reachableSources: Int,
    sources: Vector[VodSourceProbe]
) derives JsonModel

final case class VodCategoryItem(
    source: String,
    typeId: Int,
    typePid: Int,
    typeName: String,
    videoCount: Long,
    syncedAt: String
) derives JsonModel

final case class VodCategoriesResult(
    totalCategories: Int,
    items: Vector[VodCategoryItem]
) derives JsonModel

final case class VodSourceSyncReport(
    name: String,
    mode: VodSyncMode,
    status: String,
    categoriesUpserted: Int,
    incrementalPagesFetched: Int,
    backfillPagesFetched: Int,
    videosUpserted: Int,
    remoteTotal: Option[Long] = None,
    backfillPageBefore: Option[Int] = None,
    backfillPageAfter: Option[Int] = None,
    backfillComplete: Boolean,
    latestVodTime: Option[String] = None,
    durationMs: Long,
    error: Option[String] = None
) derives JsonModel

final case class VodSyncResult(
    mode: VodSyncMode,
    maxPages: Int,
    hours: Int,
    sourcesSynced: Int,
    totalPagesFetched: Int,
    totalVideosUpserted: Int,
    totalCategoriesUpserted: Int,
    durationMs: Long,
    sources: Vector[VodSourceSyncReport]
) derives JsonModel
