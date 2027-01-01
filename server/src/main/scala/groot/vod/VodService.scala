package groot.vod

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.{Mutex, Semaphore}
import cats.syntax.all.*
import framework.validation.Contracts
import groot.http.JdkHttp
import groot.sqlite.SqliteService
import io.circe.{ACursor, Json}
import io.circe.parser.parse as parseJson
import java.io.InputStream
import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpHeaders, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{Duration as JDuration, Instant}
import java.util.Locale
import java.util.concurrent.ThreadLocalRandom
import java.util.zip.{GZIPInputStream, InflaterInputStream}
import org.http4s.Uri
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

final class VodService private (
    store: VodStore,
    jdkHttp: HttpClient,
    config: IO[VodConfig],
    runtimesRef: Ref[IO, Map[String, VodService.SourceRuntime]],
    runtimeInitMutex: Mutex[IO],
    clockEpochMs: IO[Long]
):
  import VodService.*

  def status: IO[VodStatus] =
    for
      cfg <- config
      snap <- store.snapshot(cfg.sqliteEnv)
      rts <- runtimesRef.get
      sourceStatuses <- cfg.sources.traverse { src =>
        val name = src.name.trim
        val cursorOpt = snap.cursorsBySource.get(name)
        val localVids = snap.videoCountsBySource.getOrElse(name, 0L)
        val localCats = snap.categoryCountsBySource.getOrElse(name, 0)
        val remoteTotalOpt = cursorOpt.flatMap(_.remoteTotal)
        val backfillPageOpt = cursorOpt.flatMap(_.backfillPage)
        val backfillDone = backfillPageOpt.contains(0)
        val progressPctOpt = (backfillPageOpt, remoteTotalOpt) match
          case (Some(0), _) => Some(100.0)
          case (Some(bp), Some(rt)) if rt > 0 =>
            val totalPages = math.max(1L, (rt + 19L) / 20L)
            val donePages = math.max(0L, totalPages - bp.toLong)
            Some(math.min(99.9, math.round((donePages.toDouble / totalPages.toDouble) * 1000.0) / 10.0))
          case _ => None

        val isRunningIO = rts.get(name) match
          case Some(rt) => rt.syncSem.available.map(_ == 0L)
          case None     => IO.pure(false)

        isRunningIO.map { isRunning =>
          VodSourceStatus(
            name = name,
            apiUrl = src.apiUrl.trim,
            enabled = src.enabled,
            running = isRunning,
            localVideos = localVids,
            localCategories = localCats,
            remoteTotal = remoteTotalOpt,
            backfillPage = backfillPageOpt,
            backfillComplete = backfillDone,
            backfillProgressPct = progressPctOpt,
            categoriesSyncedAt = cursorOpt.flatMap(_.categoriesSyncedAt).map(s => Instant.ofEpochSecond(s).toString),
            lastSyncAt = cursorOpt.flatMap(_.lastSyncAt).map(s => Instant.ofEpochSecond(s).toString),
            lastVodTime = cursorOpt.flatMap(_.lastVodTime),
            lastError = cursorOpt.flatMap(_.lastError)
          )
        }
      }
    yield VodStatus(
      sqliteEnv = cfg.sqliteEnv.trim,
      databasePath = snap.databasePath.toString,
      databaseBytes = snap.databaseBytes,
      configuredSources = cfg.sources.size,
      enabledSources = cfg.sources.count(_.enabled),
      totalLocalVideos = snap.totalVideos,
      totalLocalCategories = snap.totalCategories,
      sources = sourceStatuses
    )

  def categories(sourceOpt: Option[String]): IO[VodCategoriesResult] =
    for
      cfg <- config
      trimmedOpt = sourceOpt.map(_.trim).filter(_.nonEmpty)
      items <- store.listCategories(cfg.sqliteEnv, trimmedOpt)
    yield VodCategoriesResult(
      totalCategories = items.size,
      items = items
    )

  def probe(sourceOpt: Option[String]): IO[VodProbeResult] =
    for
      cfg <- config
      targets <- selectSources(cfg, sourceOpt, enabledOnly = false)
      probes <- targets.parTraverse(src => probeOne(src, cfg))
    yield VodProbeResult(
      totalSources = probes.size,
      reachableSources = probes.count(_.reachable),
      sources = probes
    )

  def sync(
      sourceOpt: Option[String],
      mode: VodSyncMode,
      maxPagesOpt: Option[Int],
      hoursOpt: Option[Int]
  ): IO[VodSyncResult] =
    for
      startMs <- clockEpochMs
      cfg <- config
      maxPages = maxPagesOpt.getOrElse(cfg.defaultMaxPages)
      hours = hoursOpt.getOrElse(cfg.defaultIncrementalHours)
      _ <-
        if maxPages < 1 || maxPages > 500 then
          IO.raiseError(VodFailure("invalid_vod", s"maxPages must be between 1 and 500, got $maxPages"))
        else if hours < 1 || hours > 168 then
          IO.raiseError(VodFailure("invalid_vod", s"hours must be between 1 and 168, got $hours"))
        else IO.unit
      explicitSingle = sourceOpt.exists(_.trim.nonEmpty)
      targets <- selectSources(cfg, sourceOpt, enabledOnly = !explicitSingle)
      reports <- targets.parTraverse { src =>
        syncOneSource(src, cfg, mode, maxPages, hours, failOnBusy = explicitSingle)
      }
      endMs <- clockEpochMs
    yield VodSyncResult(
      mode = mode,
      maxPages = maxPages,
      hours = hours,
      sourcesSynced = reports.count(r => r.status == "ok" || r.status == "partial"),
      totalPagesFetched = reports.map(r => r.incrementalPagesFetched + r.backfillPagesFetched).sum,
      totalVideosUpserted = reports.map(_.videosUpserted).sum,
      totalCategoriesUpserted = reports.map(_.categoriesUpserted).sum,
      durationMs = math.max(0L, endMs - startMs),
      sources = reports
    )

  private def selectSources(
      cfg: VodConfig,
      sourceOpt: Option[String],
      enabledOnly: Boolean
  ): IO[Vector[VodSourceConfig]] =
    sourceOpt.map(_.trim).filter(_.nonEmpty) match
      case Some(targetName) =>
        cfg.sources.find(_.name.trim == targetName) match
          case Some(found) => IO.pure(Vector(found))
          case None =>
            IO.raiseError(VodFailure("vod_not_found", s"Configured VOD source '$targetName' not found"))
      case None =>
        val filtered = if enabledOnly then cfg.sources.filter(_.enabled) else cfg.sources
        IO.pure(filtered)

  private def getOrCreateRuntime(sourceName: String): IO[SourceRuntime] =
    runtimesRef.get.flatMap { map =>
      map.get(sourceName) match
        case Some(rt) => IO.pure(rt)
        case None =>
          runtimeInitMutex.lock.surround {
            runtimesRef.get.flatMap { map2 =>
              map2.get(sourceName) match
                case Some(rt) => IO.pure(rt)
                case None =>
                  for
                    sem <- Semaphore[IO](1)
                    rm <- Mutex[IO]
                    nextRef <- Ref.of[IO, Long](0L)
                    cookiesRef <- Ref.of[IO, Map[String, String]](Map.empty)
                    rt = SourceRuntime(sem, rm, nextRef, cookiesRef)
                    _ <- runtimesRef.update(_.updated(sourceName, rt))
                  yield rt
            }
          }
    }

  private def probeOne(src: VodSourceConfig, cfg: VodConfig): IO[VodSourceProbe] =
    val name = src.name.trim
    val apiUrl = src.apiUrl.trim
    for
      rt <- getOrCreateRuntime(name)
      t0 <- clockEpochMs
      attempt <- fetchMacCmsPage(
        rt = rt,
        apiUrl = apiUrl,
        params = Vector("ac" -> "list", "pg" -> "1"),
        cfg = cfg,
        maxAttempts = 1
      ).attempt
      t1 <- clockEpochMs
      latency = math.max(0L, t1 - t0)
    yield attempt match
      case Right(parsed) =>
        VodSourceProbe(
          name = name,
          apiUrl = apiUrl,
          enabled = src.enabled,
          reachable = true,
          latencyMs = latency,
          remoteTotal = parsed.total,
          pageCount = parsed.pageCount,
          categoryCount = Some(parsed.categories.size),
          latestVodName = parsed.firstItemName,
          latestVodTime = parsed.firstItemTime,
          error = None
        )
      case Left(err) =>
        VodSourceProbe(
          name = name,
          apiUrl = apiUrl,
          enabled = src.enabled,
          reachable = false,
          latencyMs = latency,
          error = Some(Option(err.getMessage).getOrElse(err.getClass.getSimpleName))
        )

  private def syncOneSource(
      src: VodSourceConfig,
      cfg: VodConfig,
      mode: VodSyncMode,
      maxPages: Int,
      hours: Int,
      failOnBusy: Boolean
  ): IO[VodSourceSyncReport] =
    val name = src.name.trim
    for
      rt <- getOrCreateRuntime(name)
      acquired <- rt.syncSem.tryAcquire
      report <-
        if !acquired then
          if failOnBusy then
            IO.raiseError(VodFailure("vod_conflict", s"Sync is already in progress for source '$name'"))
          else
            for
              cur <- store.readCursor(cfg.sqliteEnv, name)
            yield VodSourceSyncReport(
              name = name,
              mode = mode,
              status = "busy",
              categoriesUpserted = 0,
              incrementalPagesFetched = 0,
              backfillPagesFetched = 0,
              videosUpserted = 0,
              remoteTotal = cur.flatMap(_.remoteTotal),
              backfillPageBefore = cur.flatMap(_.backfillPage),
              backfillPageAfter = cur.flatMap(_.backfillPage),
              backfillComplete = cur.flatMap(_.backfillPage).contains(0),
              latestVodTime = cur.flatMap(_.lastVodTime),
              durationMs = 0L,
              error = Some("Skipped because another sync is currently running on this source")
            )
        else
          runSyncLocked(src, rt, cfg, mode, maxPages, hours).guarantee(rt.syncSem.release)
    yield report

  private def runSyncLocked(
      src: VodSourceConfig,
      rt: SourceRuntime,
      cfg: VodConfig,
      mode: VodSyncMode,
      maxPages: Int,
      hours: Int
  ): IO[VodSourceSyncReport] =
    val name = src.name.trim
    val apiUrl = src.apiUrl.trim
    for
      t0 <- clockEpochMs
      nowSec = t0 / 1000L
      cursorBefore <- store.readCursor(cfg.sqliteEnv, name)
      backfillBefore = cursorBefore.flatMap(_.backfillPage)
      stateRef <- Ref.of[IO, MutableSyncAcc](
        MutableSyncAcc(
          remoteTotal = cursorBefore.flatMap(_.remoteTotal),
          backfillCursor = backfillBefore,
          latestVodTime = cursorBefore.flatMap(_.lastVodTime)
        )
      )
      outcome <- (for
        // Phase A: Categories refresh (explicit mode == categories, or stale/missing in auto, or backfill uninitialized)
        needCategories = mode match
          case VodSyncMode.categories => true
          case VodSyncMode.auto =>
            cursorBefore.flatMap(_.categoriesSyncedAt).forall(ts => (nowSec - ts) >= CategoryRefreshTtlSec) ||
              backfillBefore.isEmpty
          case VodSyncMode.backfill =>
            backfillBefore.isEmpty
          case VodSyncMode.incremental => false

        _ <-
          if needCategories then
            for
              listPage <- fetchMacCmsPage(rt, apiUrl, Vector("ac" -> "list", "pg" -> "1"), cfg, maxAttempts = 3)
              tsMs <- clockEpochMs
              savedCats <- store.saveCategoriesAndInitCursor(
                envName = cfg.sqliteEnv,
                source = name,
                categories = listPage.categories,
                remoteTotalOpt = listPage.total,
                pageCountOpt = listPage.pageCount,
                nowEpochSec = tsMs / 1000L
              )
              refreshedCur <- store.readCursor(cfg.sqliteEnv, name)
              _ <- stateRef.update { acc =>
                acc.copy(
                  categoriesUpserted = acc.categoriesUpserted + savedCats,
                  remoteTotal = refreshedCur.flatMap(_.remoteTotal).orElse(acc.remoteTotal),
                  backfillCursor = refreshedCur.flatMap(_.backfillPage).orElse(acc.backfillCursor)
                )
              }
            yield ()
          else IO.unit

        // Phase B: Incremental recent window (?ac=detail&h=<hours>&pg=1..N)
        runIncremental = mode == VodSyncMode.incremental || mode == VodSyncMode.auto
        _ <-
          if runIncremental then
            val prevWatermark = cursorBefore.flatMap(_.lastVodTime)
            runIncrementalLoop(
              sourceName = name,
              apiUrl = apiUrl,
              rt = rt,
              cfg = cfg,
              hours = hours,
              maxPagesBudget = maxPages,
              prevWatermark = prevWatermark,
              stateRef = stateRef
            )
          else IO.unit

        // Phase C: Historical reverse countdown backfill (?ac=detail&pg=backfillCursor..1)
        runBackfill = mode == VodSyncMode.backfill || mode == VodSyncMode.auto
        _ <-
          if runBackfill then
            stateRef.get.flatMap { acc =>
              val remainingBudget =
                if mode == VodSyncMode.backfill then maxPages
                else math.max(1, maxPages - acc.incrementalPages)
              acc.backfillCursor match
                case Some(bp) if bp > 0 && remainingBudget > 0 =>
                  runBackfillLoop(
                    sourceName = name,
                    apiUrl = apiUrl,
                    rt = rt,
                    cfg = cfg,
                    startPage = bp,
                    pagesBudget = remainingBudget,
                    stateRef = stateRef
                  )
                case None if remainingBudget > 0 =>
                  // Probe detail page 1 to discover pagecount when categories step wasn't run or omitted pagecount
                  for
                    p1 <- fetchMacCmsPage(rt, apiUrl, Vector("ac" -> "detail", "pg" -> "1"), cfg, maxAttempts = 3)
                    initBp = math.max(0, p1.pageCount.getOrElse(if p1.videos.nonEmpty then 1 else 0))
                    _ <-
                      if initBp <= 1 then
                        for
                          tsMs <- clockEpochMs
                          up <- store.saveVideosAndAdvanceCursor(
                            envName = cfg.sqliteEnv,
                            source = name,
                            videos = p1.videos,
                            remoteTotalOpt = p1.total,
                            nextBackfillPageOpt = Some(0),
                            updateLastSyncAt = true,
                            latestVodTimeOpt = maxTimeOpt(p1.videos.map(_.vodTime)),
                            clearError = true,
                            nowEpochSec = tsMs / 1000L
                          )
                          _ <- stateRef.update { a =>
                            a.copy(
                              backfillPages = a.backfillPages + 1,
                              videosUpserted = a.videosUpserted + up,
                              remoteTotal = p1.total.orElse(a.remoteTotal),
                              backfillCursor = Some(0),
                              latestVodTime = maxTimeOpt(a.latestVodTime.toVector ++ p1.videos.map(_.vodTime))
                            )
                          }
                        yield ()
                      else
                        runBackfillLoop(
                          sourceName = name,
                          apiUrl = apiUrl,
                          rt = rt,
                          cfg = cfg,
                          startPage = initBp,
                          pagesBudget = remainingBudget,
                          stateRef = stateRef
                        )
                  yield ()
                case _ => IO.unit
            }
          else IO.unit
      yield ()).attempt

      t1 <- clockEpochMs
      acc <- stateRef.get
      madeProgress = acc.categoriesUpserted > 0 || acc.incrementalPages > 0 || acc.backfillPages > 0
      errOpt <- outcome match
        case Right(_) => IO.pure(None)
        case Left(err) =>
          val msg = Option(err.getMessage).getOrElse(err.getClass.getSimpleName)
          store.recordError(cfg.sqliteEnv, name, msg).as(Some(msg))
    yield VodSourceSyncReport(
      name = name,
      mode = mode,
      status = errOpt match
        case None                          => "ok"
        case Some(_) if madeProgress       => "partial"
        case Some(_)                       => "error",
      categoriesUpserted = acc.categoriesUpserted,
      incrementalPagesFetched = acc.incrementalPages,
      backfillPagesFetched = acc.backfillPages,
      videosUpserted = acc.videosUpserted,
      remoteTotal = acc.remoteTotal,
      backfillPageBefore = backfillBefore,
      backfillPageAfter = acc.backfillCursor,
      backfillComplete = acc.backfillCursor.contains(0),
      latestVodTime = acc.latestVodTime,
      durationMs = math.max(0L, t1 - t0),
      error = errOpt
    )

  private def runIncrementalLoop(
      sourceName: String,
      apiUrl: String,
      rt: SourceRuntime,
      cfg: VodConfig,
      hours: Int,
      maxPagesBudget: Int,
      prevWatermark: Option[String],
      stateRef: Ref[IO, MutableSyncAcc]
  ): IO[Unit] =
    def step(pg: Int, remaining: Int, buf: Vector[ParsedVideo], pagesInBuf: Int): IO[Unit] =
      if remaining <= 0 then flushIncremental(buf)
      else
        fetchMacCmsPage(
          rt,
          apiUrl,
          Vector("ac" -> "detail", "h" -> hours.toString, "pg" -> pg.toString),
          cfg,
          maxAttempts = 3
        ).attempt.flatMap {
          case Left(err) =>
            flushIncremental(buf) *> IO.raiseError(err)
          case Right(parsed) =>
            val nextBuf = buf ++ parsed.videos
            val nextPagesInBuf = pagesInBuf + 1
            val totalPages = parsed.pageCount.getOrElse(1)
            val allStrictlyOlderThanWatermark = (prevWatermark, parsed.videos) match
              case (Some(wm), vids) if vids.nonEmpty =>
                vids.forall(v => v.vodTime.nonEmpty && v.vodTime < wm)
              case _ => false

            for
              _ <- stateRef.update(a => a.copy(incrementalPages = a.incrementalPages + 1))
              shouldStop = parsed.videos.isEmpty || pg >= totalPages || remaining <= 1 || allStrictlyOlderThanWatermark
              _ <-
                if shouldStop then flushIncremental(nextBuf)
                else if nextPagesInBuf >= BatchCommitPages then
                  flushIncremental(nextBuf) *> step(pg + 1, remaining - 1, Vector.empty, 0)
                else
                  step(pg + 1, remaining - 1, nextBuf, nextPagesInBuf)
            yield ()
        }

    def flushIncremental(buf: Vector[ParsedVideo]): IO[Unit] =
      for
        acc <- stateRef.get
        _ <-
          if buf.isEmpty && acc.incrementalPages == 0 then IO.unit
          else
            for
              nowMs <- clockEpochMs
              latestOpt = maxTimeOpt(buf.map(_.vodTime))
              up <- store.saveVideosAndAdvanceCursor(
                envName = cfg.sqliteEnv,
                source = sourceName,
                videos = buf,
                remoteTotalOpt = None,
                nextBackfillPageOpt = None,
                updateLastSyncAt = true,
                latestVodTimeOpt = latestOpt,
                clearError = true,
                nowEpochSec = nowMs / 1000L
              )
              _ <- stateRef.update { a =>
                a.copy(
                  videosUpserted = a.videosUpserted + up,
                  latestVodTime = maxTimeOpt(a.latestVodTime.toVector ++ latestOpt.toVector)
                )
              }
            yield ()
      yield ()

    step(pg = 1, remaining = maxPagesBudget, buf = Vector.empty, pagesInBuf = 0)

  private def runBackfillLoop(
      sourceName: String,
      apiUrl: String,
      rt: SourceRuntime,
      cfg: VodConfig,
      startPage: Int,
      pagesBudget: Int,
      stateRef: Ref[IO, MutableSyncAcc]
  ): IO[Unit] =
    def flushBackfill(buf: Vector[ParsedVideo], nextCursor: Int, remoteTotalOpt: Option[Long]): IO[Unit] =
      for
        nowMs <- clockEpochMs
        latestOpt = maxTimeOpt(buf.map(_.vodTime))
        up <- store.saveVideosAndAdvanceCursor(
          envName = cfg.sqliteEnv,
          source = sourceName,
          videos = buf,
          remoteTotalOpt = remoteTotalOpt,
          nextBackfillPageOpt = Some(math.max(0, nextCursor)),
          updateLastSyncAt = true,
          latestVodTimeOpt = latestOpt,
          clearError = true,
          nowEpochSec = nowMs / 1000L
        )
        _ <- stateRef.update { a =>
          a.copy(
            videosUpserted = a.videosUpserted + up,
            remoteTotal = remoteTotalOpt.orElse(a.remoteTotal),
            backfillCursor = Some(math.max(0, nextCursor)),
            latestVodTime = maxTimeOpt(a.latestVodTime.toVector ++ latestOpt.toVector)
          )
        }
      yield ()

    def step(
        pg: Int,
        remaining: Int,
        buf: Vector[ParsedVideo],
        pagesInBuf: Int,
        lastConfirmedNextCursor: Int,
        latestRemoteTotal: Option[Long]
    ): IO[Unit] =
      if pg <= 0 || remaining <= 0 then
        if pagesInBuf > 0 then flushBackfill(buf, lastConfirmedNextCursor, latestRemoteTotal)
        else IO.unit
      else
        fetchMacCmsPage(
          rt,
          apiUrl,
          Vector("ac" -> "detail", "pg" -> pg.toString),
          cfg,
          maxAttempts = 3
        ).attempt.flatMap {
          case Left(err) =>
            val checkpointIO =
              if pagesInBuf > 0 then flushBackfill(buf, lastConfirmedNextCursor, latestRemoteTotal)
              else IO.unit
            checkpointIO *> IO.raiseError(err)
          case Right(parsed) =>
            // If remote total shrank since cursor init and pg > current pagecount, clamp straight down to pagecount
            val effectiveNext = parsed.pageCount match
              case Some(pc) if parsed.videos.isEmpty && pg > pc => math.max(0, pc)
              case _                                            => math.max(0, pg - 1)
            val nextBuf = buf ++ parsed.videos
            val nextPagesInBuf = pagesInBuf + 1
            val nextRemoteTotal = parsed.total.orElse(latestRemoteTotal)
            for
              _ <- stateRef.update(a => a.copy(backfillPages = a.backfillPages + 1))
              shouldStop = effectiveNext <= 0 || remaining <= 1
              _ <-
                if shouldStop then
                  flushBackfill(nextBuf, effectiveNext, nextRemoteTotal)
                else if nextPagesInBuf >= BatchCommitPages then
                  flushBackfill(nextBuf, effectiveNext, nextRemoteTotal) *>
                    step(effectiveNext, remaining - 1, Vector.empty, 0, effectiveNext, nextRemoteTotal)
                else
                  step(effectiveNext, remaining - 1, nextBuf, nextPagesInBuf, effectiveNext, nextRemoteTotal)
            yield ()
        }

    step(
      pg = startPage,
      remaining = pagesBudget,
      buf = Vector.empty,
      pagesInBuf = 0,
      lastConfirmedNextCursor = startPage,
      latestRemoteTotal = None
    )

  private def throttleSource(rt: SourceRuntime, cfg: VodConfig): IO[Unit] =
    if cfg.minIntervalMs <= 0 && cfg.jitterMs <= 0 then IO.unit
    else
      rt.rateMutex.lock.surround {
        for
          nowMs <- clockEpochMs
          nextAllowed <- rt.nextAllowedMs.get
          waitMs = math.max(0L, nextAllowed - nowMs)
          _ <- if waitMs > 0L then IO.sleep(waitMs.millis) else IO.unit
          afterMs <- clockEpochMs
          jitter =
            if cfg.jitterMs > 0 then ThreadLocalRandom.current().nextInt(cfg.jitterMs + 1).toLong
            else 0L
          _ <- rt.nextAllowedMs.set(afterMs + cfg.minIntervalMs.toLong + jitter)
        yield ()
      }

  private def fetchMacCmsPage(
      rt: SourceRuntime,
      apiUrl: String,
      params: Vector[(String, String)],
      cfg: VodConfig,
      maxAttempts: Int
  ): IO[ParsedMacCmsPage] =
    val fullUrl = MacCmsParser.buildApiUrl(apiUrl, params)
    val reqTimeout = Contracts.parseDuration(cfg.timeout)

    def attemptFetch(attempt: Int): IO[ParsedMacCmsPage] =
      val singleIO = for
        _ <- throttleSource(rt, cfg)
        cookies <- rt.cookies.get
        (bodyBytes, newCookies) <- sendGetFollowRedirects(fullUrl, cookies, cfg, reqTimeout, hopsLeft = 3).timeoutTo(
          reqTimeout,
          IO.raiseError(VodFailure("vod_timeout", s"Upstream request timed out after ${cfg.timeout}: $fullUrl"))
        )
        _ <- if newCookies.nonEmpty then rt.cookies.update(_ ++ newCookies) else IO.unit
        rawText = new String(bodyBytes, UTF_8)
        parsed <- IO.fromEither(
          MacCmsParser
            .parsePage(rawText, cfg.storePlayM3u8)
            .left
            .map(msg => VodFailure("vod_upstream", s"Invalid MacCMS JSON from $fullUrl: $msg"))
        )
      yield parsed

      singleIO.handleErrorWith {
        case RetryableHttpFailure(failure, retryAfterSecOpt) if attempt < maxAttempts =>
          val delayMs = retryAfterSecOpt match
            case Some(sec) => math.min(60000L, math.max(0L, sec * 1000L))
            case None =>
              val mult = math.pow(3.0, (attempt - 1).toDouble).toLong
              math.min(60000L, cfg.retryBaseDelayMs.toLong * mult)
          val sleepIO = if delayMs > 0L then IO.sleep(delayMs.millis) else IO.unit
          sleepIO *> attemptFetch(attempt + 1)
        case RetryableHttpFailure(failure, _) =>
          IO.raiseError(failure)
        case other =>
          IO.raiseError(other)
      }

    attemptFetch(1)

  private def sendGetFollowRedirects(
      targetUrl: String,
      cookies: Map[String, String],
      cfg: VodConfig,
      reqTimeout: FiniteDuration,
      hopsLeft: Int
  ): IO[(Array[Byte], Map[String, String])] =
    IO.fromEither(
      Uri.fromString(targetUrl).left.map(e => VodFailure("invalid_vod", s"Invalid URL '$targetUrl': ${e.message}"))
    ).flatMap { uri =>
      val sendAndReadOne: IO[Either[String, (Array[Byte], Map[String, String])]] = IO.defer {
        val jTimeout = JDuration.ofMillis(math.max(100L, reqTimeout.toMillis))
        val builder = HttpRequest
          .newBuilder(URI.create(uri.renderString))
          .GET()
          .timeout(jTimeout)
          .header("User-Agent", cfg.userAgent.trim)
          .header("Accept", "application/json, text/plain, */*")
          .header("Accept-Encoding", "gzip, deflate")
        if uri.scheme.exists(_.value.equalsIgnoreCase("http")) then
          builder.version(HttpClient.Version.HTTP_1_1)
        val nonEmptyCookies = cookies.filter((k, v) => k.trim.nonEmpty && v.trim.nonEmpty)
        if nonEmptyCookies.nonEmpty then
          val joined = nonEmptyCookies.toVector.sortBy(_._1).map((k, v) => s"$k=$v").mkString("; ")
          builder.header("Cookie", joined)

        IO.fromCompletableFuture(IO(jdkHttp.sendAsync(builder.build(), HttpResponse.BodyHandlers.ofInputStream())))
          .adaptError {
            case _: java.net.http.HttpTimeoutException =>
              VodFailure("vod_timeout", s"Upstream request timed out after ${cfg.timeout}: $targetUrl")
          }
          .flatMap { resp =>
            val rawStream = resp.body()
            val closeRaw = IO.blocking {
              try rawStream.close()
              catch case _: Throwable => ()
            }
            val processResp: IO[Either[String, (Array[Byte], Map[String, String])]] =
              val code = resp.statusCode()
              val hdrs = resp.headers()
              val respCookies = parseSetCookies(hdrs)
              if (code == 301 || code == 302 || code == 307 || code == 308) && hopsLeft > 0 then
                closeRaw *> {
                  val locOpt = Option(hdrs.firstValue("location").orElse(null)).map(_.trim).filter(_.nonEmpty)
                  locOpt match
                    case Some(loc) =>
                      Uri.fromString(loc).map(rel => uri.resolve(rel)).toOption match
                        case Some(nextUri) => IO.pure(Left(nextUri.renderString + "\u0000" + (if nextUri.host == uri.host then "1" else "0")))
                        case None          => IO.raiseError(VodFailure("vod_upstream", s"Invalid redirect Location '$loc' from $targetUrl"))
                    case None =>
                      IO.raiseError(VodFailure("vod_upstream", s"HTTP $code without Location header from $targetUrl"))
                }
              else if code == 429 then
                closeRaw *> IO.raiseError(
                  RetryableFailureException(
                    VodFailure("vod_rate_limited", s"Upstream rate limited (HTTP 429) at $targetUrl"),
                    parseRetryAfterSec(hdrs)
                  )
                )
              else if code >= 500 then
                closeRaw *> IO.raiseError(
                  RetryableFailureException(
                    VodFailure("vod_upstream", s"Upstream HTTP $code at $targetUrl"),
                    parseRetryAfterSec(hdrs)
                  )
                )
              else if code >= 400 then
                closeRaw *> IO.raiseError(VodFailure("vod_upstream", s"Upstream HTTP $code at $targetUrl"))
              else
                // Start blocking read on an independent fiber (.attempt avoids unhandled-error log when closeRaw unblocks read)
                IO.blocking(readBoundedJdkStream(rawStream, hdrs, cfg.maxResponseBytes))
                  .attempt
                  .start
                  .bracketCase { readerFiber =>
                    readerFiber.joinWithNever.flatMap(IO.fromEither).map(bytes => Right((bytes, respCookies)))
                  } { (readerFiber, outcome) =>
                    outcome match
                      case cats.effect.kernel.Outcome.Succeeded(_) => closeRaw
                      case _                                       => closeRaw *> readerFiber.cancel
                  }

            processResp.guarantee(closeRaw)
          }
      }

      sendAndReadOne.flatMap {
        case Right(done) => IO.pure(done)
        case Left(encodedRedirect) =>
          val sep = encodedRedirect.lastIndexOf('\u0000')
          val nextUrl = encodedRedirect.substring(0, sep)
          val sameHost = encodedRedirect.substring(sep + 1) == "1"
          val nextCookies = if sameHost then cookies else Map.empty[String, String]
          sendGetFollowRedirects(nextUrl, nextCookies, cfg, reqTimeout, hopsLeft - 1)
      }
    }

  private def readBoundedJdkStream(rawIn: InputStream, headers: HttpHeaders, cap: Int): Array[Byte] =
    val encs = headers
      .allValues("content-encoding")
      .asScala
      .toList
      .flatMap(_.split(",").toList.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty))
    val wrappedIn: InputStream =
      if encs.forall(Set("gzip", "x-gzip", "deflate", "identity")) then
        encs.reverse.foldLeft(rawIn) {
          case (in, "gzip" | "x-gzip") => new GZIPInputStream(in)
          case (in, "deflate")         => new InflaterInputStream(in)
          case (in, _)                 => in
        }
      else rawIn
    JdkHttp.readBounded(
      wrappedIn,
      cap,
      VodFailure("vod_limit", s"Upstream VOD response exceeds ${Contracts.formatBytes(cap.toLong)} limit")
    )

object VodService:
  private val CategoryRefreshTtlSec = 24L * 3600L
  private val BatchCommitPages = 5

  private[vod] final case class SourceRuntime(
      syncSem: Semaphore[IO],
      rateMutex: Mutex[IO],
      nextAllowedMs: Ref[IO, Long],
      cookies: Ref[IO, Map[String, String]]
  )

  private final case class MutableSyncAcc(
      categoriesUpserted: Int = 0,
      incrementalPages: Int = 0,
      backfillPages: Int = 0,
      videosUpserted: Int = 0,
      remoteTotal: Option[Long] = None,
      backfillCursor: Option[Int] = None,
      latestVodTime: Option[String] = None
  )

  private final case class RetryableFailureException(
      underlying: VodFailure,
      retryAfterSec: Option[Long]
  ) extends RuntimeException(underlying.getMessage, underlying)

  private object RetryableHttpFailure:
    def unapply(err: Throwable): Option[(VodFailure, Option[Long])] = err match
      case r: RetryableFailureException => Some((r.underlying, r.retryAfterSec))
      case vf: VodFailure if vf.code == "vod_timeout" || vf.code == "vod_upstream" || vf.code == "vod_rate_limited" =>
        // Do not retry permanent 4xx errors mapped as vod_upstream ("Upstream HTTP 403/404...")
        if vf.getMessage != null && vf.getMessage.startsWith("Upstream HTTP 4") && vf.code != "vod_rate_limited" then None
        else Some((vf, None))
      case ioErr: java.io.IOException =>
        Some((VodFailure("vod_upstream", s"Network I/O error: ${Option(ioErr.getMessage).getOrElse(ioErr.getClass.getSimpleName)}"), None))
      case _ => None

  def resource(
      sqlite: SqliteService,
      config: IO[VodConfig],
      httpClient: Option[HttpClient] = None,
      clockEpochMs: IO[Long] = IO.realTime.map(_.toMillis)
  ): Resource[IO, VodService] =
    for
      jdk <- JdkHttp.sharedOrManaged(httpClient)
      store <- Resource.eval(VodStore.create(sqlite))
      runtimes <- Resource.eval(Ref.of[IO, Map[String, SourceRuntime]](Map.empty))
      initMutex <- Resource.eval(Mutex[IO])
    yield new VodService(
      store = store,
      jdkHttp = jdk,
      config = config,
      runtimesRef = runtimes,
      runtimeInitMutex = initMutex,
      clockEpochMs = clockEpochMs
    )

  private def maxTimeOpt(times: Iterable[String]): Option[String] =
    val valid = times.iterator.map(_.trim).filter(_.nonEmpty).toVector
    if valid.isEmpty then None else Some(valid.max)

  private def parseSetCookies(headers: HttpHeaders): Map[String, String] =
    headers
      .allValues("set-cookie")
      .asScala
      .flatMap { raw =>
        val firstPair = raw.takeWhile(_ != ';').trim
        val eqIdx = firstPair.indexOf('=')
        if eqIdx > 0 then
          val name = firstPair.substring(0, eqIdx).trim
          val value = firstPair.substring(eqIdx + 1).trim
          if name.nonEmpty && value.nonEmpty && !value.equalsIgnoreCase("deleted") then Some(name -> value)
          else None
        else None
      }
      .toMap

  private def parseRetryAfterSec(headers: HttpHeaders): Option[Long] =
    Option(headers.firstValue("retry-after").orElse(null))
      .flatMap(_.trim.toLongOption)
      .filter(_ >= 0L)

private[vod] final case class ParsedMacCmsPage(
    page: Int,
    pageCount: Option[Int],
    total: Option[Long],
    categories: Vector[ParsedCategory],
    videos: Vector[ParsedVideo],
    firstItemName: Option[String],
    firstItemTime: Option[String]
)

private[vod] object MacCmsParser:
  private val StripMetaKeys = Set("vod_play_url", "vod_down_url")

  def buildApiUrl(baseUrlRaw: String, params: Vector[(String, String)]): String =
    val base = baseUrlRaw.trim
    if params.isEmpty then base
    else
      val qs = params.map((k, v) => s"${URLEncoder.encode(k, UTF_8)}=${URLEncoder.encode(v, UTF_8)}").mkString("&")
      val sep = if base.contains("?") then if base.endsWith("?") || base.endsWith("&") then "" else "&" else "?"
      s"$base$sep$qs"

  def parsePage(rawText: String, storePlayM3u8: Boolean): Either[String, ParsedMacCmsPage] =
    val cleaned = Option(rawText).getOrElse("").stripPrefix("\uFEFF").trim
    if cleaned.isEmpty then Left("empty response body")
    else
      parseJson(cleaned) match
        case Left(err) =>
          Left(s"${err.message} (preview: ${cleaned.take(80).replaceAll("\\s+", " ")})")
        case Right(root) =>
          val c = root.hcursor
          val codeOpt = intOpt(c, "code")
          codeOpt match
            case Some(1) =>
              val pg = intOpt(c, "page").getOrElse(1)
              val pgCount = intOpt(c, "pagecount")
              val total = longOpt(c, "total")

              val categories = c
                .downField("class")
                .focus
                .flatMap(_.asArray)
                .getOrElse(Vector.empty)
                .flatMap { catJson =>
                  val cc = catJson.hcursor
                  for
                    tid <- intOpt(cc, "type_id")
                    tname = str(cc, "type_name")
                    if tname.nonEmpty
                  yield ParsedCategory(
                    typeId = tid,
                    typePid = intOpt(cc, "type_pid").getOrElse(0),
                    typeName = tname
                  )
                }

              val listArr = c.downField("list").focus.flatMap(_.asArray).getOrElse(Vector.empty)
              val firstName = listArr.headOption.map(j => str(j.hcursor, "vod_name")).filter(_.nonEmpty)
              val firstTime = listArr.headOption.map(j => str(j.hcursor, "vod_time")).filter(_.nonEmpty)

              val videos = listArr.flatMap { itemJson =>
                val ic = itemJson.hcursor
                for
                  vid <- longOpt(ic, "vod_id")
                  vname = str(ic, "vod_name")
                  if vname.nonEmpty
                yield
                  val tid = intOpt(ic, "type_id").getOrElse(0)
                  val vyear = opt(ic, "vod_year").filter(_ != "0")
                  val doubanId = longOpt(ic, "vod_douban_id").filter(_ > 0L).getOrElse(0L)
                  val remarks = opt(ic, "vod_remarks")
                  val vtime = str(ic, "vod_time")
                  val playFrom = str(ic, "vod_play_from")
                  val playUrl = str(ic, "vod_play_url")
                  val m3u8Opt =
                    if storePlayM3u8 && playUrl.nonEmpty then extractM3u8PlayUrl(playFrom, playUrl)
                    else None
                  ParsedVideo(
                    vodId = vid,
                    typeId = tid,
                    vodName = vname,
                    vodYear = vyear,
                    vodDoubanId = doubanId,
                    vodRemarks = remarks,
                    vodTime = vtime,
                    metaJson = compactMetaJson(itemJson),
                    playM3u8 = m3u8Opt
                  )
              }

              Right(
                ParsedMacCmsPage(
                  page = pg,
                  pageCount = pgCount,
                  total = total,
                  categories = categories,
                  videos = videos,
                  firstItemName = firstName,
                  firstItemTime = firstTime
                )
              )
            case Some(other) =>
              Left(s"upstream returned code=$other msg='${str(c, "msg")}'")
            case None =>
              Left("missing 'code' field in MacCMS JSON envelope")

  /** Extract clean HLS `.m3u8` episode entries (`title$url#title$url`) from MacCMS 3-tier `$$$` / `#` / `$` format. */
  def extractM3u8PlayUrl(vodPlayFrom: String, vodPlayUrl: String): Option[String] =
    val rawUrl = Option(vodPlayUrl).map(_.trim).getOrElse("")
    if rawUrl.isEmpty then None
    else
      val fromGroups = Option(vodPlayFrom).getOrElse("").split("\\$\\$\\$", -1).map(_.trim).toVector
      val urlGroups = rawUrl.split("\\$\\$\\$", -1).map(_.trim).toVector
      val paired = fromGroups.zipAll(urlGroups, "", "")

      val chosenGroupOpt =
        paired
          .collectFirst {
            case (from, urls) if from.toLowerCase(Locale.ROOT).contains("m3u8") && urls.nonEmpty => urls
          }
          .orElse(
            paired.collectFirst {
              case (_, urls) if urls.toLowerCase(Locale.ROOT).contains(".m3u8") => urls
            }
          )

      chosenGroupOpt.flatMap { group =>
        val cleanedEpisodes = group
          .split("#")
          .iterator
          .map(_.trim)
          .filter(_.nonEmpty)
          .flatMap(parseOneEpisodePair)
          .filter((_, u) => u.toLowerCase(Locale.ROOT).contains(".m3u8"))
          .map((epTitle, u) => s"$epTitle$$$u")
          .toVector
        Option.when(cleanedEpisodes.nonEmpty)(cleanedEpisodes.mkString("#"))
      }

  private def parseOneEpisodePair(segment: String): Option[(String, String)] =
    val httpIdx =
      val idxHttps = segment.lastIndexOf("$https://")
      val idxHttp = segment.lastIndexOf("$http://")
      math.max(idxHttps, idxHttp)
    if httpIdx >= 0 then
      val rawTitle = segment.substring(0, httpIdx).trim
      val title = if rawTitle.nonEmpty then rawTitle else "正片"
      val url = segment.substring(httpIdx + 1).trim
      Option.when(url.nonEmpty)((title, url))
    else if segment.startsWith("https://") || segment.startsWith("http://") then
      Some(("正片", segment))
    else None

  private def compactMetaJson(itemJson: Json): String =
    itemJson.asObject match
      case None => itemJson.noSpaces
      case Some(obj) =>
        val kept = obj.toIterable.filter { (k, v) =>
          !StripMetaKeys.contains(k) &&
          !v.isNull &&
          !v.asString.exists(_.trim.isEmpty)
        }
        Json.fromFields(kept).noSpaces

  private def str(c: ACursor, k: String): String =
    c.get[Option[String]](k)
      .toOption
      .flatten
      .orElse(c.get[Long](k).toOption.map(_.toString))
      .map(_.trim)
      .getOrElse("")

  private def opt(c: ACursor, k: String): Option[String] =
    val s = str(c, k)
    Option.when(s.nonEmpty)(s)

  private def intOpt(c: ACursor, k: String): Option[Int] =
    c.get[Int](k)
      .toOption
      .orElse(c.get[Long](k).toOption.map(_.toInt))
      .orElse(c.get[String](k).toOption.flatMap(_.trim.toIntOption))

  private def longOpt(c: ACursor, k: String): Option[Long] =
    c.get[Long](k)
      .toOption
      .orElse(c.get[Double](k).toOption.map(_.toLong))
      .orElse(c.get[String](k).toOption.flatMap(_.trim.toLongOption))
