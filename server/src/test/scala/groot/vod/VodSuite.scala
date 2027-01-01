package groot.vod

import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import framework.model.JsonModel
import framework.rpcDsl.*
import framework.validation.Validator
import groot.core.config.ConfigLoader
import groot.graaljs.GraalCommandSdk
import groot.kv.KvService
import groot.sqlite.{SqliteModule, SqliteService}
import io.circe.Json
import java.io.ByteArrayOutputStream
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.atomic.AtomicInteger
import java.util.zip.GZIPOutputStream
import munit.CatsEffectSuite
import scala.jdk.CollectionConverters.*
import scala.Option.when
import scala.util.Using

class VodSuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory("groot-vod-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private def gzipBytes(text: String): Array[Byte] =
    val baos = new ByteArrayOutputStream()
    Using.resource(new GZIPOutputStream(baos))(_.write(text.getBytes(UTF_8)))
    baos.toByteArray

  private def queryMap(ex: HttpExchange): Map[String, String] =
    Option(ex.getRequestURI.getRawQuery)
      .getOrElse("")
      .split("&")
      .iterator
      .filter(_.nonEmpty)
      .flatMap { pair =>
        val idx = pair.indexOf('=')
        if idx > 0 then
          Some(
            java.net.URLDecoder.decode(pair.substring(0, idx), UTF_8) ->
              java.net.URLDecoder.decode(pair.substring(idx + 1), UTF_8)
          )
        else None
      }
      .toMap

  test("VodConfig parses HOCON source list, validates unique source names and URL/range constraints") {
    val hocon =
      """vod {
        |  sqliteEnv = "vod_catalog"
        |  minIntervalMs = 500
        |  jitterMs = 250
        |  timeout = "25s"
        |  maxResponseBytes = 16MiB
        |  defaultMaxPages = 40
        |  defaultIncrementalHours = 12
        |  storePlayM3u8 = true
        |  sources = [
        |    { name = "暴风资源", apiUrl = "https://bfzyapi.com/api.php/provide/vod/" }
        |    { name = "量子资源", apiUrl = "https://cj.lziapi.com/api.php/provide/vod/", enabled = false }
        |  ]
        |}
        |""".stripMargin

    val loaded = ConfigLoader.parseSection(hocon, VodModule.config).fold(e => fail(e), identity)
    assertEquals(loaded.sqliteEnv, "vod_catalog")
    assertEquals(loaded.minIntervalMs, 500)
    assertEquals(loaded.maxResponseBytes, 16 * 1024 * 1024)
    assertEquals(loaded.sources.size, 2)
    assertEquals(loaded.sources(0), VodSourceConfig("暴风资源", "https://bfzyapi.com/api.php/provide/vod/", enabled = true))
    assertEquals(loaded.sources(1).enabled, false)

    // Duplicate source names rejected
    val dupCfg = VodConfig(
      sources = Vector(
        VodSourceConfig("量子资源", "https://a.example/api.php/provide/vod/"),
        VodSourceConfig(" 量子资源 ", "https://b.example/api.php/provide/vod/")
      )
    )
    assert(Validator[VodConfig].validate(dupCfg).isLeft)

    // Invalid URL or blank source name rejected
    assert(
      Validator[VodConfig]
        .validate(VodConfig(sources = Vector(VodSourceConfig("坏源", "not-a-url"))))
        .isLeft
    )
    assert(
      Validator[VodConfig]
        .validate(VodConfig(sources = Vector(VodSourceConfig("   ", "https://a.example/vod"))))
        .isLeft
    )
  }

  test("MacCmsParser handles string/number page drift, BOM, 3-tier $$$/#/m3u8 extraction, '$' in titles, and meta_json compaction") {
    val sampleJson = "\uFEFF" +
      """{
        |  "code": 1,
        |  "msg": "数据列表",
        |  "page": "2",
        |  "pagecount": "4999",
        |  "limit": "20",
        |  "total": "99978",
        |  "list": [
        |    {
        |      "vod_id": "158906",
        |      "type_id": "15",
        |      "type_name": "欧美剧",
        |      "vod_name": "百万$宝贝",
        |      "vod_year": "2026",
        |      "vod_area": "美国",
        |      "vod_remarks": "更新至第02集",
        |      "vod_time": "2026-12-31 16:14:42",
        |      "vod_douban_id": "38574780",
        |      "vod_tpl": "",
        |      "vod_pwd_url": null,
        |      "vod_play_from": "liangzi$$$lzm3u8",
        |      "vod_play_url": "第01集$https://v.share.example/share/abc#第02集$https://v.share.example/share/def$$$第01集(赚$100)$https://v.cdn.example/ep1/index.m3u8#第02集$https://v.cdn.example/ep2/index.m3u8",
        |      "vod_down_url": "第01集$https://down.example/1.mp4"
        |    }
        |  ]
        |}""".stripMargin

    val parsed = MacCmsParser.parsePage(sampleJson, storePlayM3u8 = true).fold(e => fail(e), identity)
    assertEquals(parsed.page, 2)
    assertEquals(parsed.pageCount, Some(4999))
    assertEquals(parsed.total, Some(99978L))
    assertEquals(parsed.videos.size, 1)

    val v = parsed.videos.head
    assertEquals(v.vodId, 158906L)
    assertEquals(v.typeId, 15)
    assertEquals(v.vodDoubanId, 38574780L)
    assertEquals(
      v.playM3u8,
      Some("第01集(赚$100)$https://v.cdn.example/ep1/index.m3u8#第02集$https://v.cdn.example/ep2/index.m3u8")
    )
    assert(!v.metaJson.contains("vod_play_url"))
    assert(!v.metaJson.contains("vod_down_url"))
    assert(!v.metaJson.contains("vod_tpl"))
    assert(v.metaJson.contains("百万$宝贝"))
  }

  test("vod.probe, vod.sync (auto/backfill/incremental), PHPSESSID cookie reuse, >1MiB gzip pages, circuit breaker, and domain hot-swap work end-to-end") {
    val seenCookies = new CopyOnWriteArrayList[String]()
    val flakyHits = new AtomicInteger(0)

    // Payload > 1.1 MiB when uncompressed (simulating 2000-episode variety show page that compresses cleanly with gzip)
    val hugeBlurb = "长篇综艺节目期数归档说明-" * 45000 // > 1.05 MiB UTF-8

    val mockServer = Resource.make(IO.blocking {
      val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)

      def handleAlpha(ex: HttpExchange): Unit =
        val q = queryMap(ex)
        val reqCookie = Option(ex.getRequestHeaders.getFirst("Cookie")).getOrElse("")
        seenCookies.add(reqCookie)
        if !reqCookie.contains("PHPSESSID=alpha_sess_1") then
          ex.getResponseHeaders.add("Set-Cookie", "PHPSESSID=alpha_sess_1; Path=/; HttpOnly")
        // Deliberately send text/html Content-Type + gzip like real ffzy/mdzy servers
        ex.getResponseHeaders.add("Content-Type", "text/html;charset=utf-8")
        ex.getResponseHeaders.add("Content-Encoding", "gzip")

        val ac = q.getOrElse("ac", "list")
        val pg = q.getOrElse("pg", "1").toInt
        val hOpt = q.get("h")

        val body =
          if ac == "list" then
            """{
              |  "code": 1, "msg": "数据列表", "page": 1, "pagecount": 3, "limit": 20, "total": 5,
              |  "class": [
              |    {"type_id": 1, "type_pid": 0, "type_name": "电影"},
              |    {"type_id": 6, "type_pid": 1, "type_name": "动作片"},
              |    {"type_id": 2, "type_pid": 0, "type_name": "连续剧"}
              |  ],
              |  "list": [
              |    {"vod_id": 105, "vod_name": "最新动作大片", "type_id": 6, "type_name": "动作片", "vod_time": "2026-12-31 17:00:00"}
              |  ]
              |}""".stripMargin
          else if hOpt.isDefined then
            """{
              |  "code": 1, "msg": "数据列表", "page": "1", "pagecount": 1, "limit": "20", "total": 1,
              |  "list": [
              |    {
              |      "vod_id": 105, "type_id": 6, "type_name": "动作片", "vod_name": "最新动作大片",
              |      "vod_year": "2026", "vod_douban_id": 36000105, "vod_remarks": "HD中字",
              |      "vod_time": "2026-12-31 17:00:00", "vod_play_from": "feifan$$$ffm3u8",
              |      "vod_play_url": "正片$https://share.example/105$$$正片$https://cdn.example/105/index.m3u8"
              |    }
              |  ]
              |}""".stripMargin
          else if pg == 3 then
            s"""{
               |  "code": 1, "msg": "数据列表", "page": "3", "pagecount": 3, "limit": "20", "total": 5,
               |  "list": [
               |    {
               |      "vod_id": 101, "type_id": 6, "type_name": "动作片", "vod_name": "早期动作片1",
               |      "vod_year": "2021", "vod_douban_id": 35000101, "vod_remarks": "HD",
               |      "vod_time": "2026-12-20 10:00:00", "vod_blurb": "$hugeBlurb",
               |      "vod_play_from": "ffm3u8", "vod_play_url": "正片$$https://cdn.example/101/index.m3u8"
               |    },
               |    {
               |      "vod_id": 102, "type_id": 2, "type_name": "连续剧", "vod_name": "早期剧集2",
               |      "vod_year": "2022", "vod_douban_id": 0, "vod_remarks": "全12集",
               |      "vod_time": "2026-12-21 10:00:00",
               |      "vod_play_from": "ffm3u8", "vod_play_url": "第01集$$https://cdn.example/102/1.m3u8"
               |    }
               |  ]
               |}""".stripMargin
          else if pg == 2 then
            """{
              |  "code": 1, "msg": "数据列表", "page": "2", "pagecount": 3, "limit": "20", "total": 5,
              |  "list": [
              |    {
              |      "vod_id": 103, "type_id": 2, "type_name": "连续剧", "vod_name": "中期剧集3",
              |      "vod_year": "2024", "vod_douban_id": 35000103, "vod_remarks": "全24集",
              |      "vod_time": "2026-12-25 12:00:00",
              |      "vod_play_from": "ffm3u8", "vod_play_url": "第01集$https://cdn.example/103/1.m3u8"
              |    },
              |    {
              |      "vod_id": 104, "type_id": 6, "type_name": "动作片", "vod_name": "中期电影4",
              |      "vod_year": "2025", "vod_douban_id": 35000104, "vod_remarks": "BD",
              |      "vod_time": "2026-12-28 15:00:00",
              |      "vod_play_from": "ffm3u8", "vod_play_url": "正片$https://cdn.example/104/index.m3u8"
              |    }
              |  ]
              |}""".stripMargin
          else if pg == 1 then
            """{
              |  "code": 1, "msg": "数据列表", "page": 1, "pagecount": 3, "limit": 20, "total": 5,
              |  "list": [
              |    {
              |      "vod_id": 105, "type_id": 6, "type_name": "动作片", "vod_name": "最新动作大片",
              |      "vod_year": "2026", "vod_douban_id": 36000105, "vod_remarks": "HD中字",
              |      "vod_time": "2026-12-31 17:00:00",
              |      "vod_play_from": "ffm3u8", "vod_play_url": "正片$https://cdn.example/105/index.m3u8"
              |    }
              |  ]
              |}""".stripMargin
          else
            """{"code": 1, "msg": "数据列表", "page": 99, "pagecount": 3, "limit": 20, "total": 5, "list": []}"""

        val gz = gzipBytes(body)
        ex.sendResponseHeaders(200, gz.length)
        Using.resource(ex.getResponseBody)(_.write(gz))
        ex.close()

      // Both /alpha/vod and rotated domain /alpha-v2/vod serve the same upstream station
      server.createContext("/alpha/vod", ex => handleAlpha(ex))
      server.createContext("/alpha-v2/vod", ex => handleAlpha(ex))

      // Flaky source returning 429 to verify retry + circuit breaker isolation
      server.createContext("/flaky/vod", ex => {
        flakyHits.incrementAndGet()
        val msg = "Too Many Requests".getBytes(UTF_8)
        ex.getResponseHeaders.add("Retry-After", "0")
        ex.sendResponseHeaders(429, msg.length)
        Using.resource(ex.getResponseBody)(_.write(msg))
        ex.close()
      })

      server.start()
      (server, s"http://127.0.0.1:${server.getAddress.getPort}")
    }) { (server, _) => IO.blocking(server.stop(0)) }

    (tempDir, mockServer).tupled.use { case (home, (_, baseUrl)) =>
      val initialCfg = VodConfig(
        sqliteEnv = "vod",
        minIntervalMs = 0,
        jitterMs = 0,
        retryBaseDelayMs = 5,
        maxResponseBytes = 8 * 1024 * 1024,
        defaultMaxPages = 2,
        defaultIncrementalHours = 6,
        sources = Vector(
          VodSourceConfig("测试主力源", s"$baseUrl/alpha/vod"),
          VodSourceConfig("限流故障源", s"$baseUrl/flaky/vod")
        )
      )

      (for
        cfgRef <- Resource.eval(Ref.of[IO, VodConfig](initialCfg))
        kv = KvService.forHome(home)
        sqlite <- SqliteService.resource(home.resolve("sqlite"), kv = Some(kv))
        vod <- VodService.resource(sqlite = sqlite, config = cfgRef.get)
      yield (cfgRef, sqlite, vod)).use { (cfgRef, sqlite, vod) =>
        val sdk = GraalCommandSdk(httpApp {
          SqliteModule.routes(sqlite)
          VodModule.routes(vod)
        })

        for
          // 1. Probe checks both sources without writing to SQLite
          probeRes <- sdk.call("vod.probe", Json.obj())
          _ = assertEquals(probeRes.hcursor.get[Int]("status"), Right(200), probeRes.noSpaces)
          probed <- IO.fromEither(probeRes.hcursor.downField("body").as[VodProbeResult](using JsonModel[VodProbeResult].decoder))
          _ = assertEquals(probed.totalSources, 2)
          _ = assertEquals(probed.reachableSources, 1)
          _ = assertEquals(probed.sources.head.remoteTotal, Some(5L))
          _ = assertEquals(probed.sources.head.categoryCount, Some(3))
          _ = assert(!probed.sources(1).reachable)

          // 2. First bounded sync step (maxPages = 2):
          //    - 测试主力源 runs categories + incremental (1 page -> vod 105) + 1 remaining backfill page (pg=3 -> vod 101, 102; >1MiB gzip!)
          //    - 限流故障源 retries 3 times on 429 and circuit-breaks cleanly without failing 测试主力源
          flakyBefore <- IO(flakyHits.get())
          sync1Res <- sdk.call("vod.sync", Json.obj("mode" -> Json.fromString("auto"), "maxPages" -> Json.fromInt(2)))
          _ = assertEquals(sync1Res.hcursor.get[Int]("status"), Right(200), sync1Res.noSpaces)
          sync1 <- IO.fromEither(sync1Res.hcursor.downField("body").as[VodSyncResult](using JsonModel[VodSyncResult].decoder))
          alphaRep1 = sync1.sources.find(_.name == "测试主力源").get
          flakyRep1 = sync1.sources.find(_.name == "限流故障源").get
          _ = assertEquals(alphaRep1.status, "ok")
          _ = assertEquals(alphaRep1.categoriesUpserted, 3)
          _ = assertEquals(alphaRep1.incrementalPagesFetched, 1)
          _ = assertEquals(alphaRep1.backfillPagesFetched, 1)
          _ = assertEquals(alphaRep1.backfillPageAfter, Some(2))
          _ = assert(!alphaRep1.backfillComplete)
          _ = assertEquals(flakyRep1.status, "error")
          _ = assertEquals(flakyHits.get() - flakyBefore, 3) // 1 initial + 2 retries = 3 attempts then circuit break

          // Verify PHPSESSID session cookie was retained and sent back on subsequent requests
          _ = assert(seenCookies.asScala.drop(1).forall(_.contains("PHPSESSID=alpha_sess_1")))

          // 3. Hot-swap apiUrl domain for "测试主力源" (/alpha/vod -> /alpha-v2/vod) and disable flaky source;
          //    next sync step seamlessly resumes from backfillPage=2 down to 0!
          _ <- cfgRef.update(c =>
            c.copy(sources =
              Vector(
                VodSourceConfig("测试主力源", s"$baseUrl/alpha-v2/vod"),
                VodSourceConfig("限流故障源", s"$baseUrl/flaky/vod", enabled = false)
              )
            )
          )
          sync2Res <- sdk.call("vod.sync", Json.obj("mode" -> Json.fromString("auto"), "maxPages" -> Json.fromInt(5)))
          sync2 <- IO.fromEither(sync2Res.hcursor.downField("body").as[VodSyncResult](using JsonModel[VodSyncResult].decoder))
          _ = assertEquals(sync2.sources.size, 1)
          alphaRep2 = sync2.sources.head
          _ = assertEquals(alphaRep2.backfillPageBefore, Some(2))
          _ = assertEquals(alphaRep2.backfillPageAfter, Some(0))
          _ = assert(alphaRep2.backfillComplete)

          // 4. Verify status, categories video counts, and direct access via managed `sqlite.execute`
          stRes <- sdk.call("vod.status", Json.obj())
          st <- IO.fromEither(stRes.hcursor.downField("body").as[VodStatus](using JsonModel[VodStatus].decoder))
          _ = assertEquals(st.totalLocalVideos, 5L)
          _ = assertEquals(st.totalLocalCategories, 3)
          alphaSt = st.sources.find(_.name == "测试主力源").get
          _ = assert(alphaSt.backfillComplete)
          _ = assertEquals(alphaSt.backfillProgressPct, Some(100.0))
          _ = assertEquals(alphaSt.lastVodTime, Some("2026-12-31 17:00:00"))

          catRes <- sdk.call("vod.categories", Json.obj("source" -> Json.fromString("测试主力源")))
          cats <- IO.fromEither(catRes.hcursor.downField("body").as[VodCategoriesResult](using JsonModel[VodCategoriesResult].decoder))
          _ = assertEquals(cats.totalCategories, 3)
          _ = assertEquals(cats.items.find(_.typeId == 6).map(_.videoCount), Some(3L))
          _ = assertEquals(cats.items.find(_.typeId == 2).map(_.videoCount), Some(2L))

          sqlRes <- sdk.call(
            "sqlite.execute",
            Json.obj(
              "env" -> Json.fromString("vod"),
              "sql" -> Json.fromString("SELECT vod_id, play_m3u8 FROM raw_videos WHERE vod_id = 105")
            )
          )
          _ = assertEquals(sqlRes.hcursor.get[Int]("status"), Right(200), sqlRes.noSpaces)
          _ = assert(sqlRes.noSpaces.contains("https://cdn.example/105/index.m3u8"))
          _ = assert(!sqlRes.noSpaces.contains("share.example"))

          // 5. Unknown source returns 404 vod_not_found
          notFoundRes <- sdk.call("vod.probe", Json.obj("source" -> Json.fromString("不存在的源")))
          _ = assertEquals(notFoundRes.hcursor.get[Int]("status"), Right(404))
        yield ()
      }
    }
  }

  test("VodService aborts mid-body stalled HTTP 200 chunked streams within configured timeout without deadlocking") {
    val stallServer = Resource.make(IO.blocking {
      val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
      server.createContext("/stall/vod", ex => {
        ex.getResponseHeaders.add("Content-Type", "application/json; charset=utf-8")
        // Send chunked 200 headers + partial JSON and stall without closing response stream
        ex.sendResponseHeaders(200, 0)
        val out = ex.getResponseBody
        out.write("""{"code":1,"list":[""".getBytes(UTF_8))
        out.flush()
        try Thread.sleep(2500L)
        catch case _: InterruptedException => ()
        finally
          try out.close()
          catch case _: Throwable => ()
      })
      server.start()
      (server, s"http://127.0.0.1:${server.getAddress.getPort}")
    }) { (server, _) => IO.blocking(server.stop(0)) }

    (tempDir, stallServer).tupled.use { case (home, (_, baseUrl)) =>
      val cfg = VodConfig(
        sqliteEnv = "vod",
        minIntervalMs = 0,
        jitterMs = 0,
        retryBaseDelayMs = 5,
        timeout = "1s",
        sources = Vector(VodSourceConfig("半开挂起源", s"$baseUrl/stall/vod"))
      )
      val kv = KvService.forHome(home)
      (for
        sqlite <- SqliteService.resource(home.resolve("sqlite"), kv = Some(kv))
        vod <- VodService.resource(sqlite = sqlite, config = IO.pure(cfg))
      yield vod).use { vod =>
        for
          t0 <- IO.realTime.map(_.toMillis)
          probeRes <- vod.probe(None)
          t1 <- IO.realTime.map(_.toMillis)
          _ = assertEquals(probeRes.reachableSources, 0)
          _ = assert(!probeRes.sources.head.reachable)
          _ = assert((t1 - t0) < 3500L, s"Expected fast abort on stalled body, took ${t1 - t0}ms")
        yield ()
      }
    }
  }
