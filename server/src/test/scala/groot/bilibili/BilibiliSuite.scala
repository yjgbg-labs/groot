package groot.bilibili

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import framework.model.JsonModel
import framework.rpcDsl.*
import framework.validation.Validator
import groot.core.config.ConfigLoader
import groot.core.graaljs.GraalCommandSdk
import io.circe.Json
import java.net.{InetSocketAddress, URI}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.sql.DriverManager
import java.util.concurrent.atomic.AtomicInteger
import munit.CatsEffectSuite
import scala.jdk.CollectionConverters.*
import scala.util.Using

class BilibiliSuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory("groot-bilibili-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private def createChromeCookiesDb(
      dbPath: Path,
      metaVersion: Int,
      entries: Vector[(String, String, String, Boolean)]
  ): Unit =
    Class.forName("org.sqlite.JDBC")
    Option(dbPath.getParent).foreach(p => Files.createDirectories(p))
    Files.deleteIfExists(dbPath)
    Using.resource(DriverManager.getConnection(s"jdbc:sqlite:${dbPath.toString}")) { conn =>
      Using.resource(conn.createStatement()) { st =>
        st.executeUpdate("CREATE TABLE meta (key LONGVARCHAR NOT NULL UNIQUE PRIMARY KEY, value LONGVARCHAR)")
        st.executeUpdate(s"INSERT INTO meta (key, value) VALUES ('version', '$metaVersion')")
        st.executeUpdate(
          "CREATE TABLE cookies (host_key TEXT NOT NULL, name TEXT NOT NULL, value TEXT NOT NULL, encrypted_value BLOB NOT NULL)"
        )
      }
      Using.resource(conn.prepareStatement("INSERT INTO cookies (host_key, name, value, encrypted_value) VALUES (?, ?, ?, ?)")) { ps =>
        entries.foreach { (host, name, secret, useDomainDigest) =>
          ps.setString(1, host)
          ps.setString(2, name)
          ps.setString(3, "")
          ps.setBytes(4, BilibiliCookieStore.encryptLinuxV10ForTest(secret, host, includeDomainDigest = useDomainDigest))
          ps.executeUpdate()
        }
      }
    }

  private def queryMap(uri: URI): Map[String, String] =
    Option(uri.getRawQuery).getOrElse("").split("&").filter(_.nonEmpty).flatMap { pair =>
      pair.split("=", 2) match
        case Array(k, v) => Some(java.net.URLDecoder.decode(k, UTF_8) -> java.net.URLDecoder.decode(v, UTF_8))
        case Array(k)    => Some(java.net.URLDecoder.decode(k, UTF_8) -> "")
        case _           => None
    }.toMap

  private def respondJson(ex: HttpExchange, status: Int, body: String): Unit =
    val bytes = body.getBytes(UTF_8)
    ex.getResponseHeaders.add("Content-Type", "application/json; charset=utf-8")
    ex.sendResponseHeaders(status, bytes.length)
    Using.resource(ex.getResponseBody)(_.write(bytes))
    ex.close()

  test("BilibiliConfig parses HOCON and validates constraints") {
    val hocon =
      """bilibili {
        |  apiBaseUrl = "https://api.bilibili.com"
        |  chromeInstance = "bili-tv"
        |  cookiesDbPath = "~/custom/Cookies"
        |  timeout = "15s"
        |  wbiCacheTtl = "2h"
        |  maxResponseBytes = 2097152
        |}
        |""".stripMargin
    val loaded = ConfigLoader.parseSection(hocon, BilibiliModule.config).fold(e => fail(e), identity)
    assertEquals(loaded.chromeInstance, "bili-tv")
    assertEquals(loaded.cookiesDbPath, "~/custom/Cookies")
    assertEquals(loaded.timeout, "15s")
    assertEquals(loaded.maxResponseBytes, 2097152)

    assert(Validator[BilibiliConfig].validate(BilibiliConfig(apiBaseUrl = "not-a-url")).isLeft)
    assert(Validator[BilibiliConfig].validate(BilibiliConfig(chromeInstance = "../escape")).isLeft)
    assert(Validator[BilibiliConfig].validate(BilibiliConfig(cookiesDbPath = "   ")).isLeft)
    assert(Validator[BilibiliConfig].validate(BilibiliConfig(maxResponseBytes = 1024)).isLeft)
  }

  test("BilibiliWbi derives standard 32-char mixin key, strips forbidden characters, and parses target IDs") {
    val imgUrl = "https://i0.hdslb.com/bfs/wbi/7cd084941338484aae1ad9425b84077c.png"
    val subUrl = "https://i0.hdslb.com/bfs/wbi/4932caff0ff746eab6f01bf08b70ac45.png"
    assertEquals(BilibiliWbi.extractKeyFromUrl(imgUrl), Some("7cd084941338484aae1ad9425b84077c"))
    assertEquals(BilibiliWbi.extractKeyFromUrl(subUrl), Some("4932caff0ff746eab6f01bf08b70ac45"))
    val mixin = BilibiliWbi.deriveMixinKey("7cd084941338484aae1ad9425b84077c", "4932caff0ff746eab6f01bf08b70ac45")
    assertEquals(mixin, "ea1db124af3c7062474693fa704f4ff8")

    val signed = BilibiliWbi.signQuery(Map("foo" -> "one!two'three(four)*", "bar" -> "雷神 4"), mixin, 1702204169L).toMap
    assertEquals(signed("foo"), "onetwothreefour")
    assertEquals(signed("wts"), "1702204169")
    assertEquals(signed("w_rid").length, 32)

    import BilibiliService.VideoTarget
    assertEquals(BilibiliService.parseVideoTargetOpt("BV1x2S7zBEfq"), Some(VideoTarget.Bvid("BV1x2S7zBEfq")))
    assertEquals(BilibiliService.parseVideoTargetOpt("bv1x2S7zBEfq"), Some(VideoTarget.Bvid("BV1x2S7zBEfq")))
    assertEquals(BilibiliService.parseVideoTargetOpt("av117852107442449"), Some(VideoTarget.Aid(117852107442449L)))
    assertEquals(BilibiliService.parseVideoTargetOpt("117852107442449"), Some(VideoTarget.Aid(117852107442449L)))
    assertEquals(BilibiliService.parseVideoTargetOpt("ss373496"), Some(VideoTarget.Season(373496L)))
    assertEquals(BilibiliService.parseVideoTargetOpt("ep8890066"), Some(VideoTarget.Episode(8890066L)))
    assertEquals(
      BilibiliService.parseVideoTargetOpt("https://www.bilibili.com/video/BV1x2S7zBEfq/?spm_id_from=333.337"),
      Some(VideoTarget.Bvid("BV1x2S7zBEfq"))
    )
    assertEquals(
      BilibiliService.parseVideoTargetOpt("https://www.bilibili.com/bangumi/play/ep8890066?theme=movie"),
      Some(VideoTarget.Episode(8890066L))
    )
    assertEquals(BilibiliService.parseDurationText("167:31"), Some(10051L))
    assertEquals(BilibiliService.parseDurationText("01:02:03"), Some(3723L))
    assertEquals(BilibiliService.cleanText("《<em class=\"keyword\">雷神4</em>&amp;爱与雷霆》"), "《雷神4&爱与雷霆》")
  }

  test("BilibiliCookieStore decrypts Chromium Linux v10 cookies across meta v24 (domain digest) and v20") {
    tempDir.use { dir =>
      val v24Db = dir.resolve("chrome/instances/bilibili/profile/Default/Cookies")
      val v20Db = dir.resolve("legacy-Cookies")
      val store = new BilibiliCookieStore(dir)
      for
        _ <- IO.blocking {
          createChromeCookiesDb(
            v24Db,
            metaVersion = 24,
            Vector(
              (".bilibili.com", "SESSDATA", "sess-secret-v24", true),
              (".bilibili.com", "DedeUserID", "12345678", true),
              (".example.com", "OTHER", "ignored", true)
            )
          )
          createChromeCookiesDb(
            v20Db,
            metaVersion = 20,
            Vector((".bilibili.com", "SESSDATA", "sess-secret-v20", false))
          )
        }
        c24 <- store.loadCookies(BilibiliConfig())
        _ = assertEquals(c24.get("SESSDATA"), Some("sess-secret-v24"))
        _ = assertEquals(c24.get("DedeUserID"), Some("12345678"))
        _ = assert(!c24.contains("OTHER"))
        _ = assert(BilibiliCookieStore.hasLogin(c24))

        c20 <- store.loadCookies(BilibiliConfig(cookiesDbPath = v20Db.toString))
        _ = assertEquals(c20.get("SESSDATA"), Some("sess-secret-v20"))
      yield ()
    }
  }

  test("search, video (UGC + PGC), history, and feed end-to-end over GraalCommandSdk with WBI refresh and auth checks") {
    val navCalls = new AtomicInteger(0)
    val failFirstSearchWithStaleWbi = new AtomicInteger(0)

    val mockUpstream = Resource.make(IO.blocking {
      val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
      server.createContext("/x/web-interface/nav", ex => {
        navCalls.incrementAndGet()
        respondJson(
          ex,
          200,
          """{"code":0,"data":{"isLogin":true,"wbi_img":{"img_url":"https://i0.hdslb.com/bfs/wbi/7cd084941338484aae1ad9425b84077c.png","sub_url":"https://i0.hdslb.com/bfs/wbi/4932caff0ff746eab6f01bf08b70ac45.png"}}}"""
        )
      })
      server.createContext("/x/web-interface/wbi/search/type", ex => {
        val q = queryMap(ex.getRequestURI)
        assert(q.contains("w_rid") && q.contains("wts"))
        if failFirstSearchWithStaleWbi.getAndIncrement() == 0 then
          respondJson(ex, 200, """{"code":-403,"message":"wbi signature expired"}""")
        else if q.get("search_type").contains("media_bangumi") then
          respondJson(
            ex,
            200,
            """{"code":0,"data":{"numResults":1,"result":[{"season_id":102261,"media_id":26650111,"title":"<em class=\"keyword\">葬送的芙莉莲</em>","org_title":"葬送のフリーレン","season_type_name":"番剧","ep_size":28,"media_score":{"score":9.8},"badges":[{"text":"大会员"}],"cover":"//i0.hdslb.com/frieren.jpg"}]}}"""
          )
        else
          respondJson(
            ex,
            200,
            """{"code":0,"data":{"numResults":1,"result":[{"aid":117852107442449,"bvid":"BV1x2S7zBEfq","title":"2022 <em class=\"keyword\">雷神4</em>：爱与雷霆","author":"4K经典影视界","mid":3546979248375927,"duration":"178:48","play":58751,"video_review":465,"favorites":1339,"pubdate":1797942459,"pic":"//i2.hdslb.com/thor4.jpg","tag":"漫威,4K"}]}}"""
          )
      })
      server.createContext("/x/web-interface/wbi/view", ex => {
        respondJson(
          ex,
          200,
          """{"code":0,"data":{"bvid":"BV1x2S7zBEfq","aid":117852107442449,"cid":44796872209,"title":"雷神4：爱与雷霆 4K","desc":"IMAX版本","duration":10729,"pubdate":1797942459,"pic":"http://i2.hdslb.com/bfs/thor4.jpg","owner":{"mid":3546979248375927,"name":"4K经典影视界"},"stat":{"view":90000,"danmaku":800,"like":3200,"coin":1500,"favorite":2400},"pages":[{"cid":44796872209,"page":1,"part":"正片 4K IMAX","duration":10700},{"cid":44796872210,"page":2,"part":"彩蛋花絮","duration":29}]}}"""
        )
      })
      server.createContext("/x/player/wbi/v2", ex => {
        val hasCookie = Option(ex.getRequestHeaders.getFirst("Cookie")).exists(_.contains("SESSDATA="))
        if hasCookie then
          respondJson(ex, 200, """{"code":0,"data":{"last_play_time":5058000,"last_play_cid":44796872209}}""")
        else
          respondJson(ex, 200, """{"code":0,"data":{"last_play_time":0,"last_play_cid":0}}""")
      })
      server.createContext("/pgc/view/web/season", ex => {
        respondJson(
          ex,
          200,
          """{"code":0,"result":{"season_id":373496,"season_title":"林肯","evaluate":"传记电影","cover":"https://i0.hdslb.com/lincoln.jpg","stat":{"views":1200000,"danmakus":9500},"rating":{"score":9.4},"user_status":{"progress":{"last_ep_id":8890066,"last_time":125}},"episodes":[{"id":8890066,"aid":117784965024956,"bvid":"BV1TzC9ztExk","cid":44765155137,"title":"正片","long_title":"","duration":9037660,"badge":"会员"}]}}"""
        )
      })
      server.createContext("/x/web-interface/history/cursor", ex => {
        respondJson(
          ex,
          200,
          """{"code":0,"data":{"cursor":{"max":387731,"view_at":1798472699,"business":"pgc","ps":20},"list":[{"title":"雷神4：爱与雷霆","author_name":"4K经典影视界","author_mid":3546979248375927,"view_at":1798556955,"progress":5058,"duration":10729,"is_finish":0,"cover":"//i2.hdslb.com/thor4.jpg","uri":"https://www.bilibili.com/video/BV1x2S7zBEfq","history":{"oid":117852107442449,"epid":0,"bvid":"BV1x2S7zBEfq","page":1,"cid":44796872209,"part":"正片","business":"archive"}},{"title":"林肯","author_name":"","author_mid":0,"view_at":1798472752,"progress":-1,"duration":9039,"is_finish":1,"uri":"https://www.bilibili.com/bangumi/play/ss373496","history":{"oid":117784965024956,"epid":8890066,"bvid":"","page":0,"cid":44765155137,"part":"","business":"pgc"}}]}}"""
        )
      })
      server.createContext("/x/web-interface/wbi/index/top/feed/rcmd", ex => {
        respondJson(
          ex,
          200,
          """{"code":0,"data":{"item":[{"id":117840464124156,"bvid":"BV1kGS4zXEYy","cid":44731336037,"goto":"av","title":"AMD Zen6 架构解析","duration":290,"pubdate":1798472603,"pic":"//i0.hdslb.com/zen6.jpg","owner":{"mid":17871667,"name":"宅同学"},"stat":{"view":88000,"danmaku":320},"rcmd_reason":{"content":"已关注"}}]}}"""
        )
      })
      server.createContext("/x/polymer/web-dynamic/v1/feed/all", ex => {
        respondJson(
          ex,
          200,
          """{"code":0,"data":{"has_more":true,"offset":"1287134117366857814","items":[{"modules":{"module_author":{"mid":291941681,"name":"UP测试","pub_ts":"1798592409"},"module_dynamic":{"major":{"type":"MAJOR_TYPE_ARCHIVE","archive":{"bvid":"BV1Jn2Mz9Ea9","aid":"117869689966941","title":"动态新投稿","cover":"//i2.hdslb.com/dyn.jpg","duration_text":"05:14","stat":{"play":"1.2万","danmaku":"45"},"badge":{"text":"投稿视频"}}}}}}]}}"""
        )
      })
      server.createContext("/x/web-interface/popular", ex => {
        respondJson(
          ex,
          200,
          """{"code":0,"data":{"no_more":false,"list":[{"aid":117710591625900,"bvid":"BV1ui1ez1EmW","cid":44076042381,"title":"热门技术视频","duration":1472,"pubdate":1798472555,"pic":"//i1.hdslb.com/pop.jpg","owner":{"mid":1453436642,"name":"MoonBit"},"stat":{"view":250000,"danmaku":1200},"rcmd_reason":{"content":"百万播放"}}]}}"""
        )
      })
      server.start()
      (server, s"http://127.0.0.1:${server.getAddress.getPort}")
    }) { (server, _) => IO.blocking(server.stop(0)) }

    (tempDir, mockUpstream).tupled.use { case (home, (_, baseUrl)) =>
      val cfg = BilibiliConfig(apiBaseUrl = baseUrl)
      // 1) First test unauthenticated behavior: history & following feed reject with 401, while search works
      val unauthedCheck = BilibiliService.resource(grootHome = home, config = IO.pure(cfg)).use { svc =>
        val sdk = GraalCommandSdk(httpApp { BilibiliModule.routes(svc) })
        for
          unauthHist <- sdk.call("bilibili.history", Json.obj())
          _ = assertEquals(unauthHist.hcursor.get[Int]("status"), Right(401))
          unauthFoll <- sdk.call("bilibili.feed", Json.obj("source" -> Json.fromString("following")))
          _ = assertEquals(unauthFoll.hcursor.get[Int]("status"), Right(401))
        yield ()
      }

      // 2) Provision v24 Chromium Cookies DB and verify all 4 commands end-to-end
      val authedCheck = for
        _ <- IO.blocking {
          createChromeCookiesDb(
            home.resolve("chrome/instances/bilibili/profile/Default/Cookies"),
            metaVersion = 24,
            Vector((".bilibili.com", "SESSDATA", "vip-sessdata-value", true))
          )
        }
        _ <- BilibiliService.resource(grootHome = home, config = IO.pure(cfg)).use { svc =>
          val sdk = GraalCommandSdk(httpApp { BilibiliModule.routes(svc) })
          for
            // Search video (also exercises automatic WBI refresh after first -403 wbi error!)
            sRes <- sdk.call("bilibili.search", Json.obj("keyword" -> Json.fromString("雷神4")))
            _ = assertEquals(sRes.hcursor.get[Int]("status"), Right(200), sRes.noSpaces)
            sBody <- IO.fromEither(sRes.hcursor.downField("body").as[BilibiliSearchResult](using JsonModel[BilibiliSearchResult].decoder))
            _ = assert(sBody.authenticated)
            _ = assertEquals(sBody.items.size, 1)
            _ = assertEquals(sBody.items.head.bvid, Some("BV1x2S7zBEfq"))
            _ = assertEquals(sBody.items.head.title, "2022 雷神4：爱与雷霆")
            _ = assertEquals(sBody.items.head.durationSec, Some(10728L))
            _ = assertEquals(sBody.items.head.coverUrl, Some("https://i2.hdslb.com/thor4.jpg"))
            _ = assertEquals(sBody.items.head.playUrl, "https://www.bilibili.com/video/BV1x2S7zBEfq")
            _ = assert(navCalls.get() >= 2)

            // Search bangumi
            bRes <- sdk.call("bilibili.search", Json.obj("keyword" -> Json.fromString("芙莉莲"), "kind" -> Json.fromString("bangumi")))
            bBody <- IO.fromEither(bRes.hcursor.downField("body").as[BilibiliSearchResult](using JsonModel[BilibiliSearchResult].decoder))
            _ = assertEquals(bBody.items.head.seasonId, Some(102261L))
            _ = assertEquals(bBody.items.head.badge, Some("大会员"))
            _ = assertEquals(bBody.items.head.playUrl, "https://www.bilibili.com/bangumi/play/ss102261")

            // Video (UGC multi-part + millisecond progress conversion)
            vRes <- sdk.call("bilibili.video", Json.obj("id" -> Json.fromString("BV1x2S7zBEfq")))
            _ = assertEquals(vRes.hcursor.get[Int]("status"), Right(200), vRes.noSpaces)
            vBody <- IO.fromEither(vRes.hcursor.downField("body").as[BilibiliVideo](using JsonModel[BilibiliVideo].decoder))
            _ = assertEquals(vBody.progressSec, Some(5058L))
            _ = assertEquals(vBody.lastPlayPage, Some(1))
            _ = assertEquals(vBody.pages.size, 2)
            _ = assertEquals(vBody.pages(1).playUrl, "https://www.bilibili.com/video/BV1x2S7zBEfq?p=2")

            // Video (PGC movie season ss373496)
            pRes <- sdk.call("bilibili.video", Json.obj("id" -> Json.fromString("ss373496")))
            pBody <- IO.fromEither(pRes.hcursor.downField("body").as[BilibiliVideo](using JsonModel[BilibiliVideo].decoder))
            _ = assertEquals(pBody.kind, "pgc")
            _ = assertEquals(pBody.durationSec, 9037L)
            _ = assertEquals(pBody.progressSec, Some(125L))
            _ = assertEquals(pBody.pages.head.playUrl, "https://www.bilibili.com/bangumi/play/ep8890066")

            // History (with finished=-1 normalization + cursor)
            hRes <- sdk.call("bilibili.history", Json.obj("limit" -> Json.fromInt(10)))
            hBody <- IO.fromEither(hRes.hcursor.downField("body").as[BilibiliHistoryPage](using JsonModel[BilibiliHistoryPage].decoder))
            _ = assertEquals(hBody.items.size, 2)
            _ = assertEquals(hBody.items(0).progressSec, 5058L)
            _ = assert(!hBody.items(0).finished)
            _ = assert(hBody.items(1).finished)
            _ = assertEquals(hBody.items(1).progressSec, 9039L)
            _ = assertEquals(hBody.items(1).playUrl, "https://www.bilibili.com/bangumi/play/ep8890066")
            _ = assertEquals(hBody.nextCursor.map(_.max), Some(387731L))

            // Feeds: recommend, following, popular
            fRcmd <- sdk.call("bilibili.feed", Json.obj("source" -> Json.fromString("recommend")))
            rcmdBody <- IO.fromEither(fRcmd.hcursor.downField("body").as[BilibiliFeedPage](using JsonModel[BilibiliFeedPage].decoder))
            _ = assertEquals(rcmdBody.items.head.bvid, Some("BV1kGS4zXEYy"))
            _ = assertEquals(rcmdBody.items.head.reason, Some("已关注"))

            fFoll <- sdk.call("bilibili.feed", Json.obj("source" -> Json.fromString("following")))
            follBody <- IO.fromEither(fFoll.hcursor.downField("body").as[BilibiliFeedPage](using JsonModel[BilibiliFeedPage].decoder))
            _ = assert(follBody.hasMore)
            _ = assertEquals(follBody.nextOffset, Some("1287134117366857814"))
            _ = assertEquals(follBody.items.head.views, Some(12000L))
            _ = assertEquals(follBody.items.head.durationSec, Some(314L))

            fPop <- sdk.call("bilibili.feed", Json.obj("source" -> Json.fromString("popular")))
            popBody <- IO.fromEither(fPop.hcursor.downField("body").as[BilibiliFeedPage](using JsonModel[BilibiliFeedPage].decoder))
            _ = assertEquals(popBody.items.head.bvid, Some("BV1ui1ez1EmW"))
          yield ()
        }
      yield ()

      unauthedCheck *> authedCheck
    }
  }
