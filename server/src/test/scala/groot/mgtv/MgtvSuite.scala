package groot.mgtv

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import framework.model.JsonModel
import framework.rpcDsl.*
import groot.core.config.ConfigLoader
import groot.core.graaljs.GraalCommandSdk
import groot.core.kv.KvService
import io.circe.Json
import java.net.{InetSocketAddress, URLDecoder}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Base64
import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicInteger
import munit.CatsEffectSuite
import scala.jdk.CollectionConverters.*
import scala.util.Using

class MgtvSuite extends CatsEffectSuite:

  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory(Path.of("/tmp"), "groot-mgtv-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private def parseQueryMap(rawQuery: String): Map[String, String] =
    Option(rawQuery)
      .filter(_.nonEmpty)
      .toVector
      .flatMap(_.split("&"))
      .flatMap { pair =>
        val idx = pair.indexOf('=')
        if idx > 0 then
          Some(URLDecoder.decode(pair.substring(0, idx), UTF_8) -> URLDecoder.decode(pair.substring(idx + 1), UTF_8))
        else None
      }
      .toMap

  private def replyJson(
      ex: HttpExchange,
      status: Int,
      body: Json,
      extraHeaders: Vector[(String, String)] = Vector.empty
  ): Unit =
    val bytes = body.noSpaces.getBytes(UTF_8)
    ex.getResponseHeaders.add("Content-Type", "application/json; charset=utf-8")
    extraHeaders.foreach((k, v) => ex.getResponseHeaders.add(k, v))
    ex.sendResponseHeaders(status, bytes.length.toLong)
    val out = ex.getResponseBody
    out.write(bytes)
    out.close()

  test("MgtvConfig validation, search/v2 MD5 signature, tk2 encoding, URL parsing, duration parsing and QR encoder") {
    assertEquals(ConfigLoader.parseSection("", MgtvModule.config), Right(MgtvConfig()))
    assert(ConfigLoader.parseSection("""mgtv { pcwebHost = "ftp://bad" }""", MgtvModule.config).isLeft)
    assert(ConfigLoader.parseSection("""mgtv { timeout = "invalid" }""", MgtvModule.config).isLeft)

    // Reversed URL-safe Base64 tk2 round-trip
    val tk2 = MgtvCrypto.generateTk2("dev-123", 1798620000L)
    val decodedTk2 = new String(Base64.getUrlDecoder.decode(tk2.reverse), UTF_8)
    assertEquals(decodedTk2, "did=dev-123|pno=1030|ver=0.3.0301|clit=1798620000")

    // Search v2 MD5 signature determinism
    val signed = MgtvCrypto.signSearchParams(
      Map("q" -> "再见爱人", "pn" -> "1", "pc" -> "5", "src" -> "mgtv")
    ).toMap
    assert(signed.get("signature").exists(_.matches("^[0-9a-f]{32}$")))

    // Target parser
    assertEquals(
      MgtvCrypto.parseTarget("https://www.mgtv.com/b/796526/23632399.html?fpa=se"),
      Right(ParsedMgtvTarget.Episode(Some("796526"), "23632399"))
    )
    assertEquals(
      MgtvCrypto.parseTarget("https://www.mgtv.com/h/796526.html"),
      Right(ParsedMgtvTarget.Collection("796526"))
    )
    assertEquals(
      MgtvCrypto.parseTarget("cid:796526"),
      Right(ParsedMgtvTarget.Collection("796526"))
    )
    assertEquals(
      MgtvCrypto.parseTarget("23632399"),
      Right(ParsedMgtvTarget.NumericId("23632399"))
    )
    assert(MgtvCrypto.parseTarget("https://www.iqiyi.com/v_123.html").isLeft)

    // Duration parser
    assertEquals(MgtvCrypto.parseDurationSec("68:28"), 4108L)
    assertEquals(MgtvCrypto.parseDurationSec("110:40"), 6640L)
    assertEquals(MgtvCrypto.parseDurationSec("01:02:03"), 3723L)
    assertEquals(MgtvCrypto.parseDurationSec("4026"), 4026L)

    // QR code matrix, UTF-8 half-block art & PNG header check
    val sampleQrUrl =
      "https://oauth.mgtv.com/2.0/multicode_login?uid=cba649e966a9362089d0e28b355144ad&from=pcweb&mac=&deviceid=&pic_use=multi&src=mgtv&abroad=0"
    val matOpt = MgtvCrypto.encodeQrMatrix(sampleQrUrl)
    assert(matOpt.isDefined)
    assertEquals(matOpt.get.length, 45) // Version 7 = 17 + 4*7 = 45
    assert(MgtvCrypto.renderQrTextToUtf8(sampleQrUrl).exists(_.contains("█")))
    val pngOpt = MgtvCrypto.renderQrTextToPng(sampleQrUrl)
    assert(pngOpt.exists(b => b.length > 100 && (b(0) & 0xff) == 0x89 && b(1) == 'P' && b(2) == 'N' && b(3) == 'G'))
  }

  test("MgtvModule end-to-end: CLI-only QR login, search/v2 filtering, trailer exclusion, watch-history resume, feed, VIP 1080P HLS stream & logout") {
    val qrPolls = new AtomicInteger(0)

    val serverResource: Resource[IO, HttpServer] = Resource.make(
      IO.blocking {
        val srv = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
        srv.setExecutor(Executors.newVirtualThreadPerTaskExecutor())

        def hasVipAuth(ex: HttpExchange): Boolean =
          val q = parseQueryMap(ex.getRequestURI.getRawQuery)
          val cookie = Option(ex.getRequestHeaders.getFirst("Cookie")).getOrElse("")
          q.get("ticket").contains("VIPTICKET888") || cookie.contains("HDCN=VIPTICKET888")

        // 1. Passport QR endpoints
        srv.createContext("/GetMultiPic", ex => {
          replyJson(
            ex,
            200,
            Json.obj(
              "code" -> Json.fromInt(200),
              "msg" -> Json.fromString("操作成功"),
              "data" -> Json.obj(
                "rcode" -> Json.fromString("rcode_test_001"),
                "url" -> Json.fromString("https://oauth.mgtv.com/2.0/multicode_login?uid=rcode_test_001&from=pcweb&src=mgtv&abroad=0")
              )
            )
          )
        })

        srv.createContext("/GetQrcodeResult", ex => {
          val step = qrPolls.incrementAndGet()
          if step == 1 then
            replyJson(ex, 200, Json.obj("code" -> Json.fromInt(203), "msg" -> Json.fromString("未扫码登录")))
          else if step == 2 then
            replyJson(ex, 200, Json.obj("code" -> Json.fromInt(204), "msg" -> Json.fromString("已扫码待确认")))
          else
            replyJson(
              ex,
              200,
              Json.obj(
                "code" -> Json.fromInt(200),
                "msg" -> Json.fromString("登录成功"),
                "data" -> Json.obj(
                  "uuid" -> Json.fromString("mg_uid_7788"),
                  "ticket" -> Json.fromString("VIPTICKET888"),
                  "nickname" -> Json.fromString("芒果客厅会员"),
                  "avatar" -> Json.fromString("""{"l":"https://img.hitv.com/avatar_large.jpg"}"""),
                  "vipinfo" -> Json.obj("type" -> Json.fromInt(2))
                )
              )
            )
        })

        srv.createContext("/setCookie", ex => {
          replyJson(
            ex,
            200,
            Json.obj(
              "code" -> Json.fromInt(200),
              "data" -> Json.obj("uid" -> Json.fromString("mg_uid_7788"), "isvip" -> Json.fromInt(1))
            ),
            extraHeaders = Vector(
              "Set-Cookie" -> "HDCN=VIPTICKET888; Path=/; Domain=.mgtv.com",
              "Set-Cookie" -> "PCTOKEN=pctok_999; Path=/; Domain=.mgtv.com",
              "Set-Cookie" -> "uuid=mg_uid_7788; Path=/; Domain=.mgtv.com"
            )
          )
        })

        srv.createContext("/user/get_login_user", ex => {
          if hasVipAuth(ex) then
            replyJson(
              ex,
              200,
              Json.obj(
                "code" -> Json.fromInt(200),
                "data" -> Json.obj(
                  "uid" -> Json.fromString("mg_uid_7788"),
                  "nickname" -> Json.fromString("芒果客厅会员"),
                  "isvip" -> Json.fromInt(1),
                  "vip_id" -> Json.fromInt(2),
                  "avatar" -> Json.obj("l" -> Json.fromString("https://img.hitv.com/avatar_large.jpg"))
                )
              )
            )
          else
            replyJson(ex, 200, Json.obj("code" -> Json.fromInt(1001), "msg" -> Json.fromString("未登录")))
        })

        // 2. Search v2 (validates signature presence, returns multi-season program + external iqiyi item that must be filtered out)
        srv.createContext("/pc/search/v2", ex => {
          val q = parseQueryMap(ex.getRequestURI.getRawQuery)
          val withoutSig = q - "signature"
          val expectedSig = MgtvCrypto.signSearchParams(withoutSig).toMap.getOrElse("signature", "")
          if !q.get("signature").contains(expectedSig) then
            replyJson(ex, 401, Json.obj("code" -> Json.fromInt(401), "msg" -> Json.fromString("invalid signature")))
          else
            replyJson(
              ex,
              200,
              Json.obj(
                "code" -> Json.fromInt(200),
                "data" -> Json.obj(
                  "totalHits" -> Json.fromInt(3),
                  "contents" -> Json.arr(
                    Json.obj(
                      "type" -> Json.fromString("program"),
                      "data" -> Json.obj(
                        "yearList" -> Json.arr(
                          Json.obj(
                            "year" -> Json.fromString("2025"),
                            "title" -> Json.fromString("<em>再见爱人</em> 第五季"),
                            "story" -> Json.fromString("婚姻纪实观察真人秀"),
                            "desc" -> Json.arr(Json.obj("label" -> Json.fromString("类型"), "text" -> Json.fromString("综艺"))),
                            "sourceList" -> Json.arr(
                              Json.obj(
                                "source" -> Json.fromString("imgo"),
                                "url" -> Json.fromString("//www.mgtv.com/h/796526.html?fpa=se"),
                                "vid" -> Json.fromString("24015754"),
                                "videoList" -> Json.arr(
                                  Json.obj(
                                    "vid" -> Json.fromString("24015754"),
                                    "url" -> Json.fromString("//www.mgtv.com/b/796526/24015754.html"),
                                    "rightCorner" -> Json.obj("text" -> Json.fromString("VIP"))
                                  )
                                )
                              )
                            )
                          )
                        )
                      )
                    ),
                    // External platform aggregator result -> MUST be skipped!
                    Json.obj(
                      "type" -> Json.fromString("movie"),
                      "data" -> Json.obj(
                        "title" -> Json.fromString("站外聚合片"),
                        "sourceList" -> Json.arr(
                          Json.obj("source" -> Json.fromString("iqiyi"), "url" -> Json.fromString("http://www.iqiyi.com/v_xxx.html"))
                        )
                      )
                    )
                  )
                )
              )
            )
        })

        // 3. Video info & Episode list (includes a 58s preview trailer with isIntact='3' that must be excluded by default)
        srv.createContext("/video/info", ex => {
          val q = parseQueryMap(ex.getRequestURI.getRawQuery)
          val cid = q.get("cid").orElse(Option.when(q.get("vid").exists(Set("23632399", "23632403")))("796526"))
          cid match
            case Some("796526") =>
              replyJson(
                ex,
                200,
                Json.obj(
                  "code" -> Json.fromInt(200),
                  "data" -> Json.obj(
                    "info" -> Json.obj(
                      "clipId" -> Json.fromString("796526"),
                      "videoId" -> Json.fromString(q.getOrElse("vid", "23632399")),
                      "clipName" -> Json.fromString("再见爱人 第五季"),
                      "title" -> Json.fromString("再见爱人 第五季"),
                      "videoName" -> Json.fromString("第1期上：催更团集结"),
                      "fstlvlType" -> Json.fromString("综艺"),
                      "time" -> Json.fromString("68:28"),
                      "clipImage" -> Json.fromString("https://0img.hitv.com/cover.jpg"),
                      "detail" -> Json.obj(
                        "updateInfo" -> Json.fromString("全13期"),
                        "story" -> Json.fromString("18天房车纪实旅行")
                      )
                    )
                  )
                )
              )
            case _ =>
              replyJson(ex, 200, Json.obj("code" -> Json.fromInt(404), "msg" -> Json.fromString("视频不存在"), "data" -> Json.obj()))
        })

        srv.createContext("/episode/list", ex => {
          replyJson(
            ex,
            200,
            Json.obj(
              "code" -> Json.fromInt(200),
              "data" -> Json.obj(
                "total" -> Json.fromInt(3),
                "total_page" -> Json.fromInt(1),
                "list" -> Json.arr(
                  Json.obj(
                    "video_id" -> Json.fromString("23632399"),
                    "clip_id" -> Json.fromString("796526"),
                    "t1" -> Json.fromString("1"),
                    "t2" -> Json.fromString("第1期上：催更团集结"),
                    "t3" -> Json.fromString("再见爱人第五季 第1期上"),
                    "time" -> Json.fromString("68:28"),
                    "isvip" -> Json.fromString("0"),
                    "isIntact" -> Json.fromString("1"),
                    "url" -> Json.fromString("/b/796526/23632399.html")
                  ),
                  // 58s trailer (isIntact = 3, corner = 预) -> filtered out when includeExtras=false!
                  Json.obj(
                    "video_id" -> Json.fromString("23632400"),
                    "clip_id" -> Json.fromString("796526"),
                    "t1" -> Json.fromString("2"),
                    "t2" -> Json.fromString("下期预告"),
                    "t3" -> Json.fromString("再见爱人第五季 预告"),
                    "time" -> Json.fromString("00:58"),
                    "isvip" -> Json.fromString("0"),
                    "isIntact" -> Json.fromString("3"),
                    "corner" -> Json.arr(Json.obj("font" -> Json.fromString("预"))),
                    "url" -> Json.fromString("/b/796526/23632400.html")
                  ),
                  Json.obj(
                    "video_id" -> Json.fromString("23632403"),
                    "clip_id" -> Json.fromString("796526"),
                    "t1" -> Json.fromString("2"),
                    "t2" -> Json.fromString("第1期中：体检垫底遭惩罚"),
                    "t3" -> Json.fromString("再见爱人第五季 第1期中"),
                    "time" -> Json.fromString("72:37"),
                    "isvip" -> Json.fromString("1"),
                    "isIntact" -> Json.fromString("1"),
                    "url" -> Json.fromString("/b/796526/23632403.html")
                  )
                )
              )
            )
          )
        })

        // 4. Cloud watch history
        srv.createContext("/playHistory/v2/get", ex => {
          if !hasVipAuth(ex) then
            replyJson(ex, 200, Json.obj("code" -> Json.fromInt(1001), "msg" -> Json.fromString("未登录")))
          else
            replyJson(
              ex,
              200,
              Json.obj(
                "code" -> Json.fromInt(200),
                "data" -> Json.obj(
                  "playList" -> Json.arr(
                    Json.obj(
                      "pType" -> Json.fromInt(3),
                      "pid" -> Json.fromString("796526"),
                      "vid" -> Json.fromString("23632403"),
                      "vName" -> Json.fromString("再见爱人第五季 第1期中"),
                      "watchTime" -> Json.fromLong(615L),
                      "duration" -> Json.fromLong(4357L),
                      "nextVid" -> Json.fromString("23608942"),
                      "updateTime" -> Json.fromLong(1798620000L)
                    )
                  )
                )
              )
            )
        })

        // 5. Channel feed (pianku)
        srv.createContext("/rider/list/pcweb/v3", ex => {
          replyJson(
            ex,
            200,
            Json.obj(
              "code" -> Json.fromInt(200),
              "data" -> Json.obj(
                "hasMore" -> Json.fromBoolean(true),
                "hitDocs" -> Json.arr(
                  Json.obj(
                    "title" -> Json.fromString("你好，星期六 2026"),
                    "clipId" -> Json.fromString("822501"),
                    "playPartId" -> Json.fromString("24905932"),
                    "updateInfo" -> Json.fromString("2026-12-27期"),
                    "rightCorner" -> Json.obj("text" -> Json.fromString("VIP")),
                    "img" -> Json.fromString("https://1img.hitv.com/hi6.jpg")
                  )
                )
              )
            )
          )
        })

        // 6. Stream resolution: player/video -> player/getSource -> /vod/dispatch -> /video/title
        srv.createContext("/player/video", ex => {
          val q = parseQueryMap(ex.getRequestURI.getRawQuery)
          val vid = q.getOrElse("video_id", "")
          val isVipEp = vid == "23632403"
          replyJson(
            ex,
            200,
            Json.obj(
              "code" -> Json.fromInt(200),
              "data" -> Json.obj(
                "atc" -> Json.obj("pm2" -> Json.fromString(s"pm2_for_$vid")),
                "info" -> Json.obj(
                  "title" -> Json.fromString(if isVipEp then "再见爱人第五季 第1期中" else "再见爱人第五季 第1期上"),
                  "collection_id" -> Json.fromString("796526"),
                  "duration" -> Json.fromString(if isVipEp then "4357" else "4108"),
                  "isvip" -> Json.fromString(if isVipEp then "1" else "0")
                )
              )
            )
          )
        })

        srv.createContext("/player/getSource", ex => {
          val q = parseQueryMap(ex.getRequestURI.getRawQuery)
          val vid = q.getOrElse("video_id", "")
          val vipAuthed = hasVipAuth(ex)
          val port = srv.getAddress.getPort
          val domain = s"http://127.0.0.1:$port"
          if !q.get("src").contains("mgtv") || !q.get("abroad").contains("0") then
            replyJson(ex, 200, Json.obj("code" -> Json.fromInt(40005), "msg" -> Json.fromString("因版权限制, 该视频暂不提供本国家/地区播放")))
          else if vid == "23632403" && !vipAuthed then
            // Unauthenticated on VIP-only episode: streams exist with vip=1 and empty url
            replyJson(
              ex,
              200,
              Json.obj(
                "code" -> Json.fromInt(200),
                "data" -> Json.obj(
                  "stream_domain" -> Json.arr(Json.fromString(domain)),
                  "stream" -> Json.arr(
                    Json.obj("name" -> Json.fromString("超清"), "def" -> Json.fromString("3"), "vip" -> Json.fromString("1"), "url" -> Json.fromString("")),
                    Json.obj("name" -> Json.fromString("蓝光"), "def" -> Json.fromString("4"), "vip" -> Json.fromString("1"), "url" -> Json.fromString(""))
                  )
                )
              )
            )
          else
            val fhdUrl = if vipAuthed then s"/vod/dispatch?vid=$vid&q=1080p" else ""
            replyJson(
              ex,
              200,
              Json.obj(
                "code" -> Json.fromInt(200),
                "data" -> Json.obj(
                  "stream_domain" -> Json.arr(Json.fromString(domain)),
                  "stream" -> Json.arr(
                    Json.obj(
                      "name" -> Json.fromString("超清"),
                      "standardName" -> Json.fromString("720P"),
                      "def" -> Json.fromString("3"),
                      "vip" -> Json.fromString("0"),
                      "videoFormat" -> Json.fromString("H264"),
                      "filebitrate" -> Json.fromString("850"),
                      "url" -> Json.fromString(s"/vod/dispatch?vid=$vid&q=720p")
                    ),
                    Json.obj(
                      "name" -> Json.fromString("蓝光"),
                      "standardName" -> Json.fromString("1080P SDR"),
                      "def" -> Json.fromString("4"),
                      "vip" -> Json.fromString("1"),
                      "videoFormat" -> Json.fromString("H264"),
                      "filebitrate" -> Json.fromString("1650"),
                      "url" -> Json.fromString(fhdUrl)
                    )
                  )
                )
              )
            )
        })

        srv.createContext("/vod/dispatch", ex => {
          val q = parseQueryMap(ex.getRequestURI.getRawQuery)
          val port = srv.getAddress.getPort
          val target =
            if q.get("sub").contains("1") then s"http://127.0.0.1:$port/cdn/${q.getOrElse("vid", "0")}.srt"
            else s"http://127.0.0.1:$port/cdn/${q.getOrElse("vid", "0")}-${q.getOrElse("q", "720p")}.m3u8"
          replyJson(ex, 200, Json.obj("status" -> Json.fromString("ok"), "info" -> Json.fromString(target)))
        })

        srv.createContext("/video/title", ex => {
          val q = parseQueryMap(ex.getRequestURI.getRawQuery)
          val vid = q.getOrElse("videoId", "")
          replyJson(
            ex,
            200,
            Json.obj(
              "code" -> Json.fromInt(200),
              "data" -> Json.obj(
                "title" -> Json.arr(
                  Json.obj(
                    "name" -> Json.fromString("简体中文"),
                    "captionSimpleName" -> Json.fromString("zh"),
                    "url" -> Json.fromString(s"/vod/dispatch?vid=$vid&sub=1")
                  )
                )
              )
            )
          )
        })

        srv.start()
        srv
      }
    )(srv => IO.blocking(srv.stop(0)))

    (tempDir, serverResource).tupled.use { (dir, srv) =>
      val base = s"http://127.0.0.1:${srv.getAddress.getPort}"
      val cfg = MgtvConfig(
        pcwebHost = base,
        searchHost = base,
        nucHost = base,
        piankuHost = base,
        historyHost = base
      )

      (for
        kv <- KvService.resource(dir)
        svc <- MgtvService.resource(
          kv = kv,
          grootHome = dir,
          config = IO.pure(cfg),
          clockEpochMs = IO.pure(1_798_620_000_000L)
        )
      yield (kv, svc)).use { (kv, svc) =>
        val app = httpApp {
          openapi {
            endpoint("/openapi.json")
            info { title("Test"); version("1.0") }
          }
          MgtvModule.routes(svc)
        }
        val sdk = GraalCommandSdk(app)

        for
          // 1. CLI-only exposure check: login & logout must NOT be exposed on GraalJS SDK
          loginMissing <- sdk.call("mgtv.login", Json.obj()).attempt
          _ = assert(loginMissing.isLeft, "mgtv.login must be CLI-only and hidden from GraalJS")
          logoutMissing <- sdk.call("mgtv.logout", Json.obj()).attempt
          _ = assert(logoutMissing.isLeft, "mgtv.logout must be CLI-only and hidden from GraalJS")

          // 2. Unauthenticated search (filters out iqiyi), feed, free 720P stream, and 403 on VIP-only episode
          who0 <- svc.whoami
          _ = assertEquals(who0.authenticated, false)
          sRes <- svc.search("再见爱人", page = 1, limit = 10)
          _ = assertEquals(sRes.items.size, 1)
          _ = assertEquals(sRes.items.head.title, "再见爱人 第五季")
          _ = assertEquals(sRes.items.head.cid, Some("796526"))
          _ = assertEquals(sRes.items.head.vipBadge, Some("VIP"))

          feedRes <- svc.feed(MgtvChannel.variety, MgtvFeedSort.hot, page = 1, limit = 10)
          _ = assertEquals(feedRes.items.size, 1)
          _ = assertEquals(feedRes.items.head.cid, Some("822501"))

          freeStream <- svc.stream(List("23632399"), None)
          _ = assertEquals(freeStream.streams.head.quality, MgtvVideoQuality.qhd)
          _ = assert(freeStream.streams.head.url.endsWith("/cdn/23632399-720p.m3u8"))
          _ = assertEquals(freeStream.streams.head.subtitles.map(_.lang), Vector("zh"))

          vipBlocked <- sdk.call("mgtv.stream", Json.obj("ids" -> Json.arr(Json.fromString("23632403"))))
          _ = assertEquals(vipBlocked.hcursor.get[Int]("status"), Right(403))
          _ = assertEquals(vipBlocked.hcursor.downField("body").get[String]("code"), Right("mgtv_vip_required"))

          // 3. Complete terminal QR login SSE flow -> persists cookies & ticket to KV mgtv:state
          sse <- svc.login
          lines <- sse.events.compile.toVector
          _ = assert(lines.exists(_.contains("已扫码")), s"Expected scanned message in $lines")
          _ = assert(lines.last.contains("芒果客厅会员"), s"Expected login confirmation in $lines")
          savedKv <- kv.decodeJson[StoredMgtvState](MgtvService.StateKey).map(_.flatMap(_.toOption))
          _ = assert(savedKv.flatMap(_.credentials).exists(c => c.uuid == "mg_uid_7788" && c.cookies.contains("HDCN")))

          // 4. Logged-in whoami, VIP 1080P fhd stream, history, and video (excluding 58s trailer & matching resume progress)
          who1 <- svc.whoami
          _ = assertEquals(who1.authenticated, true)
          _ = assertEquals(who1.nickname, Some("芒果客厅会员"))
          _ = assertEquals(who1.isVip, true)

          vipStreamRes <- sdk.call("mgtv.stream", Json.obj("ids" -> Json.arr(Json.fromString("23632403"))))
          _ = assertEquals(vipStreamRes.hcursor.get[Int]("status"), Right(200), vipStreamRes.noSpaces)
          vipStream <- IO.fromEither(
            vipStreamRes.hcursor.downField("body").as[MgtvStreamResult](using JsonModel[MgtvStreamResult].decoder)
          )
          _ = assertEquals(vipStream.streams.head.quality, MgtvVideoQuality.fhd)
          _ = assert(vipStream.streams.head.url.endsWith("/cdn/23632403-1080p.m3u8"))

          hist <- svc.history(limit = 10, unfinishedOnly = false)
          _ = assertEquals(hist.items.size, 1)
          _ = assertEquals(hist.items.head.watchSec, 615L)

          vidDetail <- svc.video("cid:796526", includeExtras = false)
          _ = assertEquals(vidDetail.episodes.map(_.vid), Vector("23632399", "23632403"))
          _ = assertEquals(vidDetail.lastPlayVid, Some("23632403"))
          _ = assertEquals(vidDetail.lastPlayIndex, Some(2))
          _ = assertEquals(vidDetail.progressSec, Some(615L))

          // 5. Logout clears credentials while keeping deviceId
          out <- svc.logout
          _ = assert(out.loggedOut)
          whoAfter <- svc.whoami
          _ = assertEquals(whoAfter.authenticated, false)
        yield ()
      }
    }
  }
