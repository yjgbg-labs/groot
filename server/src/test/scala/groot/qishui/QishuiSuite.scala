package groot.qishui

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import framework.model.JsonModel
import framework.rpcDsl.*
import framework.validation.Validator
import groot.core.graaljs.GraalCommandSdk
import groot.core.kv.KvService
import groot.decide.{DecideChoiceRequest, DecideChoiceResult, DecideOptionScore}
import groot.mpv.MpvPlayRequest
import io.circe.Json
import io.circe.parser.parse as parseJson
import java.io.ByteArrayOutputStream
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.security.{KeyFactory, Signature}
import java.security.spec.X509EncodedKeySpec
import java.util.Base64
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.atomic.AtomicInteger
import munit.CatsEffectSuite
import scala.jdk.CollectionConverters.*
import scala.util.Using

class QishuiSuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory("groot-qishui-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private final class RecordingPlayerBridge extends QishuiPlayerBridge:
    val calls = new CopyOnWriteArrayList[(MpvPlayRequest, Vector[Map[String, String]])]()
    override def playQueue(req: MpvPlayRequest, itemOptions: Vector[Map[String, String]]): IO[Unit] = IO {
      val _ = calls.add((req, itemOptions))
    }

  // Real verified Qishui spade_a token from live Car /feed/song-tab/
  private val SampleSpadeA = "nLwSy2mFIchrghHJXIUX+VqAIsxotBLkbZ0RzG6BPNG8rfRoaA=="

  /** Extracts SubjectPublicKeyInfo from a PEM PKCS#10 CSR and mints a minimal valid DER X.509 v1 certificate. */
  private def mintSelfSignedCertPemFromCsrB64(csrB64: String, privPem: String): String =
    val csrPem = new String(Base64.getDecoder.decode(csrB64), UTF_8)
    val csrDer = Base64.getDecoder.decode(
      csrPem.linesIterator.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("-----")).mkString
    )
    // Locate standard P-256 SPKI header (30 59 30 13 06 07 2a 86 48 ce 3d 02 01 06 08 2a 86 48 ce 3d 03 01 07 03 42 00)
    val p256Header = Array[Byte](
      0x30, 0x59, 0x30, 0x13, 0x06, 0x07, 0x2a, 0x86.toByte, 0x48, 0xce.toByte, 0x3d, 0x02, 0x01,
      0x06, 0x08, 0x2a, 0x86.toByte, 0x48, 0xce.toByte, 0x3d, 0x03, 0x01, 0x07, 0x03, 0x42, 0x00
    )
    val idx = csrDer.indexOfSlice(p256Header)
    assert(idx >= 0, "Expected P-256 SPKI in PKCS#10 CSR")
    val spki = java.util.Arrays.copyOfRange(csrDer, idx, idx + 91)

    def der(tag: Int, parts: Array[Byte]*): Array[Byte] =
      val len = parts.foldLeft(0)(_ + _.length)
      val out = new ByteArrayOutputStream(len + 6)
      out.write(tag & 0xff)
      if len < 128 then out.write(len)
      else if len < 256 then { out.write(0x81); out.write(len) }
      else { out.write(0x82); out.write((len >>> 8) & 0xff); out.write(len & 0xff) }
      parts.foreach(out.write)
      out.toByteArray

    val algId = der(0x30, der(0x06, Array[Byte](0x2a, 0x86.toByte, 0x48, 0xce.toByte, 0x3d, 0x04, 0x03, 0x02)))
    val cn = der(0x30, der(0x31, der(0x30, der(0x06, Array[Byte](0x55, 0x04, 0x03)), der(0x0c, "bd-ticket-guard".getBytes(UTF_8)))))
    val validity = der(
      0x30,
      der(0x17, "260101000000Z".getBytes(UTF_8)),
      der(0x17, "351231235959Z".getBytes(UTF_8))
    )
    val tbs = der(0x30, der(0x02, Array[Byte](0x01)), algId, cn, validity, cn, spki)
    val priv = QishuiCrypto.parsePrivateKeyPem(privPem)
    val sig = Signature.getInstance("SHA256withECDSA")
    sig.initSign(priv)
    sig.update(tbs)
    val certDer = der(0x30, tbs, algId, der(0x03, Array[Byte](0x00) ++ sig.sign()))
    val b64 = Base64.getEncoder.encodeToString(certDer).grouped(64).mkString("\n")
    s"-----BEGIN CERTIFICATE-----\n$b64\n-----END CERTIFICATE-----\n"

  test("QishuiConfig validates URLs, mpvName, durations, and bounds") {
    assert(Validator[QishuiConfig].validate(QishuiConfig()).isRight)
    assert(Validator[QishuiConfig].validate(QishuiConfig(openDouyinHost = "ftp://bad")).isLeft)
    assert(Validator[QishuiConfig].validate(QishuiConfig(defaultMpvName = "-invalid")).isLeft)
    assert(Validator[QishuiConfig].validate(QishuiConfig(timeout = "not-a-duration")).isLeft)
    assert(Validator[QishuiConfig].validate(QishuiConfig(maxResponseBytes = 1024)).isLeft)
  }

  test("QishuiCrypto decodes real spade_a CENC key, generates valid ECDSA P-256 CSR, and signs ticket-guard headers") {
    val decoded = QishuiCrypto.decodeSpadeKey(SampleSpadeA)
    assert(decoded.isDefined, "Expected valid 32-hex key from real spade_a")
    assertEquals(decoded.get.length, 32)
    assert(decoded.get.forall(c => (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')))
    assertEquals(QishuiCrypto.decodeSpadeKey(""), None)
    assertEquals(QishuiCrypto.decodeSpadeKey("not-base64!!!"), None)

    val guard = QishuiCrypto.createGuard()
    val pubKey = KeyFactory.getInstance("EC").generatePublic(new X509EncodedKeySpec(guard.publicKeySpki))
    val certPem = mintSelfSignedCertPemFromCsrB64(guard.csrBase64, guard.privateKeyPem)
    val serverHeaderObj = Json.obj(
      "ticket" -> Json.fromString("tok_car_123"),
      "ts_sign" -> Json.fromString("ts_sig_456"),
      "client_cert" -> Json.fromString(certPem)
    ).noSpaces
    val serverHeaderB64 = Base64.getEncoder.encodeToString(serverHeaderObj.getBytes(UTF_8))

    val parsedGuard = QishuiCrypto.readServerGuard(Some(serverHeaderB64), expectedSpki = Some(guard.publicKeySpki))
    assert(parsedGuard.isRight, s"Expected Right, got $parsedGuard")
    val sg = parsedGuard.toOption.get
    assertEquals(sg.ticket, "tok_car_123")

    val cred = StoredQishuiCredentials(
      ticket = sg.ticket,
      guardKeyPem = guard.privateKeyPem,
      guardCert = sg.guardCert,
      guardTsSign = sg.guardTsSign,
      accessCode = "ac_1",
      openId = "oid_1",
      expiresAtEpochMs = 1_900_000_000_000L,
      userId = "88001"
    )
    val hdrs = QishuiCrypto.guardHeaders(cred, "/me/info/", timestampEpochSec = 1798620000L)
    assertEquals(hdrs("access-token"), "tok_car_123")
    val clientDataJson = parseJson(new String(Base64.getDecoder.decode(hdrs("bd-ticket-guard-client-data")), UTF_8)).toOption.get
    val reqSignB64 = clientDataJson.hcursor.get[String]("req_sign").toOption.get
    val verifier = Signature.getInstance("SHA256withECDSA")
    verifier.initVerify(pubKey)
    verifier.update("ticket=tok_car_123&path=/api/luna/v1/platform/me/info/&timestamp=1798620000".getBytes(UTF_8))
    assert(verifier.verify(Base64.getDecoder.decode(reqSignB64)), "ECDSA P-256 signature verification failed")

    val lrc = QishuiService.convertQishuiLyricToLrc("[12500,3200]<0,400,0>拦<400,500,0>路<900,600,0>雨<1500,800,0>偏似雪花")
    assertEquals(lrc, Some("[00:12.50]拦路雨偏似雪花"))

    // Verify non-integer-scaled 256x256 Version-14 (73x73) QR PNG snaps to 73x73 (79 visible cols with pad=3, 40 lines)
    val img = new java.awt.image.BufferedImage(256, 256, java.awt.image.BufferedImage.TYPE_INT_RGB)
    for y <- 0 until 256; x <- 0 until 256 do img.setRGB(x, y, 0xffffff)
    val dim = 73
    val span = 231.0
    val minCoord = 13
    def drawFinder(modR0: Int, modC0: Int): Unit =
      for r <- 0 until 7; c <- 0 until 7 do
        val dark = r == 0 || r == 6 || c == 0 || c == 6 || (r >= 2 && r <= 4 && c >= 2 && c <= 4)
        if dark then
          val x0 = minCoord + math.floor( (modC0 + c) * span / dim ).toInt
          val x1 = minCoord + math.floor( (modC0 + c + 1) * span / dim ).toInt
          val y0 = minCoord + math.floor( (modR0 + r) * span / dim ).toInt
          val y1 = minCoord + math.floor( (modR0 + r + 1) * span / dim ).toInt
          for py <- y0 until y1.min(256); px <- x0 until x1.min(256) do img.setRGB(px, py, 0x000000)
    drawFinder(0, 0)
    drawFinder(0, dim - 7)
    drawFinder(dim - 7, 0)
    img.setRGB(13 + 230, 13 + 230, 0x000000)
    val pngOut = new ByteArrayOutputStream()
    javax.imageio.ImageIO.write(img, "png", pngOut)
    val qrRendered = QishuiCrypto.renderQrPngToUtf8(pngOut.toByteArray)
    assert(qrRendered.isDefined)
    val qrRows = qrRendered.get.linesIterator.toVector
    assertEquals(qrRows.size, 40) // (73 + 6 + 1) / 2 = 40 half-block rows
    val strippedFirst = qrRows.head.replaceAll("\u001b\\[[0-9;]*m", "")
    assertEquals(strippedFirst.length, 79) // 73 + 3*2 = 79 columns (never 74+6=80!)
  }

  test("QishuiService supports Car QR login, search, feed, modes, playlists/liked, recent, like, and CENC lossless play via mpv") {
    val qrPollCounter = new AtomicInteger(0)
    val helperGuardForServerCert = QishuiCrypto.createGuard()
    val serverResource = Resource.make(
      IO.blocking {
        val srv = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
        def replyJson(ex: HttpExchange, status: Int, body: Json, extraHeaders: Map[String, String] = Map.empty): Unit =
          val bytes = body.noSpaces.getBytes(UTF_8)
          ex.getResponseHeaders.set("Content-Type", "application/json; charset=utf-8")
          extraHeaders.foreach((k, v) => ex.getResponseHeaders.set(k, v))
          ex.sendResponseHeaders(status, bytes.length.toLong)
          val os = ex.getResponseBody
          os.write(bytes)
          os.close()

        def readBodyJson(ex: HttpExchange): Json =
          val raw = new String(ex.getRequestBody.readAllBytes(), UTF_8)
          parseJson(raw).getOrElse(Json.obj())

        def requireClientToken(ex: HttpExchange)(onOk: Json => Unit): Unit =
          val tok = Option(ex.getRequestHeaders.getFirst("access-token")).getOrElse("")
          if tok != "anon_client_tok" then
            // Real Douyin Car Open Platform rejects bd-ticket-guard on catalog/stream routes with err_no=28001003
            replyJson(ex, 200, Json.obj("err_no" -> Json.fromInt(28001003), "message" -> Json.fromString("scope unauthorized for ticket")))
          else
            onOk(readBodyJson(ex))

        def sampleTrackEntity(
            id: String,
            name: String,
            artist: String,
            port: Int,
            svipOnly: Boolean = false,
            userIdOpt: Option[String] = Some("998877"),
            includePlayerInfo: Boolean = true
        ): Json =
          val fullVmStr = Json.obj(
            "status" -> Json.fromInt(10),
            "video_duration" -> Json.fromDoubleOrNull(259.13),
            "video_list" -> Json.arr(
              Json.obj(
                "main_url" -> Json.fromString(s"http://127.0.0.1:$port/cdn/$id-high.m4a"),
                "video_meta" -> Json.obj("quality" -> Json.fromString("highest"), "bitrate" -> Json.fromLong(260000L), "codec_type" -> Json.fromString("aac")),
                "encrypt_info" -> Json.obj("encrypt" -> Json.fromBoolean(true), "spade_a" -> Json.fromString(SampleSpadeA), "encryption_method" -> Json.fromString("cenc-aes-ctr"))
              ),
              Json.obj(
                "main_url" -> Json.fromString(s"http://127.0.0.1:$port/cdn/$id-lossless.mp4"),
                "video_meta" -> Json.obj("quality" -> Json.fromString("lossless"), "bitrate" -> Json.fromLong(1420000L), "codec_type" -> Json.fromString("flac")),
                "encrypt_info" -> Json.obj("encrypt" -> Json.fromBoolean(true), "spade_a" -> Json.fromString(SampleSpadeA), "encryption_method" -> Json.fromString("cenc-aes-ctr"))
              )
            )
          ).noSpaces
          val previewVmStr = Json.obj(
            "status" -> Json.fromInt(10),
            "video_duration" -> Json.fromDoubleOrNull(60.0),
            "video_list" -> Json.arr(
              Json.obj(
                "main_url" -> Json.fromString(s"http://127.0.0.1:$port/cdn/$id-preview60s.m4a"),
                "video_meta" -> Json.obj("quality" -> Json.fromString("highest"), "bitrate" -> Json.fromLong(260000L), "codec_type" -> Json.fromString("aac")),
                "encrypt_info" -> Json.obj("encrypt" -> Json.fromBoolean(true), "spade_a" -> Json.fromString(SampleSpadeA), "encryption_method" -> Json.fromString("cenc-aes-ctr"))
              )
            )
          ).noSpaces
          val unlockedFull = !svipOnly || userIdOpt.contains("998877")
          val playerInfoJson =
            if !includePlayerInfo then Json.obj()
            else if unlockedFull then
              Json.obj(
                "full" -> Json.obj(
                  "bit_rates" -> Json.arr(
                    Json.obj("quality" -> Json.fromString("highest"), "br" -> Json.fromLong(260000L)),
                    Json.obj("quality" -> Json.fromString("lossless"), "br" -> Json.fromLong(1420000L))
                  ),
                  "video_model_info" -> Json.obj(
                    "expire_at" -> Json.fromLong(1_950_000_000L),
                    "video_model" -> Json.fromString(fullVmStr)
                  )
                )
              )
            else
              Json.obj(
                "preview" -> Json.obj(
                  "video_model_info" -> Json.obj(
                    "expire_at" -> Json.fromLong(1_950_000_000L),
                    "video_model" -> Json.fromString(previewVmStr)
                  )
                )
              )
          val playableCond = if svipOnly then "membership_type == 'svip'" else "1 == 1"
          Json.obj(
            "base_info" -> Json.obj("id" -> Json.fromString(id), "name" -> Json.fromString(name), "duration_ms" -> Json.fromLong(259130L)),
            "related_info" -> Json.obj(
              "album_link" -> Json.obj("id" -> Json.fromString("9001"), "name" -> Json.fromString("What's Going On")),
              "artist_links" -> Json.arr(Json.obj("id" -> Json.fromString("301"), "name" -> Json.fromString(artist)))
            ),
            "display_info" -> Json.obj(
              "lyric_info" -> Json.obj("lyric_entity" -> Json.obj("content" -> Json.fromString("[1000,2000]<0,500,0>测试歌词")))
            ),
            "media_stats" -> Json.obj("count_collected" -> Json.fromLong(180000L), "count_comment" -> Json.fromLong(5200L)),
            "commerce_info" -> Json.obj("payment_type" -> Json.fromInt(if svipOnly then 3 else 2), "playable_condition" -> Json.fromString(playableCond)),
            "player_info" -> playerInfoJson
          )

        srv.createContext("/oauth/get_qrcode/", ex => {
          val stateParam = Option(ex.getRequestURI.getRawQuery).getOrElse("")
            .split("&").collectFirst { case s if s.startsWith("state=") => java.net.URLDecoder.decode(s.drop(6), UTF_8) }.getOrElse("")
          // 1x1 white PNG base64
          val tinyPng = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8/5+hHgAHggJ/PchI7wAAAABJRU5ErkJggg=="
          replyJson(ex, 200, Json.obj(
            "err_no" -> Json.fromInt(0),
            "data" -> Json.obj(
              "token" -> Json.fromString("qr_tok_1"),
              "qrcode" -> Json.fromString(tinyPng),
              "qrcode_index_url" -> Json.fromString("aweme://authorizedy?client_key=aw4bbxfujo741d09"),
              "state" -> Json.fromString(stateParam)
            )
          ))
        })

        srv.createContext("/oauth/check_qrcode/", ex => {
          val n = qrPollCounter.incrementAndGet()
          val data =
            if n == 1 then Json.obj("status" -> Json.fromString("scanned"))
            else Json.obj("status" -> Json.fromString("confirmed"), "code" -> Json.fromString("auth_code_xyz"))
          replyJson(ex, 200, Json.obj("err_no" -> Json.fromInt(0), "data" -> data))
        })

        srv.createContext("/api/luna/v1/platform/access/code/get/", ex => {
          replyJson(ex, 200, Json.obj(
            "err_no" -> Json.fromInt(0),
            "data" -> Json.obj(
              "access_code" -> Json.fromString("acc_code_777"),
              "open_id" -> Json.fromString("open_uid_777"),
              "expires_time" -> Json.fromLong(21600L)
            )
          ))
        })

        srv.createContext("/passport/open/get_access_ticket/", ex => {
          val ct = Option(ex.getRequestHeaders.getFirst("Content-Type")).getOrElse("")
          val formText = new String(ex.getRequestBody.readAllBytes(), UTF_8)
          if !ct.toLowerCase.startsWith("application/x-www-form-urlencoded") || !formText.contains("access_code=acc_code_777") then
            replyJson(ex, 400, Json.obj("err_no" -> Json.fromInt(10001), "message" -> Json.fromString(s"bad content-type '$ct' or form '$formText'")))
          else
            val csrHdr = Option(ex.getRequestHeaders.getFirst("bd-ticket-guard-client-csr")).getOrElse("")
            val certPem = mintSelfSignedCertPemFromCsrB64(csrHdr, helperGuardForServerCert.privateKeyPem)
            val guardDataB64 = Base64.getEncoder.encodeToString(
              Json.obj(
                "ticket" -> Json.fromString("car_ticket_live"),
                "ts_sign" -> Json.fromString("ts_sign_live"),
                "client_cert" -> Json.fromString(certPem)
              ).noSpaces.getBytes(UTF_8)
            )
            replyJson(ex, 200, Json.obj("err_no" -> Json.fromInt(0), "message" -> Json.fromString("success")), Map("bd-ticket-guard-server-data" -> guardDataB64))
        })

        srv.createContext("/api/luna/v1/platform/client/token/get/", ex => {
          replyJson(ex, 200, Json.obj("err_no" -> Json.fromInt(0), "client_token" -> Json.fromString("anon_client_tok")))
        })

        srv.createContext("/api/luna/v1/platform/me/info/", ex => {
          replyJson(ex, 200, Json.obj(
            "err_no" -> Json.fromInt(0),
            "data" -> Json.obj(
              "my_info" -> Json.obj(
                "id" -> Json.fromString("998877"),
                "nickname" -> Json.fromString("车载测试员"),
                "is_vip" -> Json.fromBoolean(true)
              )
            )
          ))
        })

        srv.createContext("/api/luna/v1/platform/search/", ex => {
          requireClientToken(ex) { body =>
            val port = srv.getAddress.getPort
            val uidOpt = body.hcursor.downField("common_params").get[String]("user_id").toOption.filter(_.nonEmpty)
            val q = body.hcursor.get[String]("q").toOption.getOrElse("")
            val rows =
              if q.contains("我还想她") then
                val svipTrack = sampleTrackEntity("6726058371088123905", "我还想她", "林俊杰", port, svipOnly = true, userIdOpt = uidOpt)
                Json.arr(Json.obj("entity" -> Json.obj("media" -> Json.obj("track_entity" -> svipTrack))))
              else
                val t1 = sampleTrackEntity("7524878557933471745", "富士山下", "陈奕迅", port, svipOnly = true, userIdOpt = uidOpt)
                val t2 = sampleTrackEntity("7700179112305362959", "富士山下(翻唱)", "柠檬", port, svipOnly = false, userIdOpt = uidOpt)
                Json.arr(
                  Json.obj("entity" -> Json.obj("track" -> t1)),
                  Json.obj("entity" -> Json.obj("track" -> t2))
                )
            replyJson(ex, 200, Json.obj(
              "err_no" -> Json.fromInt(0),
              "data" -> Json.obj(
                "result_groups" -> Json.arr(
                  Json.obj(
                    "id" -> Json.fromString("tracks"),
                    "has_more" -> Json.fromBoolean(false),
                    "data" -> rows
                  )
                )
              )
            ))
          }
        })

        srv.createContext("/api/luna/v1/platform/media/mget/", ex => {
          requireClientToken(ex) { body =>
            val port = srv.getAddress.getPort
            val reqId = body.hcursor.downField("media_list").downArray.get[String]("id").toOption.getOrElse("7524878557933471745")
            // Mirror real Car /media/mget/: returns catalog-only metadata without player_info
            val entity =
              if reqId == "6726058371088123905" then
                sampleTrackEntity("6726058371088123905", "我还想她", "林俊杰", port, svipOnly = true, includePlayerInfo = false)
              else
                sampleTrackEntity("7524878557933471745", "富士山下", "陈奕迅", port, svipOnly = true, includePlayerInfo = false)
            replyJson(ex, 200, Json.obj(
              "err_no" -> Json.fromInt(0),
              "data" -> Json.obj(
                "media_list" -> Json.arr(
                  Json.obj("media_id" -> Json.fromString(reqId), "track_entity" -> entity)
                )
              )
            ))
          }
        })

        srv.createContext("/api/luna/v1/platform/feed/mode/", ex => {
          requireClientToken(ex) { _ =>
            replyJson(ex, 200, Json.obj(
              "err_no" -> Json.fromInt(0),
              "data" -> Json.obj(
                "feed_mode_block" -> Json.arr(
                  Json.obj(
                    "title" -> Json.fromString("场景电台"),
                    "feed_mode" -> Json.arr(
                      Json.obj("entity" -> Json.obj("feed_mode" -> Json.obj("text" -> Json.fromString("摸鱼"), "scene_mode" -> Json.obj("scene_mode_id" -> Json.fromInt(34)))))
                    )
                  )
                )
              )
            ))
          }
        })

        srv.createContext("/api/luna/v1/platform/feed/song-tab/", ex => {
          requireClientToken(ex) { body =>
            val port = srv.getAddress.getPort
            val uidOpt = body.hcursor.downField("common_params").get[String]("user_id").toOption.filter(_.nonEmpty)
            val t1 = sampleTrackEntity("7524878557933471745", "富士山下", "陈奕迅", port, svipOnly = true, userIdOpt = uidOpt)
            val t2 = sampleTrackEntity("6804667589449484289", "光年之外", "G.E.M. 邓紫棋", port, svipOnly = true, userIdOpt = uidOpt)
            replyJson(ex, 200, Json.obj(
              "err_no" -> Json.fromInt(0),
              "data" -> Json.obj(
                "has_more" -> Json.fromBoolean(true),
                "items" -> Json.arr(
                  Json.obj("type" -> Json.fromString("track"), "entity" -> Json.obj("media" -> Json.obj("track_entity" -> t1))),
                  Json.obj("type" -> Json.fromString("track"), "entity" -> Json.obj("media" -> Json.obj("track_entity" -> t2)))
                )
              )
            ))
          }
        })

        srv.createContext("/api/luna/v1/platform/me/playlist/", ex => {
          replyJson(ex, 200, Json.obj(
            "err_no" -> Json.fromInt(0),
            "data" -> Json.obj(
              "has_more" -> Json.fromBoolean(false),
              "playlists" -> Json.arr(
                Json.obj(
                  "base_info" -> Json.obj(
                    "id" -> Json.fromString("555001"),
                    "title" -> Json.fromString("我喜欢的音乐"),
                    "owner_id" -> Json.fromString("998877"),
                    "type" -> Json.fromInt(1)
                  ),
                  "resource_cnt" -> Json.obj("track_cnt" -> Json.fromInt(2))
                )
              )
            )
          ))
        })

        srv.createContext("/api/luna/v1/platform/me/collection/mixed/", ex => {
          replyJson(ex, 200, Json.obj(
            "err_no" -> Json.fromInt(0),
            "data" -> Json.obj("has_more" -> Json.fromBoolean(false), "mixed_collections" -> Json.arr())
          ))
        })

        srv.createContext("/api/luna/v1/platform/playlist/detail/", ex => {
          requireClientToken(ex) { _ =>
            val port = srv.getAddress.getPort
            // Mirror real Car /playlist/detail/: catalog-only track entities without player_info
            val t1 = sampleTrackEntity("7524878557933471745", "富士山下", "陈奕迅", port, svipOnly = true, includePlayerInfo = false)
            replyJson(ex, 200, Json.obj(
              "err_no" -> Json.fromInt(0),
              "data" -> Json.obj(
                "has_more" -> Json.fromBoolean(false),
                "playlist" -> Json.obj("base_info" -> Json.obj("id" -> Json.fromString("555001"), "title" -> Json.fromString("我喜欢的音乐"), "type" -> Json.fromInt(1))),
                "media_entities" -> Json.arr(Json.obj("track_entity" -> t1))
              )
            ))
          }
        })

        srv.createContext("/api/luna/v1/platform/me/recent-played/", ex => {
          val port = srv.getAddress.getPort
          val t1 = sampleTrackEntity("7524878557933471745", "富士山下", "陈奕迅", port)
          replyJson(ex, 200, Json.obj(
            "err_no" -> Json.fromInt(0),
            "data" -> Json.obj(
              "has_more" -> Json.fromBoolean(false),
              "media" -> Json.arr(
                Json.obj("play_start_timestamp" -> Json.fromLong(1798620000L), "media" -> Json.obj("track_entity" -> t1))
              )
            )
          ))
        })

        srv.createContext("/api/luna/v1/platform/media/collect/", ex => {
          replyJson(ex, 200, Json.obj("err_no" -> Json.fromInt(0), "data" -> Json.obj()))
        })

        srv.start()
        srv
      }
    )(srv => IO.blocking(srv.stop(0)))

    (tempDir, serverResource).tupled.use { (dir, srv) =>
      val base = s"http://127.0.0.1:${srv.getAddress.getPort}"
      val cfg = QishuiConfig(
        openQishuiHost = base,
        openDouyinHost = base,
        openClientHost = base,
        lunaHost = base
      )
      val player = new RecordingPlayerBridge()
      val decideRequests = new CopyOnWriteArrayList[DecideChoiceRequest]()
      val decideBridge = new QishuiDecideBridge:
        override def chooseCandidate(req: DecideChoiceRequest): IO[DecideChoiceResult] = IO {
          val _ = decideRequests.add(req)
          DecideChoiceResult(
            selectedId = Some(req.options.head.id),
            selectedIndex = Some(0),
            confidence = 0.99,
            noneProbability = 0.001,
            scores = req.options.zipWithIndex.map((o, i) => DecideOptionScore(o.id, if i == 0 then 0.99 else 0.01)),
            model = "Qwen3-4B-Q4_K_M",
            durationMs = 120L
          )
        }

      (for
        kv <- KvService.resource(dir)
        svc <- QishuiService.resource(
          kv = kv,
          grootHome = dir,
          config = IO.pure(cfg),
          clockEpochMs = IO.pure(1_798_620_000_000L),
          playerBridge = player,
          decideBridge = decideBridge
        )
      yield (kv, svc)).use { (kv, svc) =>
        val app = httpApp {
          openapi {
            endpoint("/openapi.json")
            info { title("Test"); version("1.0") }
          }
          QishuiModule.routes(svc)
        }
        val sdk = GraalCommandSdk(app)

        for
          // 1. CLI-only exposure check: login & logout must NOT be exposed on GraalJS SDK
          loginMissing <- sdk.call("qishui.login", Json.obj()).attempt
          _ = assert(loginMissing.isLeft, "qishui.login must be CLI-only and hidden from GraalJS")
          logoutMissing <- sdk.call("qishui.logout", Json.obj()).attempt
          _ = assert(logoutMissing.isLeft, "qishui.logout must be CLI-only and hidden from GraalJS")

          // 2. Unauthenticated public search + modes + feed work via client_token (SVIP tracks are previewOnly before login)
          who0 <- svc.whoami
          _ = assertEquals(who0.authenticated, false)
          modesRes <- sdk.call("qishui.modes", Json.obj())
          _ = assertEquals(modesRes.hcursor.get[Int]("status"), Right(200))
          anonPlay <- svc.play(QishuiPlayOptions(id = Some("6726058371088123905")))
          _ = assertEquals(anonPlay.nowPlaying.previewOnly, true, "Unauthenticated SVIP track should resolve to previewOnly=true")

          // 3. Complete QR login flow -> persists to KV qishui:state
          sse <- svc.login
          lines <- sse.events.compile.toVector
          _ = assert(lines.exists(_.contains("已扫码")), s"Expected scanned message in $lines")
          _ = assert(lines.last.contains("车载测试员"), s"Expected login success in $lines")
          savedKv <- kv.decodeJson[StoredQishuiState](QishuiService.StateKey).map(_.flatMap(_.toOption))
          _ = assert(savedKv.flatMap(_.credentials).exists(_.userId == "998877"))

          // 3b. Logged-in play by id sends client_token + common_params.user_id and upgrades SVIP track to full lossless!
          svipPlay <- svc.play(QishuiPlayOptions(id = Some("6726058371088123905")))
          _ = assertEquals(svipPlay.nowPlaying.previewOnly, false, "Logged-in SVIP track must unlock full stream (previewOnly=false)")
          _ = assertEquals(svipPlay.nowPlaying.quality, "lossless")
          _ = assertEquals(svipPlay.nowPlaying.codec, "flac")

          who1 <- svc.whoami
          _ = assertEquals(who1.authenticated, true)
          _ = assertEquals(who1.nickname, Some("车载测试员"))
          _ = assertEquals(who1.isVip, true)

          // 4. Track metadata & LRC lyrics
          td <- svc.track("https://qishui.douyin.com/s/test/?track_id=7524878557933471745", includeLyrics = true)
          _ = assertEquals(td.name, "富士山下")
          _ = assertEquals(td.lyricLrc, Some("[00:01.00]测试歌词"))

          // 5. Playlists & 'liked' virtual alias + recent + like
          pls <- svc.playlists
          _ = assertEquals(pls.likedPlaylistId, Some("555001"))
          likedPl <- svc.playlist("liked", None, limit = 10, offset = 0)
          _ = assertEquals(likedPl.tracks.map(_.id), Vector("7524878557933471745"))
          rec <- svc.recent(limit = 10, offset = 0)
          _ = assertEquals(rec.tracks.size, 1)
          lk <- svc.like("7524878557933471745", liked = true)
          _ = assertEquals(lk.liked, true)

          // 6. One-click search + decide + Lossless FLAC CENC mpv playback
          playQueryRes <- sdk.call("qishui.play", Json.obj("query" -> Json.fromString("富士山下 陈奕迅")))
          _ = assertEquals(playQueryRes.hcursor.get[Int]("status"), Right(200), playQueryRes.noSpaces)
          playQuery <- IO.fromEither(playQueryRes.hcursor.downField("body").as[QishuiPlayResult](using JsonModel[QishuiPlayResult].decoder))
          _ = assertEquals(playQuery.mpvName, "music")
          _ = assertEquals(playQuery.video, false)
          _ = assertEquals(playQuery.nowPlaying.quality, "lossless")
          _ = assertEquals(playQuery.nowPlaying.codec, "flac")
          _ = assertEquals(playQuery.nowPlaying.encrypted, true)
          _ = assertEquals(playQuery.decisionModel, Some("Qwen3-4B-Q4_K_M"))
          _ = assert(!decideRequests.isEmpty)
          _ = assert(decideRequests.get(0).options.head.label.contains("[完整可播·无损FLAC]"))

          (mpvReq1, itemOpts1) = player.calls.get(2)
          _ = assertEquals(mpvReq1.name, "music")
          _ = assertEquals(mpvReq1.video, false)
          _ = assertEquals(mpvReq1.ytdl, false)
          _ = assertEquals(itemOpts1.head("force-media-title"), "富士山下 - 陈奕迅")
          _ = assert(itemOpts1.head("demuxer-lavf-o").startsWith("decryption_key="))
          _ = assertEquals(itemOpts1.head("demuxer-lavf-o").drop("decryption_key=".length).length, 32)

          // 7. Play scene radio feed (sceneId = 34) queues multiple tracks
          playFeed <- svc.play(QishuiPlayOptions(sceneId = Some(34), count = 5))
          _ = assertEquals(playFeed.queuedCount, 2)
          _ = assertEquals(playFeed.source, "feed:scene:34")

          // 8. Validation errors: mutual exclusion & reserved 'cast' mpvName
          badBoth <- sdk.call("qishui.play", Json.obj("id" -> Json.fromString("7524878557933471745"), "query" -> Json.fromString("富士山下")))
          _ = assertEquals(badBoth.hcursor.get[Int]("status"), Right(400))
          badCast <- sdk.call("qishui.play", Json.obj("id" -> Json.fromString("7524878557933471745"), "mpvName" -> Json.fromString("cast")))
          _ = assertEquals(badCast.hcursor.get[Int]("status"), Right(400))

          // 9. Logout clears credentials while preserving deviceId
          out <- svc.logout
          _ = assert(out.loggedOut)
          whoAfter <- svc.whoami
          _ = assertEquals(whoAfter.authenticated, false)
        yield ()
      }
    }
  }
