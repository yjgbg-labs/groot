package groot.mijia

import cats.effect.{Deferred, IO, Ref, Resource}
import com.comcast.ip4s.*
import framework.rpcDsl.*
import framework.validation.Validator
import groot.config.{ApplicationConfig, ConfigLoader}
import groot.graaljs.{GraalCommandSdk, GraalJsRoutes, GraalManager, JavaScript}
import io.circe.Json
import io.circe.parser.parse
import io.swagger.v3.parser.OpenAPIV3Parser
import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.net.URLDecoder
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermission
import javax.imageio.ImageIO
import munit.CatsEffectSuite
import org.http4s.{Header, Headers, HttpApp, Method, Response, Status, Uri}
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class MijiaSuite extends CatsEffectSuite:
  private val testUid = "98916679"
  private val testCUserId = "cuser_synthetic_01"
  private val testPassToken = "pt_synthetic_0123456789abcdef"
  private val iotSsec1 = MijiaCrypto.b64Encode("0123456789abcdef0123456789abcdef".getBytes(UTF_8))
  private val iotSsec2 = MijiaCrypto.b64Encode("fedcba9876543210fedcba9876543210".getBytes(UTF_8))
  private val hlthSsec = MijiaCrypto.b64Encode("health_secret_key_32bytes_padded".getBytes(UTF_8))

  private def temporary: Resource[IO, Path] = Resource.make(
    IO.blocking {
      Files.createDirectories(Path.of("/tmp/opencode"))
      Files.createTempDirectory(Path.of("/tmp/opencode"), "mijia-test-")
    }
  )(p =>
    IO.blocking {
      val fs = Files.walk(p)
      try fs.iterator().asScala.toList.reverse.foreach(Files.deleteIfExists)
      finally fs.close()
    }
  )

  private def serve(app: HttpApp[IO]): Resource[IO, Uri] =
    EmberServerBuilder.default[IO]
      .withHost(ipv4"127.0.0.1")
      .withPort(port"0")
      .withHttpApp(app)
      .build
      .map(s => Uri.unsafeFromString(s"http://127.0.0.1:${s.address.getPort}"))

  private def j(raw: String): Json = parse(raw).fold(throw _, identity)

  private def awaitUntil[A](action: IO[A])(check: A => Boolean): IO[A] =
    def loop: IO[A] = action.flatMap(v => if check(v) then IO.pure(v) else IO.sleep(15.millis) *> IO.defer(loop))
    loop.timeout(25.seconds)

  private def parseForm(raw: String): Map[String, String] =
    if raw.trim.isEmpty then Map.empty
    else
      raw
        .split('&')
        .iterator
        .filter(_.nonEmpty)
        .flatMap { pair =>
          val idx = pair.indexOf('=')
          if idx > 0 then
            Some(URLDecoder.decode(pair.substring(0, idx), UTF_8) -> URLDecoder.decode(pair.substring(idx + 1), UTF_8))
          else None
        }
        .toMap

  private def syntheticQrPngBytes(): Array[Byte] =
    val modules = 21
    val scale = 4
    val pad = 8
    val size = modules * scale + pad * 2
    val img = new BufferedImage(size, size, BufferedImage.TYPE_INT_RGB)
    val g = img.createGraphics()
    g.setColor(Color.WHITE)
    g.fillRect(0, 0, size, size)
    g.setColor(Color.BLACK)
    def drawFinder(mx: Int, my: Int): Unit =
      for r <- 0 until 7; c <- 0 until 7 do
        val border = r == 0 || r == 6 || c == 0 || c == 6
        val inner = r >= 2 && r <= 4 && c >= 2 && c <= 4
        if border || inner then g.fillRect(pad + (mx + c) * scale, pad + (my + r) * scale, scale, scale)
    drawFinder(0, 0)
    drawFinder(modules - 7, 0)
    drawFinder(0, modules - 7)
    g.dispose()
    val out = new ByteArrayOutputStream()
    ImageIO.write(img, "PNG", out)
    out.toByteArray

  test("MijiaConfig Validator and HOCON loader enforce region, controlPolicy, URL and byte bounds") {
    val valid = MijiaConfig(defaultRegion = "sg", controlPolicy = "readonly", proxyUrl = "http://127.0.0.1:7890", timeout = "20s")
    assert(Validator[MijiaConfig].validate(valid).isRight)
    assert(Validator[MijiaConfig].validate(MijiaConfig(defaultRegion = "jp")).isLeft)
    assert(Validator[MijiaConfig].validate(MijiaConfig(controlPolicy = "block")).isLeft)
    assert(Validator[MijiaConfig].validate(MijiaConfig(accountBase = "ftp://bad")).isLeft)
    assert(Validator[MijiaConfig].validate(MijiaConfig(proxyUrl = "not-a-url")).isLeft)
    assert(Validator[MijiaConfig].validate(MijiaConfig(timeout = "0s")).isLeft)

    val hocon =
      """mijia {
        |  defaultRegion = "cn"
        |  controlPolicy = "readonly"
        |  timeout = 40s
        |  maxJsonBytes = 8MiB
        |}
        |""".stripMargin
    val parsed = ConfigLoader.parseHocon[ApplicationConfig](hocon, ApplicationConfig())
    assert(parsed.isRight, s"Expected Right, got $parsed")
    assertEquals(parsed.toOption.get.mijia.controlPolicy, "readonly")
    assertEquals(parsed.toOption.get.mijia.timeout, "40s")
    assertEquals(parsed.toOption.get.mijia.maxJsonBytes, 8 * 1024 * 1024)
  }

  test("MijiaCrypto RC4-drop1024 round-trips payloads and renders QR PNG into UTF-8 blocks") {
    val nonce = MijiaCrypto.generateNonce(1796445116000L)
    val signedPairs = MijiaCrypto.signEncryptedParams(
      method = "POST",
      signingPath = "/app/v1/eco/api_proxy",
      plainParams = Map("data" -> """{"eco_api":"eco/scale/account/list"}"""),
      nonceB64 = nonce,
      ssecurityB64 = hlthSsec,
      includeSsecurityParam = false,
      sharedStream = true
    ).toMap
    assert(signedPairs.contains("data"))
    assert(signedPairs.contains("rc4_hash__"))
    assert(signedPairs.contains("signature"))
    assertEquals(signedPairs("_nonce"), nonce)

    val skey = MijiaCrypto.signedNonce(hlthSsec, nonce)
    val decryptedData = new String(MijiaCrypto.rc4Crypt(skey, MijiaCrypto.b64Decode(signedPairs("data"))), UTF_8)
    assertEquals(decryptedData, """{"eco_api":"eco/scale/account/list"}""")

    val cipherResp = MijiaCrypto.b64Encode(MijiaCrypto.rc4Crypt(skey, """{"code":0,"result":"ok"}""".getBytes(UTF_8)))
    assertEquals(MijiaCrypto.decryptResponse(cipherResp, nonce, hlthSsec), """{"code":0,"result":"ok"}""")

    val qrUtf8 = MijiaCrypto.renderQrPngToUtf8(syntheticQrPngBytes())
    assert(qrUtf8.isDefined)
    assert(qrUtf8.get.contains("█"))
  }

  test("OpenAPI contract validates cleanly and hides CLI-only auth commands from codemode and graaljs") {
    temporary.use { root =>
      MijiaService.resource(root).use { svc =>
        IO {
          val app = httpApp {
            openapi {
              endpoint("/openapi.json")
              info { title("Groot Mijia Test"); version("1.0.0") }
            }
            MijiaRoutes.register(svc)
          }
          val parsed = new OpenAPIV3Parser().readContents(app.openApiJson)
          assertEquals(Option(parsed.getMessages).map(_.asScala.toList).getOrElse(Nil), Nil)
          val doc = j(app.openApiJson)
          val paths = doc.hcursor.downField("paths").keys.getOrElse(Nil).toSet
          assert(paths.contains("/mijia/login"))
          assert(paths.contains("/mijia/loginToken"))
          assert(paths.contains("/mijia/logout"))
          assert(paths.contains("/mijia/whoami"))
          assert(paths.contains("/mijia/device/setProps"))
          assert(paths.contains("/mijia/scale/members"))
          assert(paths.contains("/mijia/health/series"))

          for (p, verb) <- List(("/mijia/login", "get"), ("/mijia/loginToken", "post"), ("/mijia/logout", "get")) do
            val exposed = doc.hcursor.downField("paths").downField(p).downField(verb).get[Vector[String]]("x-expose-on").getOrElse(Vector.empty)
            assertEquals(exposed, Vector("cli"), s"Expected cli-only on $p")
        }
      }
    }
  }

  test("QR login, 401 passToken auto-refresh, MIoT control/readonly policy, multi-member scale, 24h-padded health series and GraalJS SDK work end-to-end") {
    for
      lpPolls <- Ref.of[IO, Int](0)
      expiredOnce <- Ref.of[IO, Boolean](false)
      capturedSeriesStarts <- Ref.of[IO, Vector[Long]](Vector.empty)
      baseUrlRef <- Ref.of[IO, String]("")
      qrPng = syntheticQrPngBytes()

      mock = HttpApp[IO] { req =>
        req.as[String].flatMap { rawBody =>
          baseUrlRef.get.flatMap { base =>
            val path = req.uri.path.renderString
            val qParams = req.uri.query.params
            val formParams = parseForm(rawBody)
            val allParams = qParams ++ formParams
            val cookieHdr = req.headers.get(CIString("Cookie")).map(_.head.value).getOrElse("")

            def rc4Reply(ssec: String, payloadJson: String): Response[IO] =
              val nonce = allParams.getOrElse("_nonce", "")
              val skey = MijiaCrypto.signedNonce(ssec, nonce)
              val enc = MijiaCrypto.b64Encode(MijiaCrypto.rc4Crypt(skey, payloadJson.getBytes(UTF_8)))
              Response[IO](status = Status.Ok).withEntity(enc)

            def decryptDataParam(ssec: String): Json =
              val nonce = allParams("_nonce")
              val skey = MijiaCrypto.signedNonce(ssec, nonce)
              val plain = new String(MijiaCrypto.rc4Crypt(skey, MijiaCrypto.b64Decode(allParams("data"))), UTF_8)
              j(plain)

            (req.method, path) match
              // 1. Passport QR & STS endpoints
              case (Method.GET, "/account/longPolling/loginUrl") =>
                val body = s"""&&&START&&&{"code":0,"qr":"$base/account/qr.png","loginUrl":"$base/account/scan","lp":"$base/account/lp","timeout":120}"""
                IO.pure(Response[IO](Status.Ok, headers = Headers(Header.Raw(CIString("Set-Cookie"), "lp_sid=ok; Path=/"))).withEntity(body))

              case (Method.GET, "/account/qr.png") =>
                IO.pure(Response[IO](Status.Ok, headers = Headers(Header.Raw(CIString("Content-Type"), "image/png"))).withEntity(qrPng))

              case (Method.GET, "/account/lp") =>
                lpPolls.updateAndGet(_ + 1).map { n =>
                  if n == 1 then Response[IO](Status.GatewayTimeout).withEntity("timeout")
                  else
                    val body =
                      s"""&&&START&&&{"code":0,"userId":$testUid,"cUserId":"$testCUserId","passToken":"$testPassToken","ssecurity":"$iotSsec1","location":"$base/sts/iot1"}"""
                    Response[IO](Status.Ok).withEntity(body)
                }

              case (Method.GET, "/sts/iot1") =>
                IO.pure(Response[IO](Status.Ok, headers = Headers(Header.Raw(CIString("Set-Cookie"), "serviceToken=st_iot_v1; Path=/"))).withEntity("ok"))

              case (Method.GET, "/sts/iot2") =>
                IO.pure(Response[IO](Status.Ok, headers = Headers(Header.Raw(CIString("Set-Cookie"), "serviceToken=st_iot_v2; Path=/"))).withEntity("ok"))

              case (Method.GET, "/sts/hlth") =>
                IO.pure(Response[IO](Status.Ok, headers = Headers(Header.Raw(CIString("Set-Cookie"), "serviceToken=st_hlth_v1; Path=/"))).withEntity("ok"))

              case (Method.GET, "/account/pass/serviceLogin") =>
                val sid = qParams.getOrElse("sid", "")
                if !cookieHdr.contains(s"passToken=$testPassToken") then
                  IO.pure(Response[IO](Status.Ok).withEntity("""&&&START&&&{"code":70016,"desc":"missing passToken"}"""))
                else if sid == "miothealth" then
                  IO.pure(
                    Response[IO](Status.Ok).withEntity(
                      s"""&&&START&&&{"code":0,"userId":$testUid,"cUserId":"$testCUserId","ssecurity":"$hlthSsec","location":"$base/sts/hlth"}"""
                    )
                  )
                else
                  IO.pure(
                    Response[IO](Status.Ok).withEntity(
                      s"""&&&START&&&{"code":0,"userId":$testUid,"cUserId":"$testCUserId","ssecurity":"$iotSsec2","location":"$base/sts/iot2"}"""
                    )
                  )

              // 2. Xiaomi IoT encrypted endpoints
              case (Method.POST, p) if p.startsWith("/iot/app/") =>
                val activeSsec = if cookieHdr.contains("serviceToken=st_iot_v2") then iotSsec2 else iotSsec1
                expiredOnce.get.flatMap { alreadyExpired =>
                  if !alreadyExpired && p == "/iot/app/miotspec/prop/get" && cookieHdr.contains("serviceToken=st_iot_v1") then
                    expiredOnce.set(true).as(Response[IO](Status.Unauthorized).withEntity("""{"code":2,"message":"expired"}"""))
                  else
                    val reqData = decryptDataParam(activeSsec)
                    p.stripPrefix("/iot/app") match
                      case "/v2/homeroom/gethome" =>
                        IO.pure(
                          rc4Reply(
                            activeSsec,
                            s"""{"code":0,"result":{"homelist":[{"id":"714001","name":"测试家庭","uid":$testUid,"shareflag":0,"dids":[],"roomlist":[{"id":"r1","name":"客厅","dids":["845681922","blt.3.scale01"]}]}]}}"""
                          )
                        )
                      case "/v2/user/get_device_cnt" =>
                        IO.pure(rc4Reply(activeSsec, """{"code":0,"result":{"share":{"share_family":[]}}}"""))
                      case "/v2/home/home_device_list" =>
                        IO.pure(
                          rc4Reply(
                            activeSsec,
                            """{"code":0,"result":{"device_info":[
                              |  {"did":"845681922","name":"米家智能插座3","model":"cuco.plug.v3","isOnline":true,"mac":"E8:4A:54:A4:08:07","localip":"10.0.0.133","token":"secret_lan_token_32chars_0000000","spec_type":"urn:miot-spec-v2:device:outlet:0000A002:cuco-v3:1","extra":{"fw_version":"1.3.0"}},
                              |  {"did":"blt.3.scale01","name":"米家体脂秤 S400 蓝色","model":"yunmai.scales.ms107","pid":6,"isOnline":false,"mac":"84:46:93:45:78:9B","spec_type":"urn:miot-spec-v2:device:scale:0000A07D:yunmai-ms107:1","extra":{"fw_version":"2.1.1","is_health":1}}
                              |]}}""".stripMargin
                          )
                        )
                      case "/home/device_list" =>
                        IO.pure(
                          rc4Reply(
                            activeSsec,
                            """{"code":0,"result":{"list":[
                              |  {"did":"843382229","name":"Xiaomi Watch S4 Sport","model":"mijia.watch.n62s","pid":6,"isOnline":true,"mac":"C4:57:81:0D:0C:39","extra":{"fw_version":"2.1.186"}}
                              |]}}""".stripMargin
                          )
                        )
                      case "/v2/device/blt_get_beaconkey" =>
                        IO.pure(rc4Reply(activeSsec, """{"code":0,"result":{"beaconkey":"902571secretbeaconkey00000000000"}}"""))
                      case "/miotspec/prop/get" =>
                        val did = reqData.hcursor.downField("params").downArray.get[String]("did").getOrElse("")
                        IO.pure(rc4Reply(activeSsec, s"""{"code":0,"result":[{"did":"$did","siid":2,"piid":1,"code":0,"value":true,"updateTime":1796445000}]}"""))
                      case "/miotspec/prop/set" =>
                        val did = reqData.hcursor.downField("params").downArray.get[String]("did").getOrElse("")
                        IO.pure(rc4Reply(activeSsec, s"""{"code":0,"result":[{"did":"$did","siid":2,"piid":1,"code":0}]}"""))
                      case "/miotspec/action" =>
                        val did = reqData.hcursor.downField("params").get[String]("did").getOrElse("")
                        IO.pure(rc4Reply(activeSsec, s"""{"code":0,"result":{"did":"$did","siid":2,"aiid":1,"code":0,"out":[true]}}"""))
                      case other =>
                        IO.pure(Response[IO](Status.NotFound).withEntity(s"Unknown iot path $other"))
                }

              // 3. MIoT Spec endpoint
              case (Method.GET, "/spec/miot-spec-v2/instance") =>
                IO.pure(
                  Response[IO](Status.Ok).withEntity(
                    """{"type":"urn:miot-spec-v2:device:outlet:0000A002:cuco-v3:1","description":"Outlet","services":[
                      |  {"iid":2,"type":"urn:miot-spec-v2:service:switch:0000780C:cuco-v3:1","description":"Switch",
                      |   "properties":[{"iid":1,"type":"on","description":"Switch Status","format":"bool","access":["read","write","notify"]}],
                      |   "actions":[{"iid":1,"type":"toggle","description":"Toggle","in":[],"out":[]}]}
                      |]}""".stripMargin
                  )
                )

              // 4. Mi Health & HealthApp encrypted endpoints
              case (_, "/hlth/healthapp/user/get_miot_user_profile") =>
                // Verify signature stripped /healthapp prefix -> signingPath == "/user/get_miot_user_profile"
                val nonce = allParams("_nonce")
                val expectedPairs = MijiaCrypto.signEncryptedParams(
                  method = req.method.name,
                  signingPath = "/user/get_miot_user_profile",
                  plainParams = Map.empty,
                  nonceB64 = nonce,
                  ssecurityB64 = hlthSsec,
                  includeSsecurityParam = false,
                  sharedStream = true
                ).toMap
                if expectedPairs("signature") != allParams.getOrElse("signature", "") then
                  IO.pure(Response[IO](Status.BadRequest).withEntity("bad healthapp signature"))
                else
                  IO.pure(
                    rc4Reply(
                      hlthSsec,
                      s"""{"code":0,"message":"ok","result":{"id":"-1","xiaomi_id":$testUid,"name":"$testUid","sex":"male","birth":"1995-09-02","age":31,"height":177,"weight":71.3,"daily_step_goal":6000,"daily_cal_goal":400,"regular_goal_list":[{"field":4,"target":30}],"region":"cn"}}"""
                    )
                  )

              case (Method.POST, "/hlth/app/v1/eco/api_proxy") =>
                val reqData = decryptDataParam(hlthSsec)
                reqData.hcursor.get[String]("eco_api").getOrElse("") match
                  case "eco/scale/account/list" =>
                    val inner =
                      s"""{"code":0,"result":[
                         |  {"uid":"$testUid","accountId":"$testUid","name":"于见怪不怪","type":1,"sex":"1","height":"177","weightTarget":"71.30","birth":"809971200000","weightUpdateTime":1796445116000},
                         |  {"uid":"$testUid","accountId":"859251214735876","name":"小狗","type":2,"sex":"2","height":"161","weightTarget":"41.70","birth":"855763200000","weightUpdateTime":1796444493000}
                         |]}""".stripMargin
                    IO.pure(rc4Reply(hlthSsec, Json.obj("code" -> Json.fromInt(0), "result" -> Json.obj("resp" -> Json.fromString(inner))).noSpaces))

                  case "eco/scale/getData" =>
                    val row1 = Json.obj(
                      "weight" -> Json.fromDoubleOrNull(71.3),
                      "bmi" -> Json.fromDoubleOrNull(22.8),
                      "bfp" -> Json.fromDoubleOrNull(19.0),
                      "slm" -> Json.fromDoubleOrNull(54.7),
                      "smm" -> Json.fromDoubleOrNull(29.5),
                      "heartRate" -> Json.fromInt(98),
                      "sbc" -> Json.fromInt(80),
                      "bodyRes" -> Json.fromInt(564),
                      "bodyRes2" -> Json.fromInt(506),
                      "reportFrom" -> Json.fromString("Regular"),
                      "user" -> Json.obj("accountId" -> Json.fromString(testUid), "name" -> Json.fromString("于见怪不怪"))
                    ).noSpaces
                    val row2WeighOnly = Json.obj(
                      "weight" -> Json.fromDoubleOrNull(42.0),
                      "bfp" -> Json.fromDoubleOrNull(0.0),
                      "user" -> Json.obj("accountId" -> Json.fromString("859251214735876"), "name" -> Json.fromString("小狗"))
                    ).noSpaces
                    val row3DogFull = Json.obj(
                      "weight" -> Json.fromDoubleOrNull(41.7),
                      "bmi" -> Json.fromDoubleOrNull(16.1),
                      "bfp" -> Json.fromDoubleOrNull(14.5),
                      "slm" -> Json.fromDoubleOrNull(33.8),
                      "smm" -> Json.fromDoubleOrNull(17.4),
                      "heartRate" -> Json.fromInt(104),
                      "sbc" -> Json.fromInt(80),
                      "bodyRes" -> Json.fromInt(707),
                      "bodyRes2" -> Json.fromInt(643),
                      "reportFrom" -> Json.fromString("Regular"),
                      "user" -> Json.obj("accountId" -> Json.fromString("859251214735876"), "name" -> Json.fromString("小狗"))
                    ).noSpaces
                    val inner = Json.obj(
                      "code" -> Json.fromInt(0),
                      "result" -> Json.arr(
                        Json.obj("model" -> Json.fromString("yunmai.scales.ms107"), "accountId" -> Json.fromLong(testUid.toLong), "did" -> Json.fromString("blt.3.scale01"), "createTime" -> Json.fromLong(1796445116000L), "fromSource" -> Json.fromInt(1), "data" -> Json.fromString(row1)),
                        Json.obj("model" -> Json.fromString("yunmai.scales.ms107"), "accountId" -> Json.fromLong(859251214735876L), "did" -> Json.fromString("blt.3.scale01"), "createTime" -> Json.fromLong(1796444600000L), "fromSource" -> Json.fromInt(1), "data" -> Json.fromString(row2WeighOnly)),
                        Json.obj("model" -> Json.fromString("yunmai.scales.ms107"), "accountId" -> Json.fromLong(859251214735876L), "did" -> Json.fromString("blt.3.scale01"), "createTime" -> Json.fromLong(1796444493000L), "fromSource" -> Json.fromInt(1), "data" -> Json.fromString(row3DogFull))
                      )
                    ).noSpaces
                    IO.pure(rc4Reply(hlthSsec, Json.obj("code" -> Json.fromInt(0), "result" -> Json.obj("resp" -> Json.fromString(inner))).noSpaces))

                  case other =>
                    IO.pure(Response[IO](Status.BadRequest).withEntity(s"Unknown eco_api $other"))

              case (Method.GET, "/hlth/app/v1/data/get_latest_fitness_data") =>
                IO.pure(
                  rc4Reply(
                    hlthSsec,
                    """{"code":0,"result":{"data_list":[
                      |  {"sid":"843382229","key":"resting_heart_rate","time":1796428800,"value":"{\"bpm\":72,\"date_time\":1796428800}","zone_offset":28800,"zone_name":"Asia/Shanghai"},
                      |  {"sid":"blt.3.scale01","key":"single_heart_rate","time":1796445116,"value":"{\"bpm\":98,\"time\":1796445116}","zone_offset":28800,"zone_name":"Asia/Shanghai"},
                      |  {"sid":"843382229","key":"single_heart_rate","time":1796449000,"value":"{\"bpm\":76,\"time\":1796449000}","zone_offset":28800,"zone_name":"Asia/Shanghai"}
                      |]}}""".stripMargin
                  )
                )

              case (Method.GET, "/hlth/app/v1/data/get_fitness_data_by_time") =>
                val reqData = decryptDataParam(hlthSsec)
                val st = reqData.hcursor.get[Long]("start_time").getOrElse(0L)
                capturedSeriesStarts.update(_ :+ st).as(
                  rc4Reply(
                    hlthSsec,
                    """{"code":0,"result":{"has_more":false,"next_key":"","data_list":[
                      |  {"sid":"843382229","key":"heart_rate","time":1796448600,"value":"{\"bpm\":74,\"time\":1796448600}"},
                      |  {"sid":"843382229","key":"heart_rate","time":1796400000,"value":"{\"bpm\":65,\"time\":1796400000}"}
                      |]}}""".stripMargin
                  )
                )

              case (Method.GET, "/hlth/app/v1/data/get_aggregated_fitness_data_by_time") =>
                IO.pure(
                  rc4Reply(
                    hlthSsec,
                    """{"code":0,"result":{"data_list":[
                      |  {"tag":"daily_report","key":"sleep","time":1796428800,"sid":"843382229","value":"{\"total_duration\":450,\"sleep_score\":85}"}
                      |]}}""".stripMargin
                  )
                )

              case (Method.GET, "/hlth/app/v1/data/get_sport_records_by_time") =>
                IO.pure(
                  rc4Reply(
                    hlthSsec,
                    """{"code":0,"result":{"data_list":[
                      |  {"id":"w1","sid":"843382229","category":"outdoor_running","time":1796400000,"value":"{\"start_time\":1796400000,\"duration\":1800,\"distance\":5000,\"calories\":320,\"avg_hrm\":145}"}
                      |]}}""".stripMargin
                  )
                )

              case _ =>
                IO.pure(Response[IO](Status.NotFound).withEntity(s"Unhandled ${req.method} $path"))
          }
        }
      }

      _ <- temporary.use { root =>
        serve(mock).use { baseUri =>
          val base = baseUri.renderString.stripSuffix("/")
          val cfg = MijiaConfig(
            accountBase = s"$base/account",
            iotBase = s"$base/iot/app",
            healthBase = s"$base/hlth",
            specBase = s"$base/spec"
          )
          for
            _ <- baseUrlRef.set(base)
            _ <- MijiaService.resource(root, IO.pure(cfg)).use { svc =>
              for
                sse <- svc.login(Some("cn"))
                events <- sse.events.compile.toVector
                combined = events.mkString("\n")
                _ = assert(combined.contains("█"), s"Expected rendered UTF-8 QR in SSE output, got:\n$combined")
                _ = assert(combined.contains("✓ Logged in to Xiaomi Cloud"), combined)
                _ = assert(combined.contains("于见怪不怪"), combined)

                statePath = root.resolve("mijia").resolve("state.json")
                perms <- IO.blocking(Files.getPosixFilePermissions(statePath).asScala.toSet)
                _ = assertEquals(perms, Set(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE))

                // Device list omits credentials by default; deviceGet(includeCredentials=true) fetches token & bleBeaconKey
                devs <- svc.deviceList(None, None, None, onlineOnly = false, keyword = None)
                _ = assertEquals(devs.size, 3)
                dHidden <- svc.deviceGet("米家智能插座3", includeCredentials = false)
                _ = assertEquals(dHidden.token, None)
                dCreds <- svc.deviceGet("米家智能插座3", includeCredentials = true)
                _ = assertEquals(dCreds.token, Some("secret_lan_token_32chars_0000000"))
                scaleCreds <- svc.deviceGet("blt.3.scale01", includeCredentials = true)
                _ = assertEquals(scaleCreds.bleBeaconKey, Some("902571secretbeaconkey00000000000"))

                // First getProps triggers simulated 401 -> transparent passToken refresh -> succeeds with st_iot_v2
                props <- svc.deviceGetProps(GetPropsRequest(did = Some("米家智能插座3"), props = Vector("2.1")))
                _ = assertEquals(props.head.value, Some(Json.True))
                refreshedDisk <- IO.blocking(Files.readString(statePath, UTF_8))
                _ = assert(refreshedDisk.contains("st_iot_v2"))

                // Spec & write operations
                spec <- svc.deviceSpec("米家智能插座3")
                _ = assertEquals(spec.services.head.siid, 2)
                setRes <- svc.deviceSetProps(SetPropsRequest(did = Some("845681922"), items = Vector(PropWriteItem(siid = 2, piid = 1, value = Json.False))))
                _ = assertEquals(setRes.head.code, 0)
                actRes <- svc.deviceAction(DeviceActionRequest(did = "845681922", siid = 2, aiid = 1))
                _ = assertEquals(actRes.code, 0)

                // Scale multi-member queries
                members <- svc.scaleMembers
                _ = assertEquals(members.map(_.name), Vector("于见怪不怪", "小狗"))
                dogLatest <- svc.scaleLatest(Some("小狗"), onlyWithBodyFat = true)
                _ = assertEquals(dogLatest.size, 1)
                _ = assertEquals(dogLatest.head.weightKg, 41.7)
                _ = assertEquals(dogLatest.head.bodyFatRate, Some(14.5))
                _ = assertEquals(dogLatest.head.impedance50kHz, Some(707.0))

                // Health latest & 24h-padded series window trimming
                watchHr <- svc.healthLatest(Some("single_heart_rate"), sidFilter = Some("843382229"), perKeyLimit = 5)
                _ = assertEquals(watchHr.size, 1)
                _ = assertEquals(watchHr.head.value.hcursor.get[Int]("bpm"), Right(76))

                series <- svc.healthSeries("heart_rate", Some(1796448000L), Some(1796449000L), days = 1, sidFilter = Some("843382229"), limit = 20)
                _ = assertEquals(series.map(_.timestampSec), Vector(1796448600L))
                starts <- capturedSeriesStarts.get
                _ = assertEquals(starts.head, 1796448000L - 86400L)
              yield ()
            }

            // Readonly policy check
            roCfg = cfg.copy(controlPolicy = "readonly")
            _ <- MijiaService.resource(root, IO.pure(roCfg)).use { roSvc =>
              roSvc.deviceSetProps(SetPropsRequest(did = Some("845681922"), items = Vector(PropWriteItem(siid = 2, piid = 1, value = Json.True)))).attempt.map {
                case Left(f: MijiaFailure) => assertEquals(f.code, "mijia_forbidden")
                case other                 => fail(s"Expected mijia_forbidden, got $other")
              }
            }

            // GraalJS SDK integration check
            commands <- Deferred[IO, GraalCommandSdk]
            _ <- MijiaService.resource(root, IO.pure(cfg)).use { svc =>
              GraalManager.resource(root.resolve("graal"), commands.get, fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig())).use { manager =>
                val app = httpApp {
                  GraalJsRoutes.register(manager)
                  MijiaRoutes.register(svc)
                }
                for
                  _ <- commands.complete(GraalCommandSdk(app))
                  sub <- manager.submit(
                    JavaScript.source("""
                      const mj = tools.mijia;
                      if ("login" in mj || "loginToken" in mj || "logout" in mj) {
                        throw new Error("CLI-only auth leaked into GraalJS");
                      }
                      const [who, members, dogRecs, daily, workouts] = await Promise.all([
                        mj.whoami(),
                        mj.scale.members(),
                        mj.scale.records({ user: "小狗", onlyWithBodyFat: true, limit: 5 }),
                        mj.health.daily({ key: "sleep" }),
                        mj.health.workouts({})
                      ]);
                      console.log(JSON.stringify({
                        nick: who.body.nickname,
                        memberCount: members.body.length,
                        dogWeight: dogRecs.body[0].weightKg,
                        sleepScore: daily.body[0].value.sleep_score,
                        workoutDist: workouts.body[0].distanceMeters
                      }));
                    """),
                    "15s",
                    "25s"
                  )
                  done <- awaitUntil(manager.status(sub.id))(_.terminal)
                  log <- manager.logs(sub.id).map(_.toString)
                  _ = assertEquals(done.state, "succeeded", log)
                  s = j(log.linesIterator.find(_.startsWith("{")).getOrElse(fail(log))).hcursor
                  _ = assertEquals(s.get[String]("nick"), Right("于见怪不怪"))
                  _ = assertEquals(s.get[Int]("memberCount"), Right(2))
                  _ = assertEquals(s.get[Double]("dogWeight"), Right(41.7))
                  _ = assertEquals(s.get[Int]("sleepScore"), Right(85))
                  _ = assertEquals(s.get[Double]("workoutDist"), Right(5000.0))
                yield ()
              }
            }
          yield ()
        }
      }
    yield ()
  }
