package groot.okx

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import com.comcast.ip4s.*
import framework.rpcDsl.*
import framework.validation.Validator
import fs2.{Pipe, Stream}
import groot.config.{ApplicationConfig, ConfigLoader}
import groot.graaljs.{GraalCommandSdk, GraalJsRoutes, GraalManager, JavaScript}
import io.circe.Json
import io.circe.parser.parse
import io.swagger.v3.parser.OpenAPIV3Parser
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermission
import munit.CatsEffectSuite
import org.http4s.{Header, Headers, HttpRoutes, Method, Request, Response, Status, Uri}
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class OkxSuite extends CatsEffectSuite:
  private val testApiKey = "okx_key_SYNTHETIC_TEST_12345678"
  private val testSecret = "okx_sec_SYNTHETIC_TEST_87654321"
  private val testPass = "synth_pass_999"

  private def temporary: Resource[IO, Path] = Resource.make(
    IO.blocking {
      Files.createDirectories(Path.of("/tmp/opencode"))
      Files.createTempDirectory(Path.of("/tmp/opencode"), "okx-test-")
    }
  )(p =>
    IO.blocking {
      val fs = Files.walk(p)
      try fs.iterator().asScala.toList.reverse.foreach(Files.deleteIfExists)
      finally fs.close()
    }
  )

  private def j(raw: String): Json = parse(raw).fold(throw _, identity)

  private def okxJson(body: String, status: Status = Status.Ok): Response[IO] =
    Response[IO](
      status = status,
      headers = Headers(Header.Raw(CIString("Content-Type"), "application/json"))
    ).withEntity(j(body).noSpaces)

  private def verifyRestAuth(req: Request[IO], rawBody: String, expectedSecret: String = testSecret): Boolean =
    val keyOpt = req.headers.get(CIString("OK-ACCESS-KEY")).map(_.head.value)
    val signOpt = req.headers.get(CIString("OK-ACCESS-SIGN")).map(_.head.value)
    val tsOpt = req.headers.get(CIString("OK-ACCESS-TIMESTAMP")).map(_.head.value)
    val passOpt = req.headers.get(CIString("OK-ACCESS-PASSPHRASE")).map(_.head.value)
    (keyOpt, signOpt, tsOpt, passOpt) match
      case (Some(k), Some(sig), Some(ts), Some(pass)) if k == testApiKey && pass == testPass =>
        val rawPathAndQuery = req.uri.renderString
        val idx = rawPathAndQuery.indexOf("/api/")
        val pathPart = if idx >= 0 then rawPathAndQuery.substring(idx) else req.uri.path.renderString
        val expected = OkxClient.signRest(expectedSecret, ts, req.method.name, pathPart, rawBody)
        sig == expected
      case _ => false

  private def serveMockOkx(
      restHandler: (Request[IO], String) => IO[Response[IO]],
      wsHandler: (String, WebSocketBuilder2[IO]) => IO[Response[IO]]
  ): Resource[IO, Int] =
    EmberServerBuilder.default[IO]
      .withHost(ipv4"127.0.0.1")
      .withPort(port"0")
      .withHttpWebSocketApp { wsb =>
        HttpRoutes.of[IO] { req =>
          if req.uri.path.renderString.startsWith("/ws/v5/") then
            wsHandler(req.uri.renderString, wsb)
          else
            req.bodyText.compile.string.flatMap(raw => restHandler(req, raw))
        }.orNotFound
      }
      .build
      .map(_.address.getPort)

  test("OkxConfig Validator and ApplicationConfig HOCON loader validate URLs, ws URLs and tradePolicy") {
    val valid = OkxConfig(
      apiBase = "https://eea.okx.com",
      wsPublicUrl = "wss://ws.okx.com:8443/ws/v5/public",
      proxyUrl = "http://127.0.0.1:7890",
      tradePolicy = "simulated-only",
      allowWithdrawal = false
    )
    assert(Validator[OkxConfig].validate(valid).isRight)
    assert(Validator[OkxConfig].validate(OkxConfig(apiBase = "ftp://bad")).isLeft)
    assert(Validator[OkxConfig].validate(OkxConfig(wsPublicUrl = "https://not-ws.example.com")).isLeft)
    assert(Validator[OkxConfig].validate(OkxConfig(proxyUrl = "socks5://bad")).isLeft)
    assert(Validator[OkxConfig].validate(OkxConfig(tradePolicy = "yolo")).isLeft)

    val hocon =
      """okx {
        |  apiBase = "https://www.okx.com"
        |  proxyUrl = "http://127.0.0.1:1080"
        |  timeout = 20s
        |  maxJsonBytes = 8MiB
        |  tradePolicy = "live"
        |  allowWithdrawal = true
        |}
        |""".stripMargin
    val parsed = ConfigLoader.parseHocon[ApplicationConfig](hocon, ApplicationConfig())
    assert(parsed.isRight, s"Expected Right, got $parsed")
    val okxCfg = parsed.toOption.get.okx
    assertEquals(okxCfg.apiBase, "https://www.okx.com")
    assertEquals(okxCfg.proxyUrl, "http://127.0.0.1:1080")
    assertEquals(okxCfg.timeout, "20s")
    assertEquals(okxCfg.maxJsonBytes, 8 * 1024 * 1024)
    assertEquals(okxCfg.tradePolicy, "live")
    assertEquals(okxCfg.allowWithdrawal, true)
  }

  test("OpenAPI contract validates cleanly; profile.use is absent and every private command mandates explicit profile") {
    temporary.use { root =>
      OkxService.resource(root).use { svc =>
        val app = httpApp {
          openapi {
            endpoint("/openapi.json")
            info { title("Groot"); version("1.0.0") }
          }
          OkxRoutes.register(svc)
        }
        val parsed = new OpenAPIV3Parser().readContents(app.openApiJson, null, null)
        val messages = Option(parsed.getMessages).map(_.asScala.toVector).getOrElse(Vector.empty)
        assertEquals(messages, Vector.empty, s"OpenAPI validation errors: $messages")

        val doc = j(app.openApiJson)
        val pathsObj = doc.hcursor.downField("paths").focus.flatMap(_.asObject).get
        assert(!pathsObj.contains("/okx/profile/use"), "profile.use must not exist")
        assert(pathsObj.contains("/okx/profile/list"))

        def exposeOf(path: String, method: String): Vector[String] =
          doc.hcursor.downField("paths").downField(path).downField(method).get[Vector[String]]("x-expose-on").toOption.getOrElse(Vector.empty)

        def hasRequiredQueryProfile(path: String): Boolean =
          doc.hcursor.downField("paths").downField(path).downField("get").downField("parameters").focus
            .flatMap(_.asArray)
            .exists(_.exists { p =>
              val c = p.hcursor
              c.get[String]("name").toOption.contains("profile") && c.get[Boolean]("required").toOption.contains(true)
            })

        assertEquals(exposeOf("/okx/login", "get"), Vector("cli"))
        assertEquals(exposeOf("/okx/logout", "get"), Vector("cli"))
        assertEquals(exposeOf("/okx/stream", "get"), Vector("cli"))
        assertEquals(exposeOf("/okx/watch", "get"), Vector("cli", "codemode", "graaljs"))
        assertEquals(exposeOf("/okx/trade/order", "post"), Vector("cli", "codemode", "graaljs"))
        assertEquals(exposeOf("/okx/asset/withdraw", "post"), Vector("cli", "codemode", "graaljs"))

        assert(hasRequiredQueryProfile("/okx/login"))
        assert(hasRequiredQueryProfile("/okx/logout"))
        assert(hasRequiredQueryProfile("/okx/whoami"))
        assert(hasRequiredQueryProfile("/okx/account/balance"))
        assert(hasRequiredQueryProfile("/okx/account/positions"))
        assert(hasRequiredQueryProfile("/okx/trade/openOrders"))
        assert(hasRequiredQueryProfile("/okx/asset/balances"))
        assert(hasRequiredQueryProfile("/okx/asset/withdrawalHistory"))
        IO.unit
      }
    }
  }

  test("End-to-end REST: explicit profiles, HMAC signing, simulated header, market/public, baseSz ctVal conversion, sCode errors, withdrawals and policies") {
    for
      placedBodies <- Ref.of[IO, Vector[(Boolean, Json)]](Vector.empty)
      withdrawnBodies <- Ref.of[IO, Vector[Json]](Vector.empty)
      transferBodies <- Ref.of[IO, Vector[Json]](Vector.empty)
      skewTriggered <- Ref.of[IO, Boolean](false)
      restHandler = (req: Request[IO], rawBody: String) => {
        val isSim = req.headers.get(CIString("x-simulated-trading")).exists(_.head.value == "1")
        (req.method, req.uri.path.renderString) match
          case (Method.GET, "/api/v5/public/time") =>
            IO.pure(okxJson(s"""{"code":"0","msg":"","data":[{"ts":"${System.currentTimeMillis()}"}]}"""))

          case (Method.GET, "/api/v5/market/ticker") =>
            IO.pure(
              okxJson(
                """{"code":"0","msg":"","data":[{
                  |"instType":"SPOT","instId":"BTC-USDT","last":"54000","lastSz":"0.1",
                  |"askPx":"54001","askSz":"1.2","bidPx":"53999","bidSz":"0.8",
                  |"open24h":"60000","high24h":"60500","low24h":"52500",
                  |"volCcy24h":"980000000","vol24h":"17500","ts":"1796300000000"
                  |}]}""".stripMargin
              )
            )

          case (Method.GET, "/api/v5/market/candles") =>
            IO.pure(
              okxJson(
                """{"code":"0","msg":"","data":[
                  |["1796300000000","55000","55200","52800","53100","120.5","6450000","6450000","1"]
                  |]}""".stripMargin
              )
            )

          case (Method.GET, "/api/v5/market/books") =>
            IO.pure(
              okxJson(
                """{"code":"0","msg":"","data":[{
                  |"asks":[["54001.5","2.5","0","3"],["54002.0","1.0","0","1"]],
                  |"bids":[["54000.0","3.0","0","4"],["53998.5","1.5","0","2"]],
                  |"ts":"1796300000123"
                  |}]}""".stripMargin
              )
            )

          case (Method.GET, "/api/v5/public/instruments") =>
            IO.pure(
              okxJson(
                """{"code":"0","msg":"","data":[{
                  |"instType":"SWAP","instId":"BTC-USDT-SWAP","uly":"BTC-USDT","instFamily":"BTC-USDT",
                  |"ctVal":"0.01","ctValCcy":"BTC","ctMult":"1","ctType":"linear",
                  |"minSz":"1","lotSz":"1","tickSz":"0.1","lever":"100","state":"live"
                  |}]}""".stripMargin
              )
            )

          case (Method.GET, "/api/v5/public/funding-rate") =>
            IO.pure(
              okxJson(
                """{"code":"0","msg":"","data":[{
                  |"instType":"SWAP","instId":"BTC-USDT-SWAP","fundingRate":"-0.00015",
                  |"nextFundingRate":"-0.00010","fundingTime":"1796313600000","nextFundingTime":"1796342400000"
                  |}]}""".stripMargin
              )
            )

          case (Method.GET, "/api/v5/public/funding-rate-history") =>
            IO.pure(
              okxJson(
                """{"code":"0","msg":"","data":[{
                  |"instType":"SWAP","instId":"BTC-USDT-SWAP","fundingRate":"0.00005",
                  |"realizedRate":"0.00005","fundingTime":"1796284800000"
                  |}]}""".stripMargin
              )
            )

          case (Method.GET, "/api/v5/public/liquidation-orders") =>
            IO.pure(
              okxJson(
                """{"code":"0","msg":"","data":[{
                  |"instType":"SWAP","instId":"BTC-USDT-SWAP","uly":"BTC-USDT","instFamily":"BTC-USDT",
                  |"details":[{"side":"sell","posSide":"long","bkPx":"52950.5","sz":"120","bkLoss":"0","ccy":"USDT","ts":"1796300000000"}]
                  |}]}""".stripMargin
              )
            )

          case (Method.GET, "/api/v5/account/config") =>
            if !verifyRestAuth(req, rawBody) then
              IO.pure(okxJson("""{"code":"50113","msg":"Invalid Sign","data":[]}""", Status.Unauthorized))
            else
              IO.pure(
                okxJson(
                  s"""{"code":"0","msg":"","data":[{
                     |"uid":"${if isSim then "sim_9001" else "live_1001"}","mainUid":"live_1001",
                     |"acctLv":"3","posMode":"long_short_mode","perm":"read_only,trade,withdraw","kycLv":"2","ip":""
                     |}]}""".stripMargin
                )
              )

          case (Method.GET, "/api/v5/account/balance") =>
            if !verifyRestAuth(req, rawBody) then
              IO.pure(okxJson("""{"code":"50113","msg":"Invalid Sign","data":[]}""", Status.Unauthorized))
            else
              skewTriggered.getAndSet(true).flatMap { alreadySkewed =>
                if !alreadySkewed then
                  IO.pure(okxJson("""{"code":"50112","msg":"Timestamp request expired","data":[]}""", Status.Unauthorized))
                else
                  IO.pure(
                    okxJson(
                      """{"code":"0","msg":"","data":[{
                        |"totalEq":"125000.50","adjEq":"124800.00","mgnRatio":"18.5","uTime":"1796300000000",
                        |"details":[
                        |  {"ccy":"USDT","eq":"100000","eqUsd":"100000","cashBal":"100000","availBal":"95000","availEq":"95000","frozenBal":"5000","ordFrozen":"5000","upl":"0"},
                        |  {"ccy":"DOGE","eq":"0","eqUsd":"0","cashBal":"0","availBal":"0","availEq":"0","frozenBal":"0","ordFrozen":"0","upl":"0"}
                        |]}]}""".stripMargin
                    )
                  )
              }

          case (Method.POST, "/api/v5/trade/order") =>
            if !verifyRestAuth(req, rawBody) then
              IO.pure(okxJson("""{"code":"50113","msg":"Invalid Sign","data":[]}""", Status.Unauthorized))
            else
              val bodyJson = j(rawBody)
              val clOrdId = bodyJson.hcursor.get[String]("clOrdId").toOption.getOrElse("")
              if clOrdId == "reject51008" then
                IO.pure(
                  okxJson(
                    """{"code":"0","msg":"","data":[{"ordId":"","clOrdId":"reject51008","sCode":"51008","sMsg":"Order failed: insufficient margin"}]}"""
                  )
                )
              else
                placedBodies.update(_ :+ (isSim, bodyJson)).as(
                  okxJson(
                    s"""{"code":"0","msg":"","data":[{"ordId":"ord_888","clOrdId":"$clOrdId","sCode":"0","sMsg":"","ts":"1796300001000"}]}"""
                  )
                )

          case (Method.POST, "/api/v5/asset/transfer") =>
            if !verifyRestAuth(req, rawBody) then
              IO.pure(okxJson("""{"code":"50113","msg":"Invalid Sign","data":[]}""", Status.Unauthorized))
            else
              val bodyJson = j(rawBody)
              transferBodies.update(_ :+ bodyJson).as(
                okxJson("""{"code":"0","msg":"","data":[{"transId":"tr_777","ccy":"USDT","amt":"1000","from":"6","to":"18"}]}""")
              )

          case (Method.POST, "/api/v5/asset/withdrawal") =>
            if !verifyRestAuth(req, rawBody) then
              IO.pure(okxJson("""{"code":"50113","msg":"Invalid Sign","data":[]}""", Status.Unauthorized))
            else
              val bodyJson = j(rawBody)
              withdrawnBodies.update(_ :+ bodyJson).as(
                okxJson("""{"code":"0","msg":"","data":[{"wdId":"wd_555","ccy":"USDT","amt":"250.5","chain":"USDT-TRC20","clientId":"wdclient1"}]}""")
              )

          case (_, other) =>
            IO.pure(okxJson(s"""{"code":"50000","msg":"Unhandled mock route $other","data":[]}""", Status.NotFound))
      }
      wsNoop = (_: String, wsb: WebSocketBuilder2[IO]) => wsb.build(Stream.empty, _.drain)
      _ <- (temporary, serveMockOkx(restHandler, wsNoop)).tupled.use { (root, port) =>
        for
          cfgRef <- Ref.of[IO, OkxConfig](OkxConfig(apiBase = s"http://127.0.0.1:$port"))
          _ <- OkxService.resource(root, cfgRef.get).use { svc =>
            for
              ticker <- svc.marketTicker("btc-usdt")
              _ = assertEquals(ticker.instId, "BTC-USDT")
              _ = assertEquals(ticker.change24hPct, Some(-10.0))

              candles <- svc.marketCandles("BTC-USDT", bar = "15m", limit = 10)
              _ = assertEquals(candles.size, 1)
              _ = assertEquals(candles.head.close, "53100")
              _ = assertEquals(candles.head.confirm, true)

              book <- svc.marketOrderbook("BTC-USDT", sz = 5)
              _ = assertEquals(book.bestAsk, Some("54001.5"))
              _ = assertEquals(book.bestBid, Some("54000.0"))
              _ = assertEquals(book.spread, Some("1.5"))

              fr <- svc.publicFundingRate("BTC-USDT", historyLimit = 5)
              _ = assertEquals(fr.instId, "BTC-USDT-SWAP")
              _ = assertEquals(fr.fundingRate, "-0.00015")
              _ = assertEquals(fr.history.size, 1)

              liqs <- svc.publicLiquidations("SWAP")
              _ = assertEquals(liqs.size, 1)
              _ = assertEquals(liqs.head.bkPx, "52950.5")

              // Login explicit 'live' and 'demo' profiles, verify 0600 permissions and absence of activeProfile
              liveWho <- svc.login("live", testApiKey, testSecret, testPass, simulated = false)
              _ = assertEquals(liveWho.uid, "live_1001")
              _ = assertEquals(liveWho.acctMode, "multi_currency_margin")
              demoWho <- svc.login("demo", testApiKey, testSecret, testPass, simulated = true)
              _ = assertEquals(demoWho.uid, "sim_9001")
              _ = assertEquals(demoWho.simulated, true)

              statePath = root.resolve("okx/state.json")
              perms <- IO.blocking(Files.getPosixFilePermissions(statePath).asScala.toSet)
              _ = assertEquals(perms, Set(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE))
              rawState <- IO.blocking(Files.readString(statePath))
              _ = assert(!rawState.contains("activeProfile"))

              profiles <- svc.profileList
              _ = assertEquals(profiles.map(p => (p.name, p.simulated)), Vector(("demo", true), ("live", false)))

              // Raw api(auth=true) without profile fails immediately with invalid_okx
              missingApiProf <- svc.api(OkxApiRequest(path = "/api/v5/account/balance", auth = true, profile = None)).attempt
              _ = assert(missingApiProf.left.exists(_.asInstanceOf[OkxFailure].code == "invalid_okx"))

              // Balance with explicit profile triggers 50112 clock skew once, auto-syncs /api/v5/public/time, retries and filters dust
              bal <- svc.accountBalance(profile = "live")
              _ = assertEquals(bal.totalEqUsd, "125000.50")
              _ = assertEquals(bal.details.map(_.ccy), Vector("USDT"))

              // Swap order with explicit profile + baseSz=0.05 BTC -> converted via ctVal=0.01 to sz="5" contracts + TP/SL
              ack <- svc.tradeOrder(
                PlaceOrderRequest(
                  profile = "live",
                  instId = "BTC-USDT-SWAP",
                  tdMode = Some("cross"),
                  side = "buy",
                  ordType = "limit",
                  baseSz = Some("0.05"),
                  px = Some("53000"),
                  posSide = Some("long"),
                  tpTriggerPx = Some("58000"),
                  slTriggerPx = Some("51000"),
                  clOrdId = Some("swapbuy01")
                )
              )
              _ = assertEquals(ack.ordId, "ord_888")
              _ = assertEquals(ack.resolvedSz, Some("5"))

              // Non-multiple baseSz (0.005 BTC = 0.5 contracts < minSz 1) rejected locally
              badSz <- svc.tradeOrder(
                PlaceOrderRequest(profile = "live", instId = "BTC-USDT-SWAP", tdMode = Some("cross"), side = "buy", baseSz = Some("0.005"))
              ).attempt
              _ = assert(badSz.left.exists(_.asInstanceOf[OkxFailure].code == "invalid_okx"))

              // Item-level sCode="51008" inside HTTP 200 code="0" surfaces as OkxFailure("invalid_okx")
              rejected <- svc.tradeOrder(
                PlaceOrderRequest(profile = "live", instId = "BTC-USDT", side = "buy", sz = Some("1"), clOrdId = Some("reject51008"))
              ).attempt
              _ = assert(rejected.left.exists(e => e.asInstanceOf[OkxFailure].code == "invalid_okx" && e.getMessage.contains("51008")))

              // Asset transfer & on-chain withdrawal with explicit profile
              tr <- svc.assetTransfer(TransferRequest(profile = "live", ccy = "usdt", amt = "1000", from = "funding", to = "trading"))
              _ = assertEquals(tr.transId, "tr_777")
              wd <- svc.assetWithdraw(
                WithdrawRequest(profile = "live", ccy = "usdt", amt = "250.5", toAddr = "T9yD14Nj9j7xAB4dbGeiX9h8unkKHxuWwb", dest = "on_chain", chain = Some("USDT-TRC20"), clientId = Some("wdclient1"))
              )
              _ = assertEquals(wd.wdId, "wd_555")

              // Policy checks: simulated-only blocks live profile, allows demo profile; allowWithdrawal=false blocks withdrawal
              _ <- cfgRef.update(_.copy(tradePolicy = "simulated-only", allowWithdrawal = false))
              liveBlocked <- svc.tradeOrder(PlaceOrderRequest(profile = "live", instId = "BTC-USDT", side = "buy", sz = Some("0.1"))).attempt
              _ = assert(liveBlocked.left.exists(_.asInstanceOf[OkxFailure].code == "okx_forbidden"))
              demoAllowed <- svc.tradeOrder(PlaceOrderRequest(profile = "demo", instId = "BTC-USDT", side = "buy", sz = Some("0.1")))
              _ = assertEquals(demoAllowed.ordId, "ord_888")
              wdBlocked <- svc.assetWithdraw(
                WithdrawRequest(profile = "demo", ccy = "USDT", amt = "10", toAddr = "T9yD14Nj9j7xAB4dbGeiX9h8unkKHxuWwb")
              ).attempt
              _ = assert(wdBlocked.left.exists(_.asInstanceOf[OkxFailure].code == "okx_forbidden"))

              // Explicit logout removes only the named profile
              outRes <- svc.logout("demo")
              _ = assertEquals(outRes.loggedOut, true)
              _ = assertEquals(outRes.removedProfile, "demo")
              _ = assertEquals(outRes.remainingProfiles, Vector("live"))

              recordedOrders <- placedBodies.get
              _ = assertEquals(recordedOrders.size, 2)
              _ = assertEquals(recordedOrders.head._1, false)
              _ = assertEquals(recordedOrders.head._2.hcursor.get[String]("sz").toOption, Some("5"))
              _ = assertEquals(
                recordedOrders.head._2.hcursor.downField("attachAlgoOrds").downArray.get[String]("tpOrdPx").toOption,
                Some("-1")
              )
              _ = assertEquals(recordedOrders(1)._1, true)

              recordedTransfers <- transferBodies.get
              _ = assertEquals(recordedTransfers.head.hcursor.get[String]("from").toOption, Some("6"))
              _ = assertEquals(recordedTransfers.head.hcursor.get[String]("to").toOption, Some("18"))

              recordedWithdraws <- withdrawnBodies.get
              _ = assertEquals(recordedWithdraws.head.hcursor.get[String]("dest").toOption, Some("4"))
            yield ()
          }
        yield ()
      }
    yield ()
  }

  test("WebSocket stream (SSE) and watch (GraalJS/CodeMode) enforce explicit profile on private channels and stream public tickers") {
    for
      wsDisconnects <- Ref.of[IO, Int](0)
      restHandler = (req: Request[IO], rawBody: String) =>
        (req.method, req.uri.path.renderString) match
          case (Method.GET, "/api/v5/account/config") if verifyRestAuth(req, rawBody) =>
            IO.pure(
              okxJson("""{"code":"0","msg":"","data":[{"uid":"u_ws","acctLv":"2","posMode":"net_mode","perm":"read_only,trade"}]}""")
            )
          case _ =>
            IO.pure(okxJson("""{"code":"50000","msg":"unexpected","data":[]}""", Status.BadRequest))
      wsHandler = (uriStr: String, wsb: WebSocketBuilder2[IO]) => {
        val isPrivate = uriStr.contains("/ws/v5/private")
        for
          outQueue <- cats.effect.std.Queue.unbounded[IO, Option[WebSocketFrame]]
          authed <- Ref.of[IO, Boolean](!isPrivate)
          receive: Pipe[IO, WebSocketFrame, Unit] = _.evalMap {
            case WebSocketFrame.Text("ping", _) =>
              outQueue.offer(Some(WebSocketFrame.Text("pong")))
            case WebSocketFrame.Text(raw, _) =>
              val msg = j(raw)
              val op = msg.hcursor.get[String]("op").toOption.getOrElse("")
              if op == "login" then
                val arg = msg.hcursor.downField("args").downArray
                val key = arg.get[String]("apiKey").toOption.getOrElse("")
                val pass = arg.get[String]("passphrase").toOption.getOrElse("")
                val ts = arg.get[String]("timestamp").toOption.getOrElse("")
                val sig = arg.get[String]("sign").toOption.getOrElse("")
                val expected = OkxClient.signWsLogin(testSecret, ts)
                if key == testApiKey && pass == testPass && sig == expected then
                  authed.set(true) *> outQueue.offer(Some(WebSocketFrame.Text("""{"event":"login","msg":"","code":"0","connId":"c1"}""")))
                else
                  outQueue.offer(Some(WebSocketFrame.Text("""{"event":"login","msg":"Invalid sign","code":"60007","connId":"c1"}""")))
              else if op == "subscribe" then
                authed.get.flatMap { ok =>
                  if !ok then
                    outQueue.offer(Some(WebSocketFrame.Text("""{"event":"error","msg":"Not logged in","code":"60009"}""")))
                  else
                    val argJson = msg.hcursor.downField("args").downArray.focus.getOrElse(Json.obj())
                    val ch = argJson.hcursor.get[String]("channel").toOption.getOrElse("tickers")
                    val subAck = Json.obj("event" -> Json.fromString("subscribe"), "arg" -> argJson).noSpaces
                    val ev1 =
                      s"""{"arg":${argJson.noSpaces},"action":"snapshot","data":[{"instId":"BTC-USDT","last":"53100","ts":"1796300010000"}]}"""
                    val ev2 =
                      s"""{"arg":${argJson.noSpaces},"action":"update","data":[{"instId":"BTC-USDT","last":"53250","ts":"1796300011000"}]}"""
                    outQueue.offer(Some(WebSocketFrame.Text(subAck))) *>
                      outQueue.offer(Some(WebSocketFrame.Text("pong"))) *>
                      outQueue.offer(Some(WebSocketFrame.Text(ev1))) *>
                      outQueue.offer(Some(WebSocketFrame.Text(ev2))) *>
                      (if ch == "orders" then outQueue.offer(None) else IO.unit)
                }
              else IO.unit
            case _ => IO.unit
          }.onFinalize(wsDisconnects.update(_ + 1) *> outQueue.offer(None))
          send = Stream.fromQueueNoneTerminated(outQueue)
          resp <- wsb.build(send, receive)
        yield resp
      }
      _ <- (temporary, serveMockOkx(restHandler, wsHandler)).tupled.use { (root, port) =>
        val cfg = OkxConfig(
          apiBase = s"http://127.0.0.1:$port",
          wsPublicUrl = s"ws://127.0.0.1:$port/ws/v5/public",
          wsPrivateUrl = s"ws://127.0.0.1:$port/ws/v5/private",
          wsBusinessUrl = s"ws://127.0.0.1:$port/ws/v5/business"
        )
        for
          sdkDeferred <- Deferred[IO, GraalCommandSdk]
          _ <- (
            OkxService.resource(root, IO.pure(cfg)),
            GraalManager.resource(root.resolve("graaljs"), commands = sdkDeferred.get)
          ).tupled.use { (svc, graal) =>
            val app = httpApp {
              OkxRoutes.register(svc)
              GraalJsRoutes.register(graal)
            }
            for
              _ <- sdkDeferred.complete(GraalCommandSdk(app))
              _ <- svc.login("main", testApiKey, testSecret, testPass)

              // Private SSE stream without explicit profile returns 400 before SSE headers
              missingProfResp <- app.httpApp(Request[IO](Method.GET, Uri.unsafeFromString("/okx/stream?channel=orders&instType=SPOT")))
              _ = assertEquals(missingProfResp.status, Status.BadRequest)

              // 1. Public SSE stream over HTTP with maxEvents=2 (no profile required)
              sseResp <- app.httpApp(Request[IO](Method.GET, Uri.unsafeFromString("/okx/stream?channel=tickers&instId=BTC-USDT&maxEvents=2")))
              _ = assertEquals(sseResp.status, Status.Ok)
              sseBody <- sseResp.as[String].timeout(10.seconds)
              lines = sseBody.split("\n\n").toVector.map(_.trim).filter(_.startsWith("data: "))
              _ = assertEquals(lines.size, 2, s"Unexpected SSE body: $sseBody")
              _ = assert(lines(0).contains("\"53100\""))
              _ = assert(lines(1).contains("\"53250\""))

              // 2. Private channel watch via GraalJS SDK with explicit profile="main" (and verify profile.use is absent)
              task <- graal.submit(
                JavaScript.source(
                  """if ("login" in tools.okx || "logout" in tools.okx || "stream" in tools.okx) {
                    |  throw new Error("CLI-only command leaked into GraalJS");
                    |}
                    |if ("use" in tools.okx.profile) {
                    |  throw new Error("profile.use should not exist");
                    |}
                    |const res = (await tools.okx.watch({ profile: "main", channel: "orders", instType: "SPOT", maxEvents: 2, duration: "5s" })).body;
                    |console.log(JSON.stringify({ scope: res.scope, count: res.count, last: res.events[1].data[0].last }));
                    |""".stripMargin
                ),
                "10s",
                "20s"
              )
              done <- {
                def waitDone: IO[String] = graal.status(task.id).flatMap { st =>
                  if st.state == "succeeded" || st.state == "failed" then graal.logs(task.id).map(_.toString)
                  else IO.sleep(25.millis) *> waitDone
                }
                waitDone.timeout(15.seconds)
              }
              _ = assert(done.contains(""""scope":"private""""), s"GraalJS logs: $done")
              _ = assert(done.contains(""""count":2"""), s"GraalJS logs: $done")
              _ = assert(done.contains(""""last":"53250""""), s"GraalJS logs: $done")
            yield ()
          }
        yield ()
      }
    yield ()
  }
