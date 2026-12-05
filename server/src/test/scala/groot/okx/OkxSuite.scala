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
  private val validAccessToken = "okx_oauth_at_SYNTHETIC_111"
  private val refreshedAccessToken = "okx_oauth_at_REFRESHED_222"
  private val validRefreshToken = "okx_oauth_rt_SYNTHETIC_999"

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

  private def bearerTokenOf(req: Request[IO]): Option[String] =
    req.headers.get(CIString("Authorization")).map(_.head.value).collect {
      case s if s.startsWith("Bearer ") => s.stripPrefix("Bearer ").trim
    }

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
      tradePolicy = "simulated-only"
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
  }

  test("OpenAPI contract validates cleanly; unsupported withdrawal/profile.use endpoints are absent and explicit profile is required") {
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
        assert(!pathsObj.contains("/okx/asset/withdraw"), "asset.withdraw must not exist")
        assert(!pathsObj.contains("/okx/asset/cancelWithdraw"), "asset.cancelWithdraw must not exist")
        assert(pathsObj.contains("/okx/profile/list"))
        assert(pathsObj.contains("/okx/asset/valuation"))
        assert(pathsObj.contains("/okx/asset/transfer"))

        def exposeOf(path: String, method: String): Vector[String] =
          doc.hcursor.downField("paths").downField(path).downField(method).get[Vector[String]]("x-expose-on").toOption.getOrElse(Vector.empty)

        def paramsOf(path: String): Vector[Json] =
          doc.hcursor.downField("paths").downField(path).downField("get").downField("parameters").focus
            .flatMap(_.asArray)
            .getOrElse(Vector.empty)

        def hasRequiredQueryProfile(path: String): Boolean =
          paramsOf(path).exists { p =>
            val c = p.hcursor
            c.get[String]("name").toOption.contains("profile") && c.get[Boolean]("required").toOption.contains(true)
          }

        val loginParamNames = paramsOf("/okx/login").flatMap(_.hcursor.get[String]("name").toOption)
        assertEquals(loginParamNames, Vector("profile", "apiKey", "secretKey", "passphrase", "simulated", "label"))

        assertEquals(exposeOf("/okx/login", "get"), Vector("cli"))
        assertEquals(exposeOf("/okx/loginKey", "post"), Vector("cli"))
        assertEquals(exposeOf("/okx/logout", "get"), Vector("cli"))
        assertEquals(exposeOf("/okx/stream", "get"), Vector("cli"))
        assertEquals(exposeOf("/okx/watch", "get"), Vector("cli", "codemode", "graaljs"))
        assertEquals(exposeOf("/okx/trade/order", "post"), Vector("cli", "codemode", "graaljs"))

        assert(hasRequiredQueryProfile("/okx/login"))
        assert(hasRequiredQueryProfile("/okx/logout"))
        assert(hasRequiredQueryProfile("/okx/whoami"))
        assert(hasRequiredQueryProfile("/okx/account/balance"))
        assert(hasRequiredQueryProfile("/okx/trade/openOrders"))
        assert(hasRequiredQueryProfile("/okx/asset/balances"))
        assert(hasRequiredQueryProfile("/okx/asset/valuation"))
        IO.unit
      }
    }
  }

  test("End-to-end OAuth Device Flow: DCR, SSE polling, automatic refresh_token rotation, explicit profiles, ctVal sizing, sCode errors and valuation/transfer") {
    for
      pollCalls <- Ref.of[IO, Int](0)
      refreshCalls <- Ref.of[IO, Int](0)
      dcrCalls <- Ref.of[IO, Int](0)
      placedBodies <- Ref.of[IO, Vector[(Boolean, String, Json)]](Vector.empty)
      transferBodies <- Ref.of[IO, Vector[Json]](Vector.empty)
      issueShortLivedToken <- Ref.of[IO, Boolean](true)
      restHandler = (req: Request[IO], rawBody: String) => {
        val isSim = req.headers.get(CIString("x-simulated-trading")).exists(_.head.value == "1")
        val bearerOpt = bearerTokenOf(req)
        val validBearers = Set(validAccessToken, refreshedAccessToken)
        (req.method, req.uri.path.renderString) match
          case (Method.POST, "/api/v5/mcp/auth/register") =>
            dcrCalls.update(_ + 1).as(
              okxJson("""{"client_id":"cid_groot_01","client_id_issued_at":1796300000,"client_name":"okx-cli"}""", Status.Created)
            )

          case (Method.POST, "/api/v5/mcp/auth/device/authorize") =>
            val bodyJson = j(rawBody)
            assertEquals(bodyJson.hcursor.get[String]("client_id").toOption, Some("cid_groot_01"))
            IO.pure(
              okxJson(
                """{"deviceCode":"dev_code_abc","userCode":"OKX9-7788","url":"https://www.okx.com/account/oauth?flow=device&userCode=OKX9-7788","expiresIn":120,"interval":1}"""
              )
            )

          case (Method.POST, "/api/v5/mcp/auth/token") =>
            if rawBody.contains("grant_type=refresh_token") then
              assert(rawBody.contains(s"refresh_token=$validRefreshToken"), rawBody)
              refreshCalls.update(_ + 1).as(
                okxJson(
                  s"""{"access_token":"$refreshedAccessToken","refresh_token":"$validRefreshToken","token_type":"Bearer","expires_in":3600,"scope":"live:read live:trade"}"""
                )
              )
            else
              pollCalls.modify(n => (n + 1, n + 1)).flatMap { attempt =>
                if attempt == 1 then
                  IO.pure(okxJson("""{"error":"authorization_pending","error_description":"authorization pending"}""", Status.BadRequest))
                else
                  issueShortLivedToken.getAndSet(false).map { shortTtl =>
                    // First login issues expires_in=120 (< 300s lead window) so the next private call exercises auto-refresh!
                    val ttl = if shortTtl then 120 else 3600
                    okxJson(
                      s"""{"access_token":"$validAccessToken","refresh_token":"$validRefreshToken","token_type":"Bearer","expires_in":$ttl,"scope":"live:read live:trade"}"""
                    )
                  }
              }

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

          case (Method.GET, "/api/v5/account/config") =>
            if !bearerOpt.exists(validBearers.contains) then
              IO.pure(okxJson("""{"code":"50113","msg":"Invalid Bearer token","data":[]}""", Status.Unauthorized))
            else
              IO.pure(
                okxJson(
                  s"""{"code":"0","msg":"","data":[{
                     |"uid":"${if isSim then "sim_9001" else "live_1001"}","mainUid":"live_1001",
                     |"acctLv":"3","posMode":"long_short_mode","perm":"read_only,trade","kycLv":"2"
                     |}]}""".stripMargin
                )
              )

          case (Method.GET, "/api/v5/account/balance") =>
            if !bearerOpt.contains(refreshedAccessToken) then
              IO.pure(okxJson("""{"code":"50113","msg":"Expected refreshed Bearer token","data":[]}""", Status.Unauthorized))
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

          case (Method.GET, "/api/v5/asset/asset-valuation") =>
            if !bearerOpt.exists(validBearers.contains) then
              IO.pure(okxJson("""{"code":"50113","msg":"Unauthorized","data":[]}""", Status.Unauthorized))
            else
              IO.pure(
                okxJson(
                  """{"code":"0","msg":"","data":[{"totalBal":"150200.75","ts":"1796300000999","details":{"funding":"25000","trading":"125000.75","earn":"200"}}]}"""
                )
              )

          case (Method.POST, "/api/v5/trade/order") =>
            bearerOpt match
              case Some(tok) if validBearers.contains(tok) =>
                val bodyJson = j(rawBody)
                val clOrdId = bodyJson.hcursor.get[String]("clOrdId").toOption.getOrElse("")
                if clOrdId == "reject51008" then
                  IO.pure(
                    okxJson(
                      """{"code":"0","msg":"","data":[{"ordId":"","clOrdId":"reject51008","sCode":"51008","sMsg":"Order failed: insufficient margin"}]}"""
                    )
                  )
                else
                  placedBodies.update(_ :+ (isSim, tok, bodyJson)).as(
                    okxJson(
                      s"""{"code":"0","msg":"","data":[{"ordId":"ord_888","clOrdId":"$clOrdId","sCode":"0","sMsg":"","ts":"1796300001000"}]}"""
                    )
                  )
              case _ =>
                IO.pure(okxJson("""{"code":"50113","msg":"Unauthorized","data":[]}""", Status.Unauthorized))

          case (Method.POST, "/api/v5/asset/transfer") =>
            if !bearerOpt.exists(validBearers.contains) then
              IO.pure(okxJson("""{"code":"50113","msg":"Unauthorized","data":[]}""", Status.Unauthorized))
            else
              val bodyJson = j(rawBody)
              transferBodies.update(_ :+ bodyJson).as(
                okxJson("""{"code":"0","msg":"","data":[{"transId":"tr_777","ccy":"USDT","amt":"1000","from":"6","to":"18"}]}""")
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

              // 1. Device Code login for 'live' profile streams userCode + URL, polls pending -> success, and writes 0600 state.json
              liveSse <- svc.login("live", simulated = false, label = Some("primary"))
              liveLines <- liveSse.events.map(_.toString).compile.toVector.timeout(10.seconds)
              _ = assert(liveLines.exists(_.contains("OKX9-7788")), s"Missing userCode in $liveLines")
              _ = assert(liveLines.exists(_.contains("https://www.okx.com/account/oauth?flow=device&userCode=OKX9-7788")), s"Missing URL in $liveLines")
              _ = assert(liveLines.last.contains("✓ Logged in to OKX profile 'live'"), s"Unexpected final line: ${liveLines.last}")

              // 2. Second login ('demo') reuses cached DCR client_id without calling /register again
              demoSse <- svc.login("demo", simulated = true)
              demoLines <- demoSse.events.map(_.toString).compile.toVector.timeout(10.seconds)
              _ = assert(demoLines.last.contains("simulated=true"), s"Unexpected demo line: ${demoLines.last}")
              dcrCount <- dcrCalls.get
              _ = assertEquals(dcrCount, 1)

              statePath = root.resolve("okx/state.json")
              perms <- IO.blocking(Files.getPosixFilePermissions(statePath).asScala.toSet)
              _ = assertEquals(perms, Set(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE))

              // 3. 'live' had expires_in=120 (< 300s lead), so accountBalance automatically refreshes token via refresh_token!
              bal <- svc.accountBalance(profile = "live")
              _ = assertEquals(bal.totalEqUsd, "125000.50")
              _ = assertEquals(bal.details.map(_.ccy), Vector("USDT"))
              refCount <- refreshCalls.get
              _ = assertEquals(refCount, 1)

              who <- svc.whoami("live")
              _ = assertEquals(who.uid, "live_1001")
              _ = assertEquals(who.scopes, Vector("live:read", "live:trade"))

              // 4. Asset valuation & internal transfer
              valuation <- svc.assetValuation("live", "USD")
              _ = assertEquals(valuation.totalBal, "150200.75")
              _ = assertEquals(valuation.trading, Some("125000.75"))
              tr <- svc.assetTransfer(TransferRequest(profile = "live", ccy = "usdt", amt = "1000", from = "funding", to = "trading"))
              _ = assertEquals(tr.transId, "tr_777")

              // 5. Escape hatch rejects withdrawal endpoints and missing profile when auth=true
              wdViaApi <- svc.api(OkxApiRequest(path = "/api/v5/asset/withdrawal", method = "POST", profile = Some("live"))).attempt
              _ = assert(wdViaApi.left.exists(_.asInstanceOf[OkxFailure].code == "invalid_okx"))
              noProfApi <- svc.api(OkxApiRequest(path = "/api/v5/account/balance", auth = true, profile = None)).attempt
              _ = assert(noProfApi.left.exists(_.asInstanceOf[OkxFailure].code == "invalid_okx"))

              // 6. Swap order with baseSz=0.05 BTC -> converted via ctVal=0.01 to sz="5" contracts + TP/SL + sCode error check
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

              rejected <- svc.tradeOrder(
                PlaceOrderRequest(profile = "live", instId = "BTC-USDT", side = "buy", sz = Some("1"), clOrdId = Some("reject51008"))
              ).attempt
              _ = assert(rejected.left.exists(e => e.asInstanceOf[OkxFailure].code == "invalid_okx" && e.getMessage.contains("51008")))

              // 7. Policy checks: simulated-only blocks live profile, allows demo profile
              _ <- cfgRef.update(_.copy(tradePolicy = "simulated-only"))
              liveBlocked <- svc.tradeOrder(PlaceOrderRequest(profile = "live", instId = "BTC-USDT", side = "buy", sz = Some("0.1"))).attempt
              _ = assert(liveBlocked.left.exists(_.asInstanceOf[OkxFailure].code == "okx_forbidden"))
              demoAllowed <- svc.tradeOrder(PlaceOrderRequest(profile = "demo", instId = "BTC-USDT", side = "buy", sz = Some("0.1")))
              _ = assertEquals(demoAllowed.ordId, "ord_888")

              outRes <- svc.logout("demo")
              _ = assertEquals(outRes.loggedOut, true)
              _ = assertEquals(outRes.remainingProfiles, Vector("live"))

              recordedOrders <- placedBodies.get
              _ = assertEquals(recordedOrders.size, 2)
              _ = assertEquals(recordedOrders.head._2, refreshedAccessToken)
              _ = assertEquals(recordedOrders(1)._1, true)
            yield ()
          }
        yield ()
      }
    yield ()
  }

  test("Public WebSocket stream (SSE) and watch (GraalJS/CodeMode) stream tickers/candles and reject private channels") {
    for
      restNoop = (_: Request[IO], _: String) => IO.pure(okxJson("""{"code":"0","msg":"","data":[]}"""))
      wsHandler = (_: String, wsb: WebSocketBuilder2[IO]) => {
        for
          outQueue <- cats.effect.std.Queue.unbounded[IO, Option[WebSocketFrame]]
          receive: Pipe[IO, WebSocketFrame, Unit] = _.evalMap {
            case WebSocketFrame.Text("ping", _) =>
              outQueue.offer(Some(WebSocketFrame.Text("pong")))
            case WebSocketFrame.Text(raw, _) =>
              val msg = j(raw)
              if msg.hcursor.get[String]("op").toOption.contains("subscribe") then
                val argJson = msg.hcursor.downField("args").downArray.focus.getOrElse(Json.obj())
                val subAck = Json.obj("event" -> Json.fromString("subscribe"), "arg" -> argJson).noSpaces
                val ev1 =
                  s"""{"arg":${argJson.noSpaces},"action":"snapshot","data":[{"instId":"BTC-USDT","last":"53100","ts":"1796300010000"}]}"""
                val ev2 =
                  s"""{"arg":${argJson.noSpaces},"action":"update","data":[{"instId":"BTC-USDT","last":"53250","ts":"1796300011000"}]}"""
                outQueue.offer(Some(WebSocketFrame.Text(subAck))) *>
                  outQueue.offer(Some(WebSocketFrame.Text("pong"))) *>
                  outQueue.offer(Some(WebSocketFrame.Text(ev1))) *>
                  outQueue.offer(Some(WebSocketFrame.Text(ev2)))
              else IO.unit
            case _ => IO.unit
          }.onFinalize(outQueue.offer(None))
          send = Stream.fromQueueNoneTerminated(outQueue)
          resp <- wsb.build(send, receive)
        yield resp
      }
      _ <- (temporary, serveMockOkx(restNoop, wsHandler)).tupled.use { (root, port) =>
        val cfg = OkxConfig(
          apiBase = s"http://127.0.0.1:$port",
          wsPublicUrl = s"ws://127.0.0.1:$port/ws/v5/public",
          wsBusinessUrl = s"ws://127.0.0.1:$port/ws/v5/business"
        )
        for
          sdkDeferred <- Deferred[IO, GraalCommandSdk]
          _ <- (
            OkxService.resource(root, IO.pure(cfg)),
            GraalManager.resource(root.resolve("graaljs"), commands = sdkDeferred.get, config = fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig()))
          ).tupled.use { (svc, graal) =>
            val app = httpApp {
              OkxRoutes.register(svc)
              GraalJsRoutes.register(graal)
            }
            for
              _ <- sdkDeferred.complete(GraalCommandSdk(app))

              // Private channels are rejected cleanly with 400 before SSE headers
              privRejected <- app.httpApp(Request[IO](Method.GET, Uri.unsafeFromString("/okx/stream?channel=orders&instType=SPOT")))
              _ = assertEquals(privRejected.status, Status.BadRequest)

              // 1. Public SSE stream over HTTP with maxEvents=2
              sseResp <- app.httpApp(Request[IO](Method.GET, Uri.unsafeFromString("/okx/stream?channel=tickers&instId=BTC-USDT&maxEvents=2")))
              _ = assertEquals(sseResp.status, Status.Ok)
              sseBody <- sseResp.as[String].timeout(10.seconds)
              lines = sseBody.split("\n\n").toVector.map(_.trim).filter(_.startsWith("data: "))
              _ = assertEquals(lines.size, 2, s"Unexpected SSE body: $sseBody")
              _ = assert(lines(0).contains("\"53100\""))
              _ = assert(lines(1).contains("\"53250\""))

              // 2. Public candle1m watch via GraalJS SDK (auto-routes to 'business' public WS)
              task <- graal.submit(
                JavaScript.source(
                  """if ("login" in tools.okx || "loginKey" in tools.okx || "logout" in tools.okx || "stream" in tools.okx) {
                    |  throw new Error("CLI-only command leaked into GraalJS");
                    |}
                    |if ("withdraw" in tools.okx.asset || "use" in tools.okx.profile) {
                    |  throw new Error("Unsupported commands should not exist");
                    |}
                    |const res = (await tools.okx.watch({ channel: "candle1m", instId: "BTC-USDT", maxEvents: 2, duration: "5s" })).body;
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
              _ = assert(done.contains(""""scope":"business""""), s"GraalJS logs: $done")
              _ = assert(done.contains(""""count":2"""), s"GraalJS logs: $done")
              _ = assert(done.contains(""""last":"53250""""), s"GraalJS logs: $done")
            yield ()
          }
        yield ()
      }
    yield ()
  }

  test("Dual-mode OAuth and V5 HMAC API Key profiles coexist concurrently, verify exact HMAC signatures, mask secrets, load legacy state.json, and surface code=1 item sMsg") {
    val subApiKey = "okx_sub_key_1234569999"
    val subSecret = "okx_sub_secret_SUPER_SECRET_HEX"
    val subPass = "okx_sub_pass_42!"

    def hdr(req: Request[IO], name: String): Option[String] =
      req.headers.get(CIString(name)).map(_.head.value)

    def verifyHmac(req: Request[IO], rawBody: String): Boolean =
      (
        hdr(req, "OK-ACCESS-KEY"),
        hdr(req, "OK-ACCESS-SIGN"),
        hdr(req, "OK-ACCESS-TIMESTAMP"),
        hdr(req, "OK-ACCESS-PASSPHRASE")
      ) match
        case (Some(`subApiKey`), Some(sig), Some(ts), Some(`subPass`)) =>
          val pathAndQuery = req.uri.toOriginForm.renderString
          val expected = OkxClient.computeHmacBase64(subSecret, s"$ts${req.method.name}$pathAndQuery$rawBody")
          ts.endsWith("Z") && sig == expected
        case _ => false

    val restHandler = (req: Request[IO], rawBody: String) => {
      val bearerOpt = bearerTokenOf(req)
      val isHmacValid = verifyHmac(req, rawBody)
      (req.method, req.uri.path.renderString) match
        case (Method.GET, "/api/v5/account/config") =>
          if bearerOpt.contains(validAccessToken) then
            IO.pure(okxJson("""{"code":"0","msg":"","data":[{"uid":"main_1001","mainUid":"main_1001","acctLv":"2","posMode":"long_short_mode","perm":"read_only,trade","kycLv":"3"}]}"""))
          else if isHmacValid then
            IO.pure(okxJson("""{"code":"0","msg":"","data":[{"uid":"sub_2002","mainUid":"main_1001","acctLv":"2","posMode":"net_mode","perm":"read_only,trade","kycLv":"3"}]}"""))
          else
            IO.pure(okxJson("""{"code":"50113","msg":"Invalid signature or token","data":[]}""", Status.Unauthorized))

        case (Method.GET, "/api/v5/account/balance") =>
          if bearerOpt.contains(validAccessToken) then
            IO.pure(okxJson("""{"code":"0","msg":"","data":[{"totalEq":"20000.00","uTime":"1796300000000","details":[{"ccy":"USDT","eq":"834.43","eqUsd":"834.43","cashBal":"834.43","availBal":"834.43","availEq":"834.43","frozenBal":"0","ordFrozen":"0","upl":"0"}]}]}"""))
          else if isHmacValid && req.uri.query.params.get("ccy").contains("USDT") then
            IO.pure(okxJson("""{"code":"0","msg":"","data":[{"totalEq":"500.00","uTime":"1796300000000","details":[{"ccy":"USDT","eq":"500.00","eqUsd":"500.00","cashBal":"500.00","availBal":"500.00","availEq":"500.00","frozenBal":"0","ordFrozen":"0","upl":"0"}]}]}"""))
          else
            IO.pure(okxJson("""{"code":"50113","msg":"Invalid signature or query","data":[]}""", Status.Unauthorized))

        case (Method.POST, "/api/v5/trade/order") =>
          if !isHmacValid then
            IO.pure(okxJson("""{"code":"50113","msg":"Invalid HMAC signature on POST","data":[]}""", Status.Unauthorized))
          else
            val bodyJson = j(rawBody)
            if bodyJson.hcursor.get[String]("tdMode").toOption.contains("cross") && bodyJson.hcursor.get[String]("instId").toOption.contains("ETH-USDT") then
              IO.pure(okxJson("""{"code":"1","msg":"All operations failed","data":[{"ordId":"","sCode":"54117","sMsg":"Spot margin trading is no longer supported in Futures mode."}]}"""))
            else
              IO.pure(okxJson("""{"code":"0","msg":"","data":[{"ordId":"sub_ord_01","clOrdId":"scalp1","sCode":"0","sMsg":"","ts":"1796300005000"}]}"""))

        case (_, other) =>
          IO.pure(okxJson(s"""{"code":"50000","msg":"Unhandled $other","data":[]}""", Status.NotFound))
    }

    val wsNoop = (_: String, wsb: WebSocketBuilder2[IO]) => wsb.build(Stream.empty, _.drain)
    (temporary, serveMockOkx(restHandler, wsNoop)).tupled.use { (root, port) =>
      // Seed a legacy state.json (without authType/apiKey fields) to verify 100% backward compatibility
      val legacyJson =
        s"""{
           |  "oauthClients": {},
           |  "profiles": [
           |    {
           |      "name": "main",
           |      "clientId": "cid_legacy",
           |      "accessToken": "$validAccessToken",
           |      "scopes": ["live:read", "live:trade"],
           |      "simulated": false,
           |      "uid": "main_1001"
           |    }
           |  ]
           |}""".stripMargin
      val statePath = root.resolve("okx/state.json")
      for
        _ <- IO.blocking {
          Files.createDirectories(statePath.getParent)
          Files.writeString(statePath, legacyJson)
        }
        cfg = OkxConfig(apiBase = s"http://127.0.0.1:$port")
        _ <- OkxService.resource(root, IO.pure(cfg)).use { svc =>
          for
            // Partial API key flags must fail cleanly with invalid_okx
            partialErr <- svc.login("scalper", apiKey = Some(subApiKey), secretKey = None, passphrase = None).attempt
            _ = assert(partialErr.left.exists(_.asInstanceOf[OkxFailure].code == "invalid_okx"))

            // Wrong passphrase fails with okx_unauthenticated (50113)
            badSigErr <- svc.loginKey(LoginKeyRequest("scalper", subApiKey, subSecret, "wrong_pass")).attempt
            _ = assert(badSigErr.left.exists(_.asInstanceOf[OkxFailure].code == "okx_unauthenticated"))

            // Register sub-account API Key profile via login(...)
            loginSse <- svc.login(
              profileName = "scalper",
              simulated = false,
              label = Some("autobot subaccount"),
              apiKey = Some(subApiKey),
              secretKey = Some(subSecret),
              passphrase = Some(subPass)
            )
            sseLines <- loginSse.events.map(_.toString).compile.toVector
            _ = assert(sseLines.exists(_.contains("✓ Logged in to OKX profile 'scalper' via API Key (uid=sub_2002")), s"SSE: $sseLines")

            // Both 'main' (oauth) and 'scalper' (api_key) work concurrently without revoking each other
            (mainBal, scalpBal) <- (
              svc.accountBalance(profile = "main"),
              svc.accountBalance(profile = "scalper", ccy = Some("USDT"))
            ).parTupled
            _ = assertEquals(mainBal.totalEqUsd, "20000.00")
            _ = assertEquals(scalpBal.totalEqUsd, "500.00")

            // POST HMAC signature check (spot order succeeds; code=1 surfaces [54117: ...])
            ordAck <- svc.tradeOrder(PlaceOrderRequest(profile = "scalper", instId = "BTC-USDT", side = "buy", sz = Some("0.001"), clOrdId = Some("scalp1")))
            _ = assertEquals(ordAck.ordId, "sub_ord_01")

            err54117 <- svc.api(
              OkxApiRequest(
                path = "/api/v5/trade/order",
                method = "POST",
                body = Some(j("""{"instId":"ETH-USDT","tdMode":"cross","side":"buy","ordType":"market","sz":"10"}""")),
                auth = true,
                profile = Some("scalper")
              )
            ).attempt
            _ = assert(err54117.left.exists(e => e.getMessage.contains("54117") && e.getMessage.contains("Spot margin trading")), s"Got: $err54117")

            // Profile list and whoami mask API Key and never leak secretKey/passphrase
            plist <- svc.profileList
            _ = assertEquals(plist.map(p => (p.name, p.authType, p.maskedApiKey)), Vector(("main", "oauth", None), ("scalper", "api_key", Some("okx_...9999"))))
            plistJson = framework.model.JsonModel[Vector[ProfileSummary]].encoder(plist).noSpaces
            _ = assert(!plistJson.contains(subSecret) && !plistJson.contains(subPass) && !plistJson.contains(subApiKey), plistJson)

            whoScalp <- svc.whoami("scalper")
            _ = assertEquals(whoScalp.authType, "api_key")
            _ = assertEquals(whoScalp.maskedApiKey, Some("okx_...9999"))
            _ = assertEquals(whoScalp.uid, "sub_2002")
          yield ()
        }
      yield ()
    }
  }
