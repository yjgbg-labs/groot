package groot.cloudflare

import cats.effect.{Deferred, IO, Ref, Resource}
import com.comcast.ip4s.*
import framework.rpcDsl.*
import framework.validation.Validator
import groot.config.{ApplicationConfig, ConfigLoader}
import groot.graaljs.{GraalCommandSdk, GraalJsRoutes, GraalManager, JavaScript}
import io.circe.Json
import io.circe.parser.parse
import io.swagger.v3.parser.OpenAPIV3Parser
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermission
import munit.CatsEffectSuite
import org.http4s.{Header, Headers, HttpApp, Method, Response, Status, Uri}
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class CloudflareSuite extends CatsEffectSuite:
  private val syntheticUserToken = "cf_user_tok_SYNTHETIC_TEST_0123456789abcdef"
  private val syntheticAccountToken = "cf_acct_tok_SYNTHETIC_TEST_fedcba9876543210"
  private val accId = "b0000000000000000000000000000001"
  private val zoneId = "f0000000000000000000000000000002"
  private val dbUuid = "11111111-2222-3333-4444-555555555555"

  private def temporary: Resource[IO, Path] = Resource.make(
    IO.blocking {
      Files.createDirectories(Path.of("/tmp/opencode"))
      Files.createTempDirectory(Path.of("/tmp/opencode"), "cloudflare-test-")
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
      .map(s => Uri.unsafeFromString(s"http://127.0.0.1:${s.address.getPort}/client/v4"))

  private def j(raw: String): Json = parse(raw).fold(throw _, identity)

  private def jsonResp(status: Status, body: String, extraHeaders: (String, String)*): Response[IO] =
    val base = Vector(Header.Raw(CIString("Content-Type"), "application/json")) ++
      extraHeaders.map((k, v) => Header.Raw(CIString(k), v))
    Response[IO](status = status, headers = Headers(base)).withEntity(j(body).noSpaces)

  private def awaitUntil[A](action: IO[A])(check: A => Boolean): IO[A] =
    def loop: IO[A] = action.flatMap(v => if check(v) then IO.pure(v) else IO.sleep(15.millis) *> IO.defer(loop))
    loop.timeout(25.seconds)

  test("CloudflareConfig Validator and HOCON loader enforce URL, duration, proxyUrl and byte bounds") {
    val valid = CloudflareConfig(
      apiBase = "https://api.cloudflare.com/client/v4",
      proxyUrl = "http://127.0.0.1:7890",
      timeout = "20s"
    )
    assert(Validator[CloudflareConfig].validate(valid).isRight)
    assert(Validator[CloudflareConfig].validate(CloudflareConfig(proxyUrl = "")).isRight)
    assert(Validator[CloudflareConfig].validate(CloudflareConfig(apiBase = "ftp://bad")).isLeft)
    assert(Validator[CloudflareConfig].validate(CloudflareConfig(proxyUrl = "bad-proxy")).isLeft)
    assert(Validator[CloudflareConfig].validate(CloudflareConfig(timeout = "0s")).isLeft)
    assert(Validator[CloudflareConfig].validate(CloudflareConfig(maxRateLimitWaitMs = -5)).isLeft)

    val hocon =
      """cloudflare {
        |  timeout = 45s
        |  maxJsonBytes = 8MiB
        |  maxUploadBytes = 16MiB
        |}
        |""".stripMargin
    val parsed = ConfigLoader.parseHocon[ApplicationConfig](hocon, ApplicationConfig())
    assert(parsed.isRight, s"Expected Right, got $parsed")
    assertEquals(parsed.toOption.get.cloudflare.timeout, "45s")
    assertEquals(parsed.toOption.get.cloudflare.maxJsonBytes, 8 * 1024 * 1024)
    assertEquals(parsed.toOption.get.cloudflare.maxUploadBytes, 16 * 1024 * 1024)
  }

  test("OpenAPI contract validates cleanly and hides login/logout from codemode and graaljs") {
    temporary.use { root =>
      CloudflareService.resource(root).use { svc =>
        IO {
          val app = httpApp {
            openapi {
              endpoint("/openapi.json")
              info { title("Groot Cloudflare Test"); version("1.0.0") }
            }
            CloudflareRoutes.register(svc)
          }
          val parsed = new OpenAPIV3Parser().readContents(app.openApiJson)
          assertEquals(Option(parsed.getMessages).map(_.asScala.toList).getOrElse(Nil), Nil)
          val doc = j(app.openApiJson)
          val paths = doc.hcursor.downField("paths").keys.getOrElse(Nil).toSet
          assert(paths.contains("/cloudflare/login"))
          assert(paths.contains("/cloudflare/logout"))
          assert(paths.contains("/cloudflare/whoami"))
          assert(paths.contains("/cloudflare/worker/deploy"))
          val loginClients = doc.hcursor
            .downField("paths")
            .downField("/cloudflare/login")
            .downField("get")
            .get[Vector[String]]("x-expose-on")
            .getOrElse(Vector.empty)
          assertEquals(loginClients, Vector("cli"))
        }
      }
    }
  }

  test("login supports both User and Account API Tokens, persists 0600 state.json, and redacts token on errors") {
    val mock = HttpApp[IO] { req =>
      val auth = req.headers.get(CIString("Authorization")).map(_.head.value).getOrElse("")
      (req.method, req.uri.path.renderString, auth) match
        case (Method.GET, "/client/v4/accounts", _) =>
          IO.pure(
            jsonResp(
              Status.Ok,
              s"""{"success":true,"errors":[],"messages":[],"result":[{"id":"$accId","name":"Demo Account","type":"standard"}],"result_info":{"page":1,"total_pages":1}}"""
            )
          )
        case (Method.GET, "/client/v4/zones", _) =>
          IO.pure(
            jsonResp(
              Status.Ok,
              s"""{"success":true,"errors":[],"messages":[],"result":[{"id":"$zoneId","name":"example.com","status":"active","paused":false,"plan":{"name":"Free Website"}}],"result_info":{"page":1,"total_pages":1}}"""
            )
          )
        case (Method.GET, "/client/v4/user/tokens/verify", a) if a == s"Bearer $syntheticUserToken" =>
          IO.pure(
            jsonResp(
              Status.Ok,
              """{"success":true,"errors":[],"messages":[],"result":{"id":"tok_u1","status":"active"}}"""
            )
          )
        case (Method.GET, "/client/v4/user", a) if a == s"Bearer $syntheticUserToken" =>
          IO.pure(
            jsonResp(
              Status.Ok,
              """{"success":true,"errors":[],"messages":[],"result":{"id":"u_1","email":"owner@example.com"}}"""
            )
          )
        case (Method.GET, "/client/v4/user/tokens/verify", a) if a == s"Bearer $syntheticAccountToken" =>
          IO.pure(
            jsonResp(
              Status.BadRequest,
              """{"success":false,"errors":[{"code":1000,"message":"Invalid User Token"}],"messages":[],"result":null}"""
            )
          )
        case (Method.GET, p, a) if p == s"/client/v4/accounts/$accId/tokens/verify" && a == s"Bearer $syntheticAccountToken" =>
          IO.pure(
            jsonResp(
              Status.Ok,
              """{"success":true,"errors":[],"messages":[],"result":{"id":"tok_a1","status":"active"}}"""
            )
          )
        case (Method.GET, "/client/v4/fail-leaking-token", a) =>
          IO.pure(
            jsonResp(
              Status.Forbidden,
              s"""{"success":false,"errors":[{"code":10000,"message":"Rejected header $a"}],"messages":[],"result":null}"""
            )
          )
        case _ =>
          IO.pure(jsonResp(Status.NotFound, """{"success":false,"errors":[{"code":7003,"message":"Not found"}],"result":null}"""))
    }

    temporary.use { root =>
      serve(mock).use { apiBase =>
        val cfg = CloudflareConfig(apiBase = apiBase.renderString)
        CloudflareService.resource(root, IO.pure(cfg)).use { svc =>
          for
            w1 <- svc.login(s"Bearer $syntheticUserToken")
            _ = assertEquals(w1.tokenType, "user")
            _ = assertEquals(w1.userEmail, Some("owner@example.com"))
            _ = assertEquals(w1.defaultAccountId, Some(accId))
            _ = assertEquals(w1.defaultZoneId, Some(zoneId))
            _ = assertEquals(w1.defaultZoneName, Some("example.com"))
            statePath = root.resolve("cloudflare").resolve("state.json")
            _ = assert(Files.isRegularFile(statePath))
            perms <- IO.blocking(Files.getPosixFilePermissions(statePath).asScala.toSet)
            _ = assertEquals(perms, Set(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE))

            leaked <- svc.api(ApiRequest(path = "/fail-leaking-token")).attempt
            _ = leaked match
              case Left(f: CloudflareFailure) =>
                assertEquals(f.code, "cloudflare_forbidden")
                assert(!f.getMessage.contains(syntheticUserToken), s"Leaked token in: ${f.getMessage}")
                assert(f.getMessage.contains("<redacted>"))
              case other => fail(s"Expected CloudflareFailure, got $other")

            w2 <- svc.login(syntheticAccountToken)
            _ = assertEquals(w2.tokenType, "account")
            _ = assertEquals(w2.defaultAccountId, Some(accId))

            out <- svc.logout
            _ = assertEquals(out.loggedOut, true)
            afterOut <- svc.whoami.attempt
            _ = assert(afterOut.left.exists(_.isInstanceOf[CloudflareFailure]))
          yield ()
        }
      }
    }
  }

  test("GraalJS tools.cloudflare.* end-to-end: DNS upsert/delete, Worker multipart deploy & route cleanup, D1 query, 429 retry and pagination") {
    final case class MockDns(id: String, name: String, rtype: String, content: String, proxied: Boolean, readOnly: Boolean = false)

    for
      rateHits <- Ref.of[IO, Int](0)
      dnsStore <- Ref.of[IO, Vector[MockDns]](
        Vector(MockDns("dns_placeholder_1", "old-ai.example.com", "AAAA", "100::", proxied = true))
      )
      multipartCaptures <- Ref.of[IO, Vector[String]](Vector.empty)
      deletedRoutes <- Ref.of[IO, Vector[String]](Vector.empty)
      deletedDomains <- Ref.of[IO, Vector[String]](Vector.empty)
      deletedWorkers <- Ref.of[IO, Vector[String]](Vector.empty)
      secretsSaved <- Ref.of[IO, Map[String, String]](Map.empty)
      _ <- {
        val mock = HttpApp[IO] { req =>
          req.body.compile.to(Array).flatMap { rawBytes =>
            val bodyStr = new String(rawBytes, UTF_8)
            val q = req.uri.query.params
            (req.method, req.uri.path.renderString) match
              case (Method.GET, "/client/v4/user/tokens/verify") =>
                IO.pure(jsonResp(Status.Ok, """{"success":true,"errors":[],"result":{"id":"tok_1","status":"active"}}"""))
              case (Method.GET, "/client/v4/user") =>
                IO.pure(jsonResp(Status.Ok, """{"success":true,"errors":[],"result":{"id":"u_1","email":"dev@example.com"}}"""))
              case (Method.GET, "/client/v4/accounts") =>
                IO.pure(
                  jsonResp(
                    Status.Ok,
                    s"""{"success":true,"errors":[],"result":[{"id":"$accId","name":"Main Account","type":"standard"}],"result_info":{"page":1,"total_pages":1}}"""
                  )
                )
              case (Method.GET, "/client/v4/zones") =>
                IO.pure(
                  jsonResp(
                    Status.Ok,
                    s"""{"success":true,"errors":[],"result":[{"id":"$zoneId","name":"example.com","status":"active","paused":false,"name_servers":["ns1.cf.com"]}],"result_info":{"page":1,"total_pages":1}}"""
                  )
                )
              case (Method.POST, p) if p == s"/client/v4/zones/$zoneId/purge_cache" =>
                IO.pure(jsonResp(Status.Ok, s"""{"success":true,"errors":[],"result":{"id":"$zoneId"}}"""))

              // DNS endpoints
              case (Method.GET, p) if p == s"/client/v4/zones/$zoneId/dns_records" =>
                dnsStore.get.map { all =>
                  val filtered = all.filter { r =>
                    q.get("name").forall(_ == r.name) &&
                    q.get("type").forall(_ == r.rtype) &&
                    q.get("content").forall(_ == r.content)
                  }
                  val arr = filtered.map { r =>
                    s"""{"id":"${r.id}","zone_id":"$zoneId","name":"${r.name}","type":"${r.rtype}","content":"${r.content}","proxied":${r.proxied},"ttl":1,"meta":{"read_only":${r.readOnly}}}"""
                  }.mkString("[", ",", "]")
                  jsonResp(Status.Ok, s"""{"success":true,"errors":[],"result":$arr,"result_info":{"page":1,"total_pages":1}}""")
                }
              case (Method.POST, p) if p == s"/client/v4/zones/$zoneId/dns_records" =>
                val c = j(bodyStr).hcursor
                val rec = MockDns(
                  id = "dns_new_1",
                  name = c.get[String]("name").getOrElse(""),
                  rtype = c.get[String]("type").getOrElse("A"),
                  content = c.get[String]("content").getOrElse(""),
                  proxied = c.get[Boolean]("proxied").getOrElse(false)
                )
                dnsStore.update(_ :+ rec).as(
                  jsonResp(
                    Status.Ok,
                    s"""{"success":true,"errors":[],"result":{"id":"${rec.id}","zone_id":"$zoneId","name":"${rec.name}","type":"${rec.rtype}","content":"${rec.content}","proxied":${rec.proxied},"ttl":1}}"""
                  )
                )
              case (Method.PUT, p) if p.startsWith(s"/client/v4/zones/$zoneId/dns_records/") =>
                val id = p.stripPrefix(s"/client/v4/zones/$zoneId/dns_records/")
                val c = j(bodyStr).hcursor
                val updated = MockDns(
                  id = id,
                  name = c.get[String]("name").getOrElse(""),
                  rtype = c.get[String]("type").getOrElse("A"),
                  content = c.get[String]("content").getOrElse(""),
                  proxied = c.get[Boolean]("proxied").getOrElse(false)
                )
                dnsStore.update(_.map(r => if r.id == id then updated else r)).as(
                  jsonResp(
                    Status.Ok,
                    s"""{"success":true,"errors":[],"result":{"id":"$id","zone_id":"$zoneId","name":"${updated.name}","type":"${updated.rtype}","content":"${updated.content}","proxied":${updated.proxied},"ttl":1}}"""
                  )
                )
              case (Method.DELETE, p) if p.startsWith(s"/client/v4/zones/$zoneId/dns_records/") =>
                val id = p.stripPrefix(s"/client/v4/zones/$zoneId/dns_records/")
                dnsStore.update(_.filterNot(_.id == id)).as(
                  jsonResp(Status.Ok, s"""{"success":true,"errors":[],"result":{"id":"$id"}}""")
                )

              // Worker endpoints
              case (Method.PUT, p) if p == s"/client/v4/accounts/$accId/workers/scripts/tg-proxy" =>
                multipartCaptures.update(_ :+ bodyStr).as(
                  jsonResp(Status.Ok, """{"success":true,"errors":[],"result":{"id":"tg-proxy","etag":"etag_123"}}""")
                )
              case (Method.PUT, p) if p == s"/client/v4/accounts/$accId/workers/domains" =>
                val c = j(bodyStr).hcursor
                val host = c.get[String]("hostname").getOrElse("")
                val svc = c.get[String]("service").getOrElse("")
                IO.pure(
                  jsonResp(
                    Status.Ok,
                    s"""{"success":true,"errors":[],"result":{"id":"dom_1","zone_id":"$zoneId","zone_name":"example.com","hostname":"$host","service":"$svc","environment":"production"}}"""
                  )
                )
              case (Method.PUT, p) if p == s"/client/v4/accounts/$accId/workers/scripts/tg-proxy/secrets" =>
                val c = j(bodyStr).hcursor
                val k = c.get[String]("name").getOrElse("")
                val v = c.get[String]("text").getOrElse("")
                secretsSaved.update(_ + (k -> v)).as(
                  jsonResp(Status.Ok, s"""{"success":true,"errors":[],"result":{"name":"$k","type":"secret_text"}}""")
                )
              case (Method.GET, p) if p == s"/client/v4/accounts/$accId/workers/domains" =>
                val svcFilter = q.get("service")
                if svcFilter.contains("old-ai") then
                  IO.pure(
                    jsonResp(
                      Status.Ok,
                      s"""{"success":true,"errors":[],"result":[{"id":"dom_old","zone_id":"$zoneId","zone_name":"example.com","hostname":"old.example.com","service":"old-ai","environment":"production"}]}"""
                    )
                  )
                else
                  IO.pure(
                    jsonResp(
                      Status.Ok,
                      s"""{"success":true,"errors":[],"result":[{"id":"dom_1","zone_id":"$zoneId","zone_name":"example.com","hostname":"tg.example.com","service":"tg-proxy","environment":"production"}]}"""
                    )
                  )
              case (Method.DELETE, p) if p == s"/client/v4/accounts/$accId/workers/domains/dom_old" =>
                deletedDomains.update(_ :+ "dom_old").as(jsonResp(Status.Ok, """{"success":true,"errors":[],"result":null}"""))
              case (Method.GET, p) if p == s"/client/v4/zones/$zoneId/workers/routes" =>
                IO.pure(
                  jsonResp(
                    Status.Ok,
                    """{"success":true,"errors":[],"result":[{"id":"rt_old","pattern":"old-ai.example.com/*","script":"old-ai"}]}"""
                  )
                )
              case (Method.DELETE, p) if p == s"/client/v4/zones/$zoneId/workers/routes/rt_old" =>
                deletedRoutes.update(_ :+ "rt_old").as(
                  jsonResp(Status.Ok, """{"success":true,"errors":[],"result":{"id":"rt_old"}}""")
                )
              case (Method.DELETE, p) if p == s"/client/v4/accounts/$accId/workers/scripts/old-ai" =>
                deletedWorkers.update(_ :+ "old-ai").as(
                  jsonResp(Status.Ok, """{"success":true,"errors":[],"result":{"id":"old-ai"}}""")
                )

              // D1 endpoints
              case (Method.GET, p) if p == s"/client/v4/accounts/$accId/d1/database" =>
                IO.pure(
                  jsonResp(
                    Status.Ok,
                    s"""{"success":true,"errors":[],"result":[{"uuid":"$dbUuid","name":"app-db","version":"production","file_size":4096}],"result_info":{"page":1,"total_pages":1}}"""
                  )
                )
              case (Method.POST, p) if p == s"/client/v4/accounts/$accId/d1/database/$dbUuid/query" =>
                IO.pure(
                  jsonResp(
                    Status.Ok,
                    """{"success":true,"errors":[],"result":[{"results":[{"cnt":7}],"success":true,"meta":{"rows_read":7}}]}"""
                  )
                )

              // Escape hatch pagination + 429 retry
              case (Method.GET, p) if p == s"/client/v4/accounts/$accId/items" =>
                rateHits.modify(n => (n + 1, n + 1)).map { hit =>
                  if hit == 1 then
                    jsonResp(
                      Status.TooManyRequests,
                      """{"success":false,"errors":[{"code":971,"message":"Rate limited"}],"result":null}""",
                      "Retry-After" -> "0"
                    )
                  else
                    val page = q.get("page").flatMap(_.toIntOption).getOrElse(1)
                    if page == 1 then
                      jsonResp(
                        Status.Ok,
                        """{"success":true,"errors":[],"result":[{"k":"p1"}],"result_info":{"page":1,"total_pages":2}}"""
                      )
                    else
                      jsonResp(
                        Status.Ok,
                        """{"success":true,"errors":[],"result":[{"k":"p2"}],"result_info":{"page":2,"total_pages":2}}"""
                      )
                }

              // GraphQL
              case (Method.POST, "/client/v4/graphql") =>
                IO.pure(jsonResp(Status.Ok, """{"data":{"viewer":{"zones":[{"requests":42}]}},"errors":null}"""))

              case _ =>
                IO.pure(jsonResp(Status.NotFound, s"""{"success":false,"errors":[{"code":7003,"message":"Unhandled ${req.method} ${req.uri.path.renderString}"}],"result":null}"""))
          }
        }

        temporary.use { root =>
          serve(mock).use { apiBase =>
            val cfg = CloudflareConfig(apiBase = apiBase.renderString, maxRateLimitWaitMs = 5000)
            for
              _ <- CloudflareService.resource(root, IO.pure(cfg)).use(_.login(syntheticUserToken))
              commands <- Deferred[IO, GraalCommandSdk]
              _ <- CloudflareService.resource(root, IO.pure(cfg)).use { svc =>
                GraalManager.resource(root.resolve("graal"), commands.get, fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig())).use { manager =>
                  val app = httpApp {
                    GraalJsRoutes.register(manager)
                    CloudflareRoutes.register(svc)
                  }
                  for
                    _ <- commands.complete(GraalCommandSdk(app))
                    sub <- manager.submit(
                      JavaScript.source("""
                        const cf = tools.cloudflare;
                        // CLI-only commands must be absent from GraalJS SDK
                        if ("login" in cf || "logout" in cf) throw new Error("CLI-only auth leaked into GraalJS");

                        const [who, zones] = await Promise.all([cf.whoami(), cf.zone.list()]);
                        const c1 = (await cf.dns.upsert({ name: "api", recordType: "A", content: "1.1.1.1", proxied: false, ttl: 120 })).body;
                        const c2 = (await cf.dns.upsert({ name: "api.example.com", recordType: "A", content: "2.2.2.2", proxied: true })).body;
                        const listed = (await cf.dns.list({ name: "api.example.com", recordType: "A" })).body;
                        const delDns = (await cf.dns.delete({ name: "api", recordType: "A" })).body;
                        const purge = (await cf.zone.purgeCache({ purgeEverything: true })).body;

                        const dep = (await cf.worker.deploy({
                          name: "tg-proxy",
                          code: "export default { async fetch() { return new Response('ok'); } };",
                          bindings: [{ bindingType: "d1", name: "DB", databaseId: "11111111-2222-3333-4444-555555555555" }],
                          customDomains: ["tg.example.com"]
                        })).body;
                        await cf.worker.secretPut({ workerName: "tg-proxy", secretName: "BOT_KEY", secretValue: "s3cr3t" });
                        const delWorker = (await cf.worker.delete({ name: "old-ai" })).body;

                        const dbs = (await cf.d1.list()).body;
                        const qRes = (await cf.d1.query({ database: "app-db", sql: "SELECT COUNT(*) AS cnt FROM logs" })).body;

                        const paged = (await cf.api({ path: "/accounts/{account_id}/items", paginate: true })).body;
                        const gql = (await cf.graphql({ query: "query { viewer { zones { requests } } }" })).body;

                        console.log(JSON.stringify({
                          email: who.body.userEmail,
                          zonesCount: zones.body.length,
                          c1Action: c1.action,
                          c2Action: c2.action,
                          c2Content: c2.record.content,
                          listedLen: listed.length,
                          delDnsOk: delDns.ok,
                          purgeOk: purge.ok,
                          deployedDom: dep.customDomains[0].hostname,
                          delWorkerOk: delWorker.ok,
                          dbName: dbs[0].name,
                          rowCnt: qRes[0].results[0].cnt,
                          pagedLen: paged.body.length,
                          gqlReqs: gql.viewer.zones[0].requests
                        }));
                      """),
                      "15s",
                      "25s"
                    )
                    done <- awaitUntil(manager.status(sub.id))(_.terminal)
                    log <- manager.logs(sub.id).map(_.toString)
                    _ = assertEquals(done.state, "succeeded", log)
                    s = j(log.linesIterator.find(_.startsWith("{")).getOrElse(fail(log))).hcursor
                    _ = assertEquals(s.get[String]("email"), Right("dev@example.com"))
                    _ = assertEquals(s.get[Int]("zonesCount"), Right(1))
                    _ = assertEquals(s.get[String]("c1Action"), Right("created"))
                    _ = assertEquals(s.get[String]("c2Action"), Right("updated"))
                    _ = assertEquals(s.get[String]("c2Content"), Right("2.2.2.2"))
                    _ = assertEquals(s.get[Int]("listedLen"), Right(1))
                    _ = assertEquals(s.get[Boolean]("delDnsOk"), Right(true))
                    _ = assertEquals(s.get[Boolean]("purgeOk"), Right(true))
                    _ = assertEquals(s.get[String]("deployedDom"), Right("tg.example.com"))
                    _ = assertEquals(s.get[Boolean]("delWorkerOk"), Right(true))
                    _ = assertEquals(s.get[String]("dbName"), Right("app-db"))
                    _ = assertEquals(s.get[Int]("rowCnt"), Right(7))
                    _ = assertEquals(s.get[Int]("pagedLen"), Right(2))
                    _ = assertEquals(s.get[Int]("gqlReqs"), Right(42))

                    mp <- multipartCaptures.get
                    _ = assert(mp.exists(b => b.contains("application/javascript+module") && b.contains("\"main_module\":\"worker.js\"")))
                    sec <- secretsSaved.get
                    _ = assertEquals(sec.get("BOT_KEY"), Some("s3cr3t"))
                    dr <- deletedRoutes.get
                    dd <- deletedDomains.get
                    dw <- deletedWorkers.get
                    remDns <- dnsStore.get
                    _ = assertEquals(dr, Vector("rt_old"))
                    _ = assertEquals(dd, Vector("dom_old"))
                    _ = assertEquals(dw, Vector("old-ai"))
                    _ = assertEquals(remDns, Vector.empty)
                    hits <- rateHits.get
                    _ = assertEquals(hits, 3)
                  yield ()
                }
              }
            yield ()
          }
        }
      }
    yield ()
  }
