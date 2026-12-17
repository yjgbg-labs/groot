package groot.httpserver

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.core.config.ConfigLoader
import groot.core.graaljs.{GraalCommandSdk, GraalJsConfig, GraalManager}
import groot.core.graaljs.GraalTestSupport.*
import groot.core.kv.KvService
import groot.stream.{ListenerAddRequest, StreamModule, StreamService}
import io.circe.Json
import java.net.Socket
import java.nio.charset.StandardCharsets.UTF_8
import munit.CatsEffectSuite
import scala.concurrent.duration.*

class HttpServerSuite extends CatsEffectSuite:
  test("HttpServerConfig parses defaults and validates fields") {
    assertEquals(ConfigLoader.parseSection("", HttpServerModule.config), Right(HttpServerConfig()))
    assert(ConfigLoader.parseSection("""httpServer { defaultTimeout = "bad" }""", HttpServerModule.config).isLeft)
    assert(ConfigLoader.parseSection("httpServer { port = 70000 }", HttpServerModule.config).isLeft)
  }

  test("DomainBinder allows only subdomains of yjgbg.lab and yjgbg.com") {
    assertEquals(
      DomainBinder.normalizeAndValidate(List("API.YJGBG.COM.", "demo.yjgbg.lab", "api.yjgbg.com")),
      Right(List("api.yjgbg.com", "demo.yjgbg.lab"))
    )
    assert(DomainBinder.normalizeAndValidate(Nil).isLeft)
    assert(DomainBinder.normalizeAndValidate(List("yjgbg.com")).isLeft)
    assert(DomainBinder.normalizeAndValidate(List("yjgbg.lab")).isLeft)
    assert(DomainBinder.normalizeAndValidate(List("evil.example.com")).isLeft)
    assert(DomainBinder.normalizeAndValidate(List("-bad.yjgbg.lab")).isLeft)
  }

  test("end-to-end HTTP ingress -> stream -> GraalJS listener -> httpServer.response, timeout 504, and DNS/Tunnel sync") {
    temporary.use { home =>
      for
        sdkRef <- Deferred[IO, GraalCommandSdk]
        dnsCalls <- Ref.of[IO, Vector[String]](Vector.empty)
        tunnelIngress <- Ref.of[IO, Vector[Json]](Vector(
          Json.obj("hostname" -> Json.fromString("existing.yjgbg.com"), "service" -> Json.fromString("http://10.0.0.1:80")),
          Json.obj("service" -> Json.fromString("http_status:404"))
        ))
        kv = KvService.forHome(home)
        cfg = HttpServerConfig(
          enabled = true,
          host = "127.0.0.1",
          port = 0,
          defaultTimeout = "2s",
          mihomoTargetIp = "10.0.0.104",
          cloudflareOriginUrl = "http://10.0.0.104:18081",
          syncDns = true
        )
        _ <- GraalManager.resource(home.resolve("graaljs"), sdkRef.get, Signal.constant(GraalJsConfig())).use { graaljs =>
          StreamService.resource(kv, graaljs).use { streamSvc =>
            HttpServerService.resource(kv, sdkRef.get, IO.pure(cfg)).use { httpSvc =>
              val app = httpApp {
                StreamModule.routes(streamSvc)
                HttpServerModule.routes(httpSvc)
                commands("mihomo") {
                  commands("dns") {
                    command[Json]("set") {
                      val host = param[String]("host", "host")
                      val value = param[String]("value", "value")
                      handle { dnsCalls.update(_ :+ s"mihomo.set:${host.value}=${value.value}").as(Json.obj("changed" -> Json.True)) }
                    }
                    command[Json]("delete") {
                      val host = param[String]("host", "host")
                      handle { dnsCalls.update(_ :+ s"mihomo.del:${host.value}").as(Json.obj("deleted" -> Json.True)) }
                    }
                  }
                }
                commands("cloudflare") {
                  commands("dns") {
                    command[Json]("upsert") {
                      val name = param[String]("name", "name")
                      val recordType = param[String]("recordType", "type")
                      val content = param[String]("content", "content")
                      val zone = param[Option[String]]("zone", "zone")
                      val proxied = param[Option[Boolean]]("proxied", "proxied")
                      val comment = param[Option[String]]("comment", "comment")
                      handle {
                        dnsCalls.update(_ :+ s"cf.upsert:${name.value}:${recordType.value}:${content.value}")
                          .as(Json.obj("action" -> Json.fromString("created")))
                      }
                    }
                    command[Json]("delete") {
                      val name = param[Option[String]]("name", "name")
                      val recordType = param[Option[String]]("recordType", "type")
                      val zone = param[Option[String]]("zone", "zone")
                      handle {
                        dnsCalls.update(_ :+ s"cf.del:${name.value.getOrElse("")}")
                          .as(Json.obj("ok" -> Json.True))
                      }
                    }
                  }
                  command[Json]("api") {
                    val req = body[Json]("cf api req")
                    handle {
                      val method = req.value.hcursor.get[String]("method").getOrElse("GET")
                      if method == "GET" then
                        tunnelIngress.get.map { rules =>
                          Json.obj("status" -> Json.fromInt(200), "body" -> Json.obj("config" -> Json.obj("ingress" -> Json.fromValues(rules))))
                        }
                      else
                        val nextRules = req.value.hcursor.downField("body").downField("config").downField("ingress").focus
                          .flatMap(_.asArray).getOrElse(Vector.empty)
                        tunnelIngress.set(nextRules) *>
                          dnsCalls.update(_ :+ s"cf.tunnel.put:${nextRules.flatMap(_.hcursor.get[String]("hostname").toOption).mkString(",")}")
                            .as(Json.obj("status" -> Json.fromInt(200), "body" -> Json.obj()))
                    }
                  }
                }
              }

              def send(addr: String, hostHeader: String, path: String, payload: String = ""): IO[(Int, String)] =
                IO.blocking {
                  val Array(h, p) = addr.split(":")
                  val sock = new Socket(h, p.toInt)
                  try
                    sock.setSoTimeout(10000)
                    val bodyBytes = payload.getBytes(UTF_8)
                    val method = if bodyBytes.nonEmpty then "POST" else "GET"
                    val reqText =
                      s"$method $path HTTP/1.1\r\nHost: $hostHeader\r\nConnection: close\r\nContent-Length: ${bodyBytes.length}\r\n\r\n"
                    val out = sock.getOutputStream
                    out.write(reqText.getBytes(UTF_8))
                    if bodyBytes.nonEmpty then out.write(bodyBytes)
                    out.flush()
                    val raw = new String(sock.getInputStream.readAllBytes(), UTF_8)
                    val splitIdx = raw.indexOf("\r\n\r\n")
                    val head = if splitIdx >= 0 then raw.substring(0, splitIdx) else raw
                    val body = if splitIdx >= 0 then raw.substring(splitIdx + 4) else ""
                    val statusCode = head.linesIterator.next().split(" ")(1).toInt
                    (statusCode, body)
                  finally sock.close()
                }

              for
                _ <- sdkRef.complete(GraalCommandSdk(app))
                // Bind both a .yjgbg.lab and a .yjgbg.com domain to the same stream (auto-creating the stream)
                binding <- httpSvc.bind("demo-api", HttpBindRequest(
                  domains = List("demo.yjgbg.lab", "demo.yjgbg.com"),
                  timeout = Some("1500ms")
                ))
                addr = binding.listenAddress.getOrElse(fail("expected bound address"))
                callsAfterBind <- dnsCalls.get
                _ = assert(callsAfterBind.contains("mihomo.set:demo.yjgbg.lab=10.0.0.104"), callsAfterBind.toString)
                _ = assert(callsAfterBind.exists(_.startsWith("cf.upsert:demo.yjgbg.com:CNAME:")), callsAfterBind.toString)
                _ = assert(callsAfterBind.contains("cf.tunnel.put:existing.yjgbg.com,demo.yjgbg.com"), callsAfterBind.toString)

                // Conflict when another stream tries to claim an already-bound domain
                conflict <- httpSvc.bind("other-api", HttpBindRequest(domains = List("demo.yjgbg.lab"))).attempt
                _ = assert(conflict.left.exists { case e: HttpServerFailure => e.code == "domain_conflict"; case _ => false })

                // No listener yet -> fast-fail 503
                noListener <- send(addr, "demo.yjgbg.lab", "/hello")
                _ = assertEquals(noListener._1, 503)

                // Attach GraalJS listener that handles /hello and ignores /hang (to test 504 timeout)
                _ <- streamSvc.addListener(
                  "demo-api",
                  "router",
                  ListenerAddRequest(
                    code = """
                      if (event.path === "/hello") {
                        await tools.httpServer.response({
                          reqId: event.reqId,
                          status: 201,
                          headers: { "content-type": "application/json", "x-domain": event.domain },
                          body: JSON.stringify({ method: event.method, echo: event.body, domain: event.domain })
                        });
                      }
                    """,
                    concurrency = Some(2)
                  )
                )

                // Test both bound domains route to the same stream & listener
                resLab <- send(addr, "demo.yjgbg.lab", "/hello", "hi-lab")
                _ = assertEquals(resLab._1, 201, resLab.toString)
                _ = assert(resLab._2.contains("\"echo\":\"hi-lab\"") && resLab._2.contains("\"domain\":\"demo.yjgbg.lab\""), resLab._2)

                resCom <- send(addr, "demo.yjgbg.com", "/hello", "hi-com")
                _ = assertEquals(resCom._1, 201, resCom.toString)
                _ = assert(resCom._2.contains("\"echo\":\"hi-com\"") && resCom._2.contains("\"domain\":\"demo.yjgbg.com\""), resCom._2)

                // Unknown Host -> 404
                resUnknown <- send(addr, "unknown.yjgbg.lab", "/hello")
                _ = assertEquals(resUnknown._1, 404)

                // Unanswered request -> 504 Gateway Timeout
                resTimeout <- send(addr, "demo.yjgbg.lab", "/hang")
                _ = assertEquals(resTimeout._1, 504, resTimeout.toString)

                // Unbind cleans up both Mihomo DNS and Cloudflare DNS + Tunnel ingress
                _ <- httpSvc.unbind("demo-api")
                callsAfterUnbind <- dnsCalls.get
                _ = assert(callsAfterUnbind.contains("mihomo.del:demo.yjgbg.lab"), callsAfterUnbind.toString)
                _ = assert(callsAfterUnbind.contains("cf.del:demo.yjgbg.com"), callsAfterUnbind.toString)
                _ = assert(callsAfterUnbind.contains("cf.tunnel.put:existing.yjgbg.com"), callsAfterUnbind.toString)
              yield ()
            }
          }
        }
      yield ()
    }.timeout(45.seconds)
  }
