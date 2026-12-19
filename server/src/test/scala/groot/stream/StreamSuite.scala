package groot.stream

import cats.effect.{Deferred, IO, Ref}
import cats.effect.std.Queue
import cats.syntax.all.*
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.core.config.ConfigLoader
import groot.core.graaljs.{GraalCommandSdk, GraalJsConfig, GraalManager}
import groot.core.graaljs.GraalTestSupport.*
import groot.core.kv.KvService
import io.circe.Json
import io.circe.parser.parse
import java.net.Socket
import java.nio.charset.StandardCharsets.UTF_8
import munit.CatsEffectSuite
import scala.concurrent.duration.*

class StreamSuite extends CatsEffectSuite:
  private def json(raw: String): Json =
    parse(raw).fold(throw _, identity)

  private def sendRawHttp(
      addr: String,
      hostHeader: String,
      method: String,
      path: String,
      headers: Map[String, String] = Map.empty,
      payload: String = ""
  ): IO[(Int, String)] =
    IO.blocking {
      val Array(h, p) = addr.split(":")
      val sock = new Socket(h, p.toInt)
      try
        sock.setSoTimeout(10000)
        val bodyBytes = payload.getBytes(UTF_8)
        val extraHdrs = headers.map { case (k, v) => s"$k: $v\r\n" }.mkString
        val reqText =
          s"$method $path HTTP/1.1\r\nHost: $hostHeader\r\n${extraHdrs}Connection: close\r\nContent-Length: ${bodyBytes.length}\r\n\r\n"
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

  test("StreamConfig parses defaults and validates fields") {
    assertEquals(ConfigLoader.parseSection("", StreamModule.config), Right(StreamConfig()))
    assert(ConfigLoader.parseSection("stream { defaultConcurrency = 0 }", StreamModule.config).isLeft)
    assert(ConfigLoader.parseSection("""stream { defaultTimeout = "not-a-duration" }""", StreamModule.config).isLeft)
    assert(ConfigLoader.parseSection("stream { webhookPort = 70000 }", StreamModule.config).isLeft)
  }

  test("DomainBinder allows only subdomains of yjgbg.lab and yjgbg.com") {
    assertEquals(
      DomainBinder.normalizeAndValidate(List("API.YJGBG.COM.", "demo.yjgbg.lab", "api.yjgbg.com")),
      Right(List("api.yjgbg.com", "demo.yjgbg.lab"))
    )
    assert(DomainBinder.normalizeAndValidate(Nil).isLeft)
    assert(DomainBinder.normalizeAndValidate(List("yjgbg.com")).isLeft)
    assert(DomainBinder.normalizeAndValidate(List("evil.example.com")).isLeft)
  }

  test("JsonSchemaValidator validates schema definitions and event payloads") {
    val schema = json("""{
      "type": "object",
      "required": ["id", "amount"],
      "additionalProperties": false,
      "properties": {
        "id": { "type": "string", "minLength": 1 },
        "amount": { "type": "number", "exclusiveMinimum": 0 }
      }
    }""")
    assertEquals(JsonSchemaValidator.validateSchema(schema), Right(()))
    assertEquals(JsonSchemaValidator.validate(schema, json("""{"id":"o1","amount":12.5}""")), Nil)
    val errs = JsonSchemaValidator.validate(schema, json("""{"id":"","amount":-1,"extra":true}"""))
    assert(errs.exists(_.contains("$.id")))
    assert(errs.exists(_.contains("$.amount")))
    assert(errs.exists(_.contains("$.extra")))
  }

  test("events + flatMap (fixed `to`, dynamic routing, virtual `session:<id>` sinks) and KV restart recovery") {
    temporary.use { home =>
      for
        delivered <- Queue.unbounded[IO, String]
        sdkRef <- Deferred[IO, GraalCommandSdk]
        kv = KvService.forHome(home)
        cfg = StreamConfig(webhookEnabled = false)
        _ <- GraalManager.resource(home.resolve("graaljs"), sdkRef.get, Signal.constant(GraalJsConfig())).use { graaljs =>
          val deliver = (sid: String, msg: String) => delivered.offer(s"session:$sid:$msg")
          StreamService.resource(kv, graaljs, sdkRef.get, IO.pure(cfg), Some(deliver)).use { svc =>
            val app = httpApp {
              StreamModule.routes(svc)
            }
            val rawSchema = json("""{"type":"object","required":["n"],"properties":{"n":{"type":"integer"}}}""")
            val outSchema = json("""{"type":"object","required":["v"],"properties":{"v":{"type":"integer"}}}""")
            for
              _ <- sdkRef.complete(GraalCommandSdk(app))
              _ <- svc.addEvents("raw", EventsAddRequest(rawSchema))
              _ <- svc.addEvents("doubled", EventsAddRequest(outSchema))

              // Schema violation rejected
              bad <- svc.publish("raw", json("""{"n":"oops"}""")).attempt
              _ = assert(bad.left.exists { case e: StreamFailure => e.code == "stream_schema_violation"; case _ => false })

              // Fixed-target flatMap: raw -> doubled (filter n > 0, emit 2 items)
              _ <- svc.addFlatMap("raw", "expand", FlatMapAddRequest(
                to = Some("doubled"),
                code = """if (event.n <= 0) return []; return [{ v: event.n * 2 }, { v: event.n * 3 }];"""
              ))

              // Dynamic routing flatMap: doubled -> virtual session:<id> (both Antigravity UUID and OpenCode ses_...)
              _ <- svc.addFlatMap("doubled", "route-to-sessions", FlatMapAddRequest(
                code = """
                  const target = event.v % 2 === 0 ? "session:uuid-1234" : "session:ses_opencode_1";
                  return [{ to: target, event: { message: "val=" + event.v } }];
                """
              ))

              _ <- svc.publish("raw", json("""{"n":5}"""))
              m1 <- delivered.take.timeout(10.seconds)
              m2 <- delivered.take.timeout(10.seconds)
              _ = assertEquals(Set(m1, m2), Set("session:uuid-1234:val=10", "session:ses_opencode_1:val=15"))
              _ <- awaitUntil(svc.listFlatMaps(Some("raw")))(_.headOption.exists(f => f.succeeded == 1L && f.emitted == 2L))
            yield ()
          } *>
            StreamService.resource(kv, graaljs, sdkRef.get, IO.pure(cfg)).use { restarted =>
              for
                evList <- restarted.listEvents
                _ = assertEquals(evList.map(_.name), List("doubled", "raw"))
                rawInfo <- restarted.getEvents("raw")
                _ = assert(rawInfo.schema.hcursor.get[String]("type").contains("object"))
                fmList <- restarted.listFlatMaps(None)
                _ = assertEquals(fmList.map(_.name), List("route-to-sessions", "expand"))
                _ <- restarted.removeEvents("raw", force = true)
                _ <- restarted.removeEvents("doubled", force = true)
              yield ()
            }
        }
      yield ()
    }.timeout(30.seconds)
  }

  test("webhook events auto-reply 200 ok, enforce method/path/secret, sync DNS/Tunnel, and trigger flatMap") {
    temporary.use { home =>
      for
        sdkRef <- Deferred[IO, GraalCommandSdk]
        dnsCalls <- Ref.of[IO, Vector[String]](Vector.empty)
        tunnelIngress <- Ref.of[IO, Vector[Json]](Vector(
          Json.obj("hostname" -> Json.fromString("existing.yjgbg.com"), "service" -> Json.fromString("http://10.0.0.1:80")),
          Json.obj("service" -> Json.fromString("http_status:404"))
        ))
        delivered <- Deferred[IO, String]
        kv = KvService.forHome(home)
        cfg = StreamConfig(
          webhookEnabled = true,
          webhookHost = "127.0.0.1",
          webhookPort = 0,
          mihomoTargetIp = "10.0.0.104",
          cloudflareOriginUrl = "http://10.0.0.104:18081",
          syncDns = true
        )
        _ <- GraalManager.resource(home.resolve("graaljs"), sdkRef.get, Signal.constant(GraalJsConfig())).use { graaljs =>
          StreamService.resource(kv, graaljs, sdkRef.get, IO.pure(cfg)).use { svc =>
            val app = httpApp {
              StreamModule.routes(svc)
              commands("autobot") {
                command[Json]("send") {
                  val id = param[String]("id", "id")
                  val message = param[String]("message", "message")
                  handle { delivered.complete(s"${id.value}:${message.value}").as(Json.obj("ok" -> Json.True)) }
                }
              }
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
                    handle { dnsCalls.update(_ :+ s"cf.upsert:${name.value}").as(Json.obj("action" -> Json.fromString("created"))) }
                  }
                  command[Json]("delete") {
                    val name = param[Option[String]]("name", "name")
                    val recordType = param[Option[String]]("recordType", "type")
                    val zone = param[Option[String]]("zone", "zone")
                    handle { dnsCalls.update(_ :+ s"cf.del:${name.value.getOrElse("")}").as(Json.obj("ok" -> Json.True)) }
                  }
                }
                command[Json]("api") {
                  val req = body[Json]("req")
                  handle {
                    val method = req.value.hcursor.get[String]("method").getOrElse("GET")
                    if method == "GET" then
                      tunnelIngress.get.map(rules => Json.obj("status" -> Json.fromInt(200), "body" -> Json.obj("config" -> Json.obj("ingress" -> Json.fromValues(rules)))))
                    else
                      val next = req.value.hcursor.downField("body").downField("config").downField("ingress").focus.flatMap(_.asArray).getOrElse(Vector.empty)
                      tunnelIngress.set(next) *> dnsCalls.update(_ :+ s"cf.tunnel:${next.flatMap(_.hcursor.get[String]("hostname").toOption).mkString(",")}").as(Json.obj("status" -> Json.fromInt(200), "body" -> Json.obj()))
                  }
                }
              }
            }
            for
              _ <- sdkRef.complete(GraalCommandSdk(app))
              info <- svc.addWebhook("tg.hook", WebhookAddRequest(
                domains = List("tg.yjgbg.com", "tg.yjgbg.lab"),
                path = Some("/webhook"),
                secretHeader = Some("x-secret"),
                secretValue = Some("s3cr3t")
              ))
              _ = assertEquals(info.kind, "webhook")
              _ = assert(info.webhook.exists(_.hasSecret))
              addr = info.webhook.flatMap(_.listenAddress).getOrElse(fail("expected webhook listen address"))

              // Attach flatMap directly to virtual session:<id>
              _ <- svc.addFlatMap("tg.hook", "to-session", FlatMapAddRequest(
                to = Some("session:conv-42"),
                code = """return [{ message: event.domain + ":" + event.json.text }];"""
              ))

              // Guard checks: 405 wrong method, 404 wrong path, 403 wrong secret
              r405 <- sendRawHttp(addr, "tg.yjgbg.com", "GET", "/webhook")
              _ = assertEquals(r405._1, 405)
              r404 <- sendRawHttp(addr, "tg.yjgbg.com", "POST", "/other", Map("x-secret" -> "s3cr3t"), "{}")
              _ = assertEquals(r404._1, 404)
              r403 <- sendRawHttp(addr, "tg.yjgbg.com", "POST", "/webhook", Map("x-secret" -> "wrong"), "{}")
              _ = assertEquals(r403._1, 403)

              // Valid webhook immediately gets 200 ok and triggers flatMap -> session:conv-42
              r200 <- sendRawHttp(addr, "tg.yjgbg.com", "POST", "/webhook", Map("x-secret" -> "s3cr3t"), """{"text":"hi"}""")
              _ = assertEquals(r200, (200, "ok"))
              msg <- delivered.get.timeout(10.seconds)
              _ = assertEquals(msg, "conv-42:tg.yjgbg.com:hi")

              // Remove cleans up Mihomo + Cloudflare DNS & Tunnel
              _ <- svc.removeEvents("tg.hook", force = true)
              calls <- dnsCalls.get
              _ = assert(calls.contains("mihomo.set:tg.yjgbg.lab=10.0.0.104"), calls.toString)
              _ = assert(calls.contains("mihomo.del:tg.yjgbg.lab"), calls.toString)
              _ = assert(calls.contains("cf.upsert:tg.yjgbg.com"), calls.toString)
              _ = assert(calls.contains("cf.del:tg.yjgbg.com"), calls.toString)
              _ = assert(calls.contains("cf.tunnel:existing.yjgbg.com"), calls.toString)
            yield ()
          }
        }
      yield ()
    }.timeout(45.seconds)
  }

  test("push backpressure blocks publish when flatMap concurrency is saturated") {
    temporary.use { home =>
      for
        firstEntered <- Deferred[IO, Unit]
        releaseFirst <- Deferred[IO, Unit]
        secondDone <- Deferred[IO, Unit]
        sdkRef <- Deferred[IO, GraalCommandSdk]
        kv = KvService.forHome(home)
        cfg = StreamConfig(webhookEnabled = false)
        _ <- GraalManager.resource(home.resolve("graaljs"), sdkRef.get, Signal.constant(GraalJsConfig())).use { graaljs =>
          StreamService.resource(kv, graaljs, sdkRef.get, IO.pure(cfg)).use { svc =>
            val app = httpApp {
              StreamModule.routes(svc)
              command[Unit]("gate") {
                val id = param[String]("id", "id")
                handle {
                  if id.value == "e1" then firstEntered.complete(()).void *> releaseFirst.get
                  else secondDone.complete(()).void
                }
              }
            }
            val schema = json("""{"type":"object","required":["id"],"properties":{"id":{"type":"string"}}}""")
            for
              _ <- sdkRef.complete(GraalCommandSdk(app))
              _ <- svc.addEvents("jobs", EventsAddRequest(schema))
              _ <- svc.addFlatMap("jobs", "worker", FlatMapAddRequest(
                code = """await tools.gate({ id: event.id }); return [];""",
                concurrency = Some(1)
              ))
              _ <- svc.publish("jobs", json("""{"id":"e1"}"""))
              _ <- firstEntered.get.timeout(10.seconds)

              secondPubDone <- Deferred[IO, PublishReceipt]
              fiber <- svc.publish("jobs", json("""{"id":"e2"}""")).flatMap(secondPubDone.complete).start
              _ <- IO.sleep(250.millis)
              stillBlocked <- secondPubDone.tryGet
              _ = assertEquals(stillBlocked, None)

              _ <- releaseFirst.complete(())
              _ <- secondPubDone.get.timeout(10.seconds)
              _ <- fiber.joinWithNever
              _ <- secondDone.get.timeout(10.seconds)
            yield ()
          }
        }
      yield ()
    }.timeout(30.seconds)
  }
