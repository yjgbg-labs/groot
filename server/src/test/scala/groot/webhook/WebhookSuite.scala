package groot.webhook

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.core.config.ConfigLoader
import groot.core.graaljs.{GraalCommandSdk, GraalJsConfig, GraalManager}
import groot.core.graaljs.GraalTestSupport.*
import groot.core.kv.KvService
import io.circe.Json
import java.net.Socket
import java.nio.charset.StandardCharsets.UTF_8
import munit.CatsEffectSuite
import scala.concurrent.duration.*

class WebhookSuite extends CatsEffectSuite:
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

  test("WebhookConfig parses defaults and validates fields") {
    assertEquals(ConfigLoader.parseSection("", WebhookModule.config), Right(WebhookConfig()))
    assert(ConfigLoader.parseSection("webhook { port = 70000 }", WebhookModule.config).isLeft)
    assert(ConfigLoader.parseSection("""webhook { defaultTimeout = "bad" }""", WebhookModule.config).isLeft)
  }

  test("DomainBinder allows only subdomains of yjgbg.lab and yjgbg.com") {
    assertEquals(
      DomainBinder.normalizeAndValidate(List("TG.YJGBG.COM.", "hook.yjgbg.lab", "tg.yjgbg.com")),
      Right(List("tg.yjgbg.com", "hook.yjgbg.lab"))
    )
    assert(DomainBinder.normalizeAndValidate(Nil).isLeft)
    assert(DomainBinder.normalizeAndValidate(List("yjgbg.com")).isLeft)
    assert(DomainBinder.normalizeAndValidate(List("evil.example.com")).isLeft)
  }

  test("webhook add/list/get/remove, auth guards, auto 200 ok, cached GraalJS execution, KV persistence and DNS/Tunnel sync") {
    temporary.use { home =>
      for
        sdkRef <- Deferred[IO, GraalCommandSdk]
        dnsCalls <- Ref.of[IO, Vector[String]](Vector.empty)
        tunnelIngress <- Ref.of[IO, Vector[Json]](Vector(
          Json.obj("hostname" -> Json.fromString("existing.yjgbg.com"), "service" -> Json.fromString("http://10.0.0.1:80")),
          Json.obj("service" -> Json.fromString("http_status:404"))
        ))
        recorded <- Deferred[IO, String]
        kv = KvService.forHome(home)
        cfg = WebhookConfig(
          enabled = true,
          host = "127.0.0.1",
          port = 0,
          mihomoTargetIp = "10.0.0.104",
          cloudflareOriginUrl = "http://10.0.0.104:18081",
          syncDns = true
        )
        _ <- GraalManager.resource(home.resolve("graaljs"), sdkRef.get, Signal.constant(GraalJsConfig())).use { graaljs =>
          WebhookService.resource(kv, graaljs, sdkRef.get, IO.pure(cfg)).use { svc =>
            val app = httpApp {
              WebhookModule.routes(svc)
              command[Unit]("record") {
                val text = param[String]("text", "text")
                handle { recorded.complete(text.value).void }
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
              info <- svc.add(
                name = "tg-bot",
                enabled = true,
                description = Some("Telegram webhook"),
                req = WebhookAddRequest(
                  domains = List("tg.yjgbg.com", "tg.yjgbg.lab"),
                  path = Some("/webhook"),
                  secretHeader = Some("x-secret"),
                  secretValue = Some("s3cr3t"),
                  code = """await tools.record({ text: event.webhook + ":" + event.domain + ":" + event.json.msg });"""
                )
              )
              _ = assert(info.hasSecret)
              _ = assertEquals(info.description, Some("Telegram webhook"))
              addr = info.listenAddress.getOrElse(fail("expected bound address"))

              // Domain conflict rejected for another webhook
              conflict <- svc.add("other", true, None, WebhookAddRequest(domains = List("tg.yjgbg.com"), code = "return 1;")).attempt
              _ = assert(conflict.left.exists { case e: WebhookFailure => e.code == "domain_conflict"; case _ => false })

              // Guard checks
              r405 <- sendRawHttp(addr, "tg.yjgbg.com", "GET", "/webhook")
              _ = assertEquals(r405._1, 405)
              r404 <- sendRawHttp(addr, "tg.yjgbg.com", "POST", "/other", Map("x-secret" -> "s3cr3t"), "{}")
              _ = assertEquals(r404._1, 404)
              r403 <- sendRawHttp(addr, "tg.yjgbg.com", "POST", "/webhook", Map("x-secret" -> "wrong"), "{}")
              _ = assertEquals(r403._1, 403)

              // Valid request gets immediate 200 ok and runs handler
              r200 <- sendRawHttp(addr, "tg.yjgbg.com", "POST", "/webhook", Map("x-secret" -> "s3cr3t"), """{"msg":"hello"}""")
              _ = assertEquals(r200, (200, "ok"))
              got <- recorded.get.timeout(10.seconds)
              _ = assertEquals(got, "tg-bot:tg.yjgbg.com:hello")
              _ <- awaitUntil(svc.list)(_.headOption.exists(_.succeeded == 1L))

              // Idempotent update with enabled=false returns 503
              _ <- svc.add(
                name = "tg-bot",
                enabled = false,
                description = Some("Paused"),
                req = WebhookAddRequest(
                  domains = List("tg.yjgbg.com", "tg.yjgbg.lab"),
                  path = Some("/webhook"),
                  secretHeader = Some("x-secret"),
                  secretValue = Some("s3cr3t"),
                  code = "return 1;"
                )
              )
              r503 <- sendRawHttp(addr, "tg.yjgbg.com", "POST", "/webhook", Map("x-secret" -> "s3cr3t"), "{}")
              _ = assertEquals(r503._1, 503)
            yield ()
          } *>
            // Restart against same KV and verify persistence + remove cleanup
            WebhookService.resource(kv, graaljs, sdkRef.get, IO.pure(cfg.copy(enabled = false))).use { restarted =>
              for
                summaries <- restarted.list
                _ = assertEquals(summaries.map(_.name), List("tg-bot"))
                detail <- restarted.get("tg-bot")
                _ = assertEquals(detail.code, "return 1;")
                _ <- restarted.remove("tg-bot")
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
