package groot.webhook

import cats.effect.{Deferred, IO}
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.core.config.ConfigLoader
import groot.core.graaljs.{GraalCommandSdk, GraalJsConfig, GraalManager}
import groot.core.graaljs.GraalTestSupport.*
import groot.core.kv.KvService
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

  test("normalizeDomains validates and deduplicates hostnames") {
    assertEquals(
      WebhookService.normalizeDomains(List("TG.YJGBG.COM.", "hook.yjgbg.lab", "tg.yjgbg.com")),
      Right(List("tg.yjgbg.com", "hook.yjgbg.lab"))
    )
    assert(WebhookService.normalizeDomains(Nil).isLeft)
    assert(WebhookService.normalizeDomains(List("localhost")).isLeft)
    assert(WebhookService.normalizeDomains(List("-bad.example.com")).isLeft)
  }

  test("webhook add/list/get/remove, auth guards, auto 200 ok, cached GraalJS execution and KV persistence") {
    temporary.use { home =>
      for
        sdkRef <- Deferred[IO, GraalCommandSdk]
        recorded <- Deferred[IO, String]
        kv = KvService.forHome(home)
        cfg = WebhookConfig(enabled = true, host = "127.0.0.1", port = 0)
        _ <- GraalManager.resource(home.resolve("graaljs"), sdkRef.get, Signal.constant(GraalJsConfig())).use { graaljs =>
          WebhookService.resource(kv, graaljs, IO.pure(cfg)).use { svc =>
            val app = httpApp {
              WebhookModule.routes(svc)
              command[Unit]("record") {
                val text = param[String]("text", "text")
                handle { recorded.complete(text.value).void }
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
            WebhookService.resource(kv, graaljs, IO.pure(cfg.copy(enabled = false))).use { restarted =>
              for
                summaries <- restarted.list
                _ = assertEquals(summaries.map(_.name), List("tg-bot"))
                detail <- restarted.get("tg-bot")
                _ = assertEquals(detail.code, "return 1;")
                _ <- restarted.remove("tg-bot")
                empty <- restarted.list
                _ = assertEquals(empty, Nil)
              yield ()
            }
        }
      yield ()
    }.timeout(45.seconds)
  }
