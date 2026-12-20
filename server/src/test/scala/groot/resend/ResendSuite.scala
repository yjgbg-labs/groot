package groot.resend

import cats.effect.{IO, Resource}
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import groot.core.config.ConfigLoader
import groot.core.http.JdkHttp
import io.circe.Json
import io.circe.parser.parse
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.ConcurrentLinkedQueue
import munit.CatsEffectSuite
import scala.jdk.CollectionConverters.*

class ResendSuite extends CatsEffectSuite:
  private final case class Captured(method: String, path: String, query: Option[String], auth: Option[String], body: String)

  private def mockServer(handler: HttpExchange => (Int, String)): Resource[IO, (String, ConcurrentLinkedQueue[Captured])] =
    Resource.make(IO.blocking {
      val captured = new ConcurrentLinkedQueue[Captured]()
      val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
      server.createContext("/", (ex: HttpExchange) => {
        val body = new String(ex.getRequestBody.readAllBytes(), UTF_8)
        val auth = Option(ex.getRequestHeaders.getFirst("Authorization"))
        captured.add(Captured(ex.getRequestMethod, ex.getRequestURI.getRawPath, Option(ex.getRequestURI.getRawQuery), auth, body))
        val (status, resp) = handler(ex)
        val bytes = resp.getBytes(UTF_8)
        ex.getResponseHeaders.add("Content-Type", "application/json")
        ex.sendResponseHeaders(status, bytes.length.toLong)
        val os = ex.getResponseBody
        os.write(bytes)
        os.close()
      })
      server.start()
      (server, captured)
    }) { (server, _) => IO.blocking(server.stop(0)) }.map { (server, captured) =>
      (s"http://127.0.0.1:${server.getAddress.getPort}", captured)
    }

  test("ResendConfig parses defaults and validates fields") {
    assertEquals(ConfigLoader.parseSection("", ResendModule.config), Right(ResendConfig()))
    val parsed = ConfigLoader.parseSection(
      """
        resend {
          apiKey = ""
          defaultFrom = "me@yjgbg.com"
          apiBase = "https://api.resend.com"
          timeout = "15s"
        }
      """,
      ResendModule.config
    )
    assertEquals(parsed, Right(ResendConfig("", "me@yjgbg.com", "https://api.resend.com", "15s")))
    assert(ConfigLoader.parseSection("""resend { timeout = "not-a-duration" }""", ResendModule.config).isLeft)
  }

  test("send, email.list/get, received.list/get/attachment, raw api and missing apiKey error") {
    val res = for
      http <- JdkHttp.clientResource()
      (baseUrl, captured) <- mockServer { ex =>
        (ex.getRequestMethod, ex.getRequestURI.getRawPath) match
          case ("POST", "/emails") =>
            (200, """{"id":"em_123"}""")
          case ("GET", "/emails") =>
            (200, """{"data":[{"id":"em_123"}]}""")
          case ("GET", "/emails/em_123") =>
            (200, """{"id":"em_123","last_event":"delivered"}""")
          case ("GET", "/emails/receiving") =>
            (200, """{"data":[{"id":"rx_1"}]}""")
          case ("GET", "/emails/receiving/rx_1") =>
            (200, """{"id":"rx_1","subject":"Hi","text":"Hello"}""")
          case ("GET", "/emails/receiving/rx_1/attachments/att_1") =>
            (200, """{"id":"att_1","filename":"a.txt","download_url":"https://cdn.example/a.txt"}""")
          case ("GET", "/domains") =>
            (200, """{"data":[{"name":"yjgbg.com","status":"verified"}]}""")
          case _ =>
            (404, """{"message":"Not found"}""")
      }
      svc <- ResendService.resource(http, IO.pure(ResendConfig(apiKey = "re_test_key", defaultFrom = "me@yjgbg.com", apiBase = baseUrl)))
      unconfigured <- ResendService.resource(http, IO.pure(ResendConfig(apiKey = "", defaultFrom = "me@yjgbg.com", apiBase = baseUrl)))
    yield (svc, unconfigured, captured)

    res.use { (svc, unconfigured, captured) =>
      for
        missingKey <- unconfigured.listEmails().attempt
        _ = assert(missingKey.left.exists { case e: ResendFailure => e.code == "resend_unconfigured"; case _ => false })

        receipt <- svc.send(ResendSendRequest(
          to = List("alice@example.com"),
          subject = "Test Subject",
          text = Some("Hello Alice"),
          headers = Some(Map("In-Reply-To" -> "<orig@example.com>"))
        ))
        _ = assertEquals(receipt, ResendSendReceipt("em_123"))

        sentList <- svc.listEmails(Some(10))
        _ = assert(sentList.hcursor.downField("data").downArray.get[String]("id").contains("em_123"))

        sentDetail <- svc.getEmail("em_123")
        _ = assert(sentDetail.hcursor.get[String]("last_event").contains("delivered"))

        rxList <- svc.listReceived(Some(5))
        _ = assert(rxList.hcursor.downField("data").downArray.get[String]("id").contains("rx_1"))

        rxDetail <- svc.getReceived("rx_1")
        _ = assert(rxDetail.hcursor.get[String]("text").contains("Hello"))

        att <- svc.getReceivedAttachment("rx_1", "att_1")
        _ = assert(att.hcursor.get[String]("filename").contains("a.txt"))

        domains <- svc.api(ResendApiRequest(path = "/domains"))
        _ = assertEquals(domains.status, 200)
        _ = assert(domains.body.hcursor.downField("data").downArray.get[String]("name").contains("yjgbg.com"))

        reqs = captured.asScala.toVector
        _ = assert(reqs.forall(_.auth.contains("Bearer re_test_key")))
        sendBody = parse(reqs.head.body).getOrElse(Json.Null)
        _ = assertEquals(sendBody.hcursor.get[String]("from").toOption, Some("me@yjgbg.com"))
        _ = assertEquals(sendBody.hcursor.downField("headers").get[String]("In-Reply-To").toOption, Some("<orig@example.com>"))
      yield ()
    }
  }
