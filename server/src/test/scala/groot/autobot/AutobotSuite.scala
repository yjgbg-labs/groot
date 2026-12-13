package groot.autobot

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import com.sun.net.httpserver.{HttpExchange, HttpServer}
import framework.rpcDsl.*
import groot.core.graaljs.GraalTestSupport.temporary
import io.circe.Json
import io.circe.parser.parse
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.FileTime
import java.util.concurrent.ConcurrentLinkedQueue
import munit.CatsEffectSuite
import org.http4s.{Method, Request, Status, Uri}
import scala.jdk.CollectionConverters.*

class AutobotSuite extends CatsEffectSuite:
  private final case class CapturedReq(
      method: String,
      path: String,
      headers: Map[String, String],
      body: Array[Byte]
  ):
    def utf8: String = new String(body, UTF_8)
    def json: Json = parse(utf8).getOrElse(Json.Null)

  private def mockLsServer(
      handler: (String, Map[String, String], Array[Byte]) => (Int, Array[Byte])
  ): Resource[IO, (Int, ConcurrentLinkedQueue[CapturedReq])] =
    Resource.make(IO.blocking {
      val captured = new ConcurrentLinkedQueue[CapturedReq]()
      val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
      server.createContext(
        "/",
        (ex: HttpExchange) => {
          val reqBytes = ex.getRequestBody.readAllBytes()
          val hdrs = ex.getRequestHeaders.entrySet().asScala.map { e =>
            e.getKey.toLowerCase -> e.getValue.asScala.mkString(",")
          }.toMap
          val path = ex.getRequestURI.getRawPath
          captured.add(CapturedReq(ex.getRequestMethod, path, hdrs, reqBytes))
          val (status, respBytes) = handler(path, hdrs, reqBytes)
          ex.getResponseHeaders.add("Content-Type", if path.endsWith("SendAgentMessage") then "application/proto" else "application/json")
          ex.sendResponseHeaders(status, if respBytes.isEmpty then -1L else respBytes.length.toLong)
          if respBytes.nonEmpty then
            val os = ex.getResponseBody
            os.write(respBytes)
            os.close()
          else ex.close()
        }
      )
      server.start()
      (server, captured)
    }) { (server, _) => IO.blocking(server.stop(0)) }.map { (server, captured) =>
      (server.getAddress.getPort, captured)
    }

  private def decodeProtoStrings(bytes: Array[Byte]): Map[Int, String] =
    var idx = 0
    def readVarint(): Int =
      var res = 0
      var shift = 0
      var cont = true
      while cont do
        val b = bytes(idx) & 0xff
        idx += 1
        res |= (b & 0x7f) << shift
        if (b & 0x80) == 0 then cont = false else shift += 7
      res

    val out = Map.newBuilder[Int, String]
    while idx < bytes.length do
      val tag = readVarint()
      val fieldNum = tag >>> 3
      assertEquals(tag & 0x07, 2)
      val len = readVarint()
      out += (fieldNum -> new String(bytes, idx, len, UTF_8))
      idx += len
    out.result()

  test("status skips dead daemons, create/list/get/update/archive/delete map Connect-RPC JSON accurately, and HTTP routes return expected status codes") {
    temporary.use { tmp =>
      val convId = "11111111-2222-3333-4444-555555555555"
      val daemonDir = tmp.resolve("daemon")
      val brainDir = tmp.resolve("brain")

      val ls = mockLsServer { (path, hdrs, body) =>
        assertEquals(hdrs.get("connect-protocol-version"), Some("1"))
        assertEquals(hdrs.get("x-antigravity-csrf-token"), Some("secret-tok-1"))
        path match
          case "/product.v1.ConversationService/CreateConversation" =>
            val j = parse(new String(body, UTF_8)).toOption.get
            val title = j.hcursor.get[String]("title").getOrElse("Untitled")
            val resp =
              s"""{
                "conversation": {
                  "id": "$convId",
                  "metadata": {
                    "createTime": "2026-11-30T12:00:00Z",
                    "projectId": "default-cli-project",
                    "tags": ["autobot", "ops"]
                  },
                  "annotations": { "title": "$title" },
                  "state": {
                    "summary": "Auto triage summary",
                    "runState": "RUN_STATE_RUNNING",
                    "updateTime": "2026-11-30T12:00:01Z"
                  }
                }
              }"""
            200 -> resp.getBytes(UTF_8)

          case "/product.v1.ConversationService/UpdateConversation" =>
            val j = parse(new String(body, UTF_8)).toOption.get
            val ann = j.hcursor.downField("annotations")
            val pinned = ann.get[Boolean]("pinned").getOrElse(false)
            val archived = ann.get[Boolean]("archived").getOrElse(false)
            val title = ann.get[String]("title").getOrElse("Bot A")
            val resp =
              s"""{
                "id": "$convId",
                "metadata": { "projectId": "default-cli-project", "tags": ["autobot"] },
                "annotations": { "title": "$title", "pinned": $pinned, "archived": $archived },
                "state": { "runState": "RUN_STATE_IDLE" }
              }"""
            200 -> resp.getBytes(UTF_8)

          case "/product.v1.ConversationService/ListConversations" =>
            val resp =
              s"""{
                "conversations": [
                  {
                    "id": "$convId",
                    "metadata": { "projectId": "default-cli-project", "tags": ["autobot"] },
                    "annotations": { "title": "Running Bot" },
                    "state": { "runState": "RUN_STATE_RUNNING" }
                  },
                  {
                    "id": "22222222-2222-3333-4444-555555555555",
                    "metadata": { "projectId": "default-cli-project", "tags": ["autobot"] },
                    "annotations": { "title": "Idle Bot" },
                    "state": { "runState": "RUN_STATE_IDLE" }
                  }
                ],
                "nextPageToken": "tok_next_2"
              }"""
            200 -> resp.getBytes(UTF_8)

          case "/product.v1.ConversationService/GetConversation" =>
            val j = parse(new String(body, UTF_8)).toOption.get
            val targetId = j.hcursor.get[String]("conversationId").getOrElse("")
            if targetId == convId then
              val resp =
                s"""{
                  "id": "$convId",
                  "metadata": { "projectId": "default-cli-project" },
                  "annotations": { "title": "Bot A" },
                  "state": { "summary": "Done", "runState": "RUN_STATE_IDLE" }
                }"""
              200 -> resp.getBytes(UTF_8)
            else
              404 -> """{"code":"not_found","message":"conversation not found"}""".getBytes(UTF_8)

          case "/product.v1.ConversationService/DeleteConversation" =>
            200 -> "{}".getBytes(UTF_8)

          case _ =>
            404 -> """{"code":"not_found"}""".getBytes(UTF_8)
      }

      ls.use { case (port, captured) =>
        val cfg = AutobotConfig(daemonDir = daemonDir.toString, brainDir = brainDir.toString)
        AutobotService.resource(IO.pure(cfg), isProcessAlive = pid => pid == 101L).use { svc =>
          val app = httpApp {
            AutobotRoutes.register(svc)
          }
          for
            // Offline before daemon file exists -> 409 autobot_offline
            offlineResp <- app.httpApp(Request[IO](Method.GET, Uri.unsafeFromString("/autobot/list")))
            _ = assertEquals(offlineResp.status, Status.Conflict)

            _ <- IO.blocking {
              Files.createDirectories(daemonDir)
              val logDir = brainDir.resolve(convId).resolve(".system_generated/logs")
              Files.createDirectories(logDir)
              Files.writeString(
                logDir.resolve("transcript.jsonl"),
                Seq(
                  """{"step_index":0,"type":"USER_INPUT","created_at":"2026-11-30T12:00:00Z","content":"<USER_REQUEST>\n检查集群节点状态\n</USER_REQUEST>"}""",
                  """{"step_index":1,"type":"GENERIC","content":"tool output ignored"}""",
                  """{"step_index":2,"type":"PLANNER_RESPONSE","created_at":"2026-11-30T12:00:05Z","model":"gemini-pro","thinking":"Checking nodes","content":"所有节点全部健康在线。"}"""
                ).mkString("\n") + "\n",
                UTF_8
              )
              // Dead PID 999 should be ignored; live PID 101 selected
              Files.writeString(daemonDir.resolve("ls_dead.json"), s"""{"httpPort":65530,"csrfToken":"dead","pid":999}""", UTF_8)
              Files.writeString(daemonDir.resolve("ls_live.json"), s"""{"httpPort":$port,"csrfToken":"secret-tok-1","pid":101}""", UTF_8)
            }

            st <- svc.status
            _ = assertEquals(st.online, true)
            _ = assertEquals(st.daemonCount, 1)
            _ = assertEquals(st.activePort, Some(port))

            created <- svc.create(
              CreateAutobotRequest(
                title = Some("Nightly Watcher"),
                prompt = Some("Check disk space"),
                model = Some("pro"),
                tags = Some(Vector("autobot", "ops")),
                pinned = Some(true)
              )
            )
            _ = assertEquals(created.id, convId)
            _ = assertEquals(created.pinned, true)
            _ = assertEquals(created.transcriptPath.isDefined, true)

            // Verify CreateConversation body format sent upstream
            createCall = captured.asScala.find(_.path.endsWith("/CreateConversation")).get
            _ = assertEquals(createCall.json.hcursor.get[String]("projectId").toOption, Some("default-cli-project"))
            _ = assertEquals(createCall.json.hcursor.get[String]("model").toOption, Some("pro"))
            _ = assertEquals(
              createCall.json.hcursor.downField("prompt").downArray.get[String]("text").toOption,
              Some("Check disk space")
            )

            runningOnly <- svc.list(tag = Some("autobot"), runState = Some("running"))
            _ = assertEquals(runningOnly.conversations.map(_.id), Vector(convId))
            _ = assertEquals(runningOnly.nextPageToken, Some("tok_next_2"))

            msgs <- svc.messages(convId, limit = 10, includeThinking = true)
            _ = assertEquals(msgs.totalMatchedTurns, 2)
            _ = assertEquals(msgs.messages(0).role, "user")
            _ = assertEquals(msgs.messages(0).content, "检查集群节点状态")
            _ = assertEquals(msgs.messages(1).role, "assistant")
            _ = assertEquals(msgs.messages(1).content, "所有节点全部健康在线。")
            _ = assertEquals(msgs.messages(1).thinking, Some("Checking nodes"))

            archived <- svc.archive(convId, archived = true)
            _ = assertEquals(archived.archived, true)

            // Missing conversation -> 404 autobot_not_found
            missingResp <- app.httpApp(Request[IO](Method.GET, Uri.unsafeFromString("/autobot/get?id=99999999-0000-0000-0000-000000000000")))
            _ = assertEquals(missingResp.status, Status.NotFound)

            // Path traversal ID -> 400 invalid_autobot
            badIdResp <- app.httpApp(Request[IO](Method.GET, Uri.unsafeFromString("/autobot/messages?id=..%2Fetc")))
            _ = assertEquals(badIdResp.status, Status.BadRequest)

            deleted <- svc.delete(convId)
            _ = assertEquals(deleted.ok, true)
          yield ()
        }
      }
    }
  }

  test("send encodes SendAgentMessage Protobuf accurately and fails over across multiple live daemons") {
    temporary.use { tmp =>
      val convId = "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"
      val daemonDir = tmp.resolve("daemon")
      val newerDaemon = mockLsServer((_, _, _) => 404 -> """{"code":"not_found"}""".getBytes(UTF_8))
      val olderDaemon = mockLsServer { (path, _, _) =>
        if path.endsWith("/SendAgentMessage") then 200 -> Array.emptyByteArray
        else
          200 -> s"""{"id":"$convId","annotations":{"title":"Recovered Bot"},"state":{"runState":"RUN_STATE_RUNNING"}}""".getBytes(UTF_8)
      }

      (newerDaemon, olderDaemon).tupled.use { case ((port1, _), (port2, reqs2)) =>
        val cfg = AutobotConfig(daemonDir = daemonDir.toString, brainDir = tmp.resolve("brain").toString)
        AutobotService.resource(IO.pure(cfg), isProcessAlive = _ => true).use { svc =>
          for
            _ <- IO.blocking {
              Files.createDirectories(daemonDir)
              val fOld = daemonDir.resolve("ls_old.json")
              val fNew = daemonDir.resolve("ls_new.json")
              Files.writeString(fOld, s"""{"httpPort":$port2,"csrfToken":"tok2","pid":1}""", UTF_8)
              Files.setLastModifiedTime(fOld, FileTime.fromMillis(1000L))
              Files.writeString(fNew, s"""{"httpPort":$port1,"csrfToken":"tok1","pid":1}""", UTF_8)
              Files.setLastModifiedTime(fNew, FileTime.fromMillis(2000L))
            }
            sent <- svc.send(SendAutobotRequest(id = convId, message = "继续下一阶段巡检", title = Some("Autobot Dispatch")))
            _ = assertEquals(sent.ok, true)
            _ = assertEquals(sent.daemonPort, port2)
            _ = assertEquals(sent.conversation.map(_.running), Some(true))
            sendCall = reqs2.asScala.find(_.path.endsWith("/SendAgentMessage")).get
            decoded = decodeProtoStrings(sendCall.body)
            _ = assertEquals(decoded.get(1), Some("继续下一阶段巡检"))
            _ = assertEquals(decoded.get(2), Some(convId))
            _ = assertEquals(decoded.get(5), Some("Autobot Dispatch"))
          yield ()
        }
      }
    }
  }
