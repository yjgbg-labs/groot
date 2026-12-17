package groot.stream

import cats.effect.{Deferred, IO}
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
import munit.CatsEffectSuite
import scala.concurrent.duration.*

class StreamSuite extends CatsEffectSuite:
  private def json(raw: String): Json =
    parse(raw).fold(throw _, identity)

  test("StreamConfig parses defaults and validates positive/duration fields") {
    val defaultCfg = ConfigLoader.parseSection("", StreamModule.config)
    assertEquals(defaultCfg, Right(StreamConfig()))

    val custom = ConfigLoader.parseSection(
      """
        stream {
          defaultCpu = "2s"
          defaultTimeout = "15s"
          defaultConcurrency = 2
          maxConcurrency = 16
          maxEventBytes = 65536
        }
      """,
      StreamModule.config
    )
    assertEquals(custom, Right(StreamConfig("2s", "15s", 2, 16, 65536)))

    assert(ConfigLoader.parseSection("stream { defaultConcurrency = 0 }", StreamModule.config).isLeft)
    assert(ConfigLoader.parseSection("""stream { defaultTimeout = "not-a-duration" }""", StreamModule.config).isLeft)
  }

  test("JsonSchemaValidator validates schema definitions and event payloads") {
    val schema = json("""{
      "type": "object",
      "required": ["reqId", "method", "path"],
      "additionalProperties": false,
      "properties": {
        "reqId": { "type": "string", "minLength": 1 },
        "method": { "type": "string", "enum": ["GET", "POST"] },
        "path": { "type": "string", "pattern": "^/" },
        "retries": { "type": "integer", "minimum": 0, "maximum": 5 },
        "tags": { "type": "array", "items": { "type": "string" }, "maxItems": 2 }
      }
    }""")
    assertEquals(JsonSchemaValidator.validateSchema(schema), Right(()))

    val valid = json("""{"reqId":"r1","method":"GET","path":"/ping","retries":2,"tags":["a","b"]}""")
    assertEquals(JsonSchemaValidator.validate(schema, valid), Nil)

    val badMethod = json("""{"reqId":"r1","method":"DELETE","path":"ping","extra":1,"tags":["a","b","c"]}""")
    val errs = JsonSchemaValidator.validate(schema, badMethod)
    assert(errs.exists(_.contains("$.method")), errs.toString)
    assert(errs.exists(_.contains("$.path")), errs.toString)
    assert(errs.exists(_.contains("$.extra")), errs.toString)
    assert(errs.exists(_.contains("$.tags")), errs.toString)

    assert(JsonSchemaValidator.validateSchema(json("""{"type":"bogus"}""")).isLeft)
    assert(JsonSchemaValidator.validateSchema(json("""{"pattern":"[unclosed"}""")).isLeft)
  }

  test("stream CRUD, KV persistence, schema enforcement, GraalJS execution and multi-hop forwarding") {
    temporary.use { home =>
      Queue.unbounded[IO, String].flatMap { recorded =>
        val kv = KvService.forHome(home)
        val sdkApp = httpApp {
          command[Unit]("record") {
            val value = param[String]("value", "recorded value")
            handle { recorded.offer(value.value) }
          }
        }
        GraalManager.resource(home.resolve("graaljs"), IO.pure(GraalCommandSdk(sdkApp)), Signal.constant(GraalJsConfig())).use { graaljs =>
          val orderSchema = json("""{
            "type": "object",
            "required": ["orderId", "amount"],
            "properties": {
              "orderId": { "type": "string", "minLength": 1 },
              "amount": { "type": "number", "exclusiveMinimum": 0 }
            }
          }""")

          StreamService.resource(kv, graaljs).use { svc =>
            for
              info <- svc.add("orders", StreamDefineRequest(orderSchema, Some("Incoming orders")))
              _ = assertEquals(info.name, "orders")
              _ = assertEquals(info.listenerCount, 0)

              // Invalid payload rejected by schema before dispatch
              bad <- svc.publish("orders", json("""{"orderId":"o1","amount":-5}""")).attempt
              _ = assert(bad.left.exists { case e: StreamFailure => e.code == "stream_schema_violation"; case _ => false }, bad.toString)

              // Add listener receiving raw `event` and `meta`
              l1 <- svc.addListener(
                "orders",
                "audit",
                ListenerAddRequest(
                  code = """// leading comment
                    await tools.record({ value: `${event.orderId}:${event.amount}:${meta.stream}` });
                  """,
                  concurrency = Some(2)
                )
              )
              _ = assertEquals(l1.concurrency, 2)

              // Duplicate add without overwrite fails with 409
              dup <- svc.addListener("orders", "audit", ListenerAddRequest(code = "return 1;")).attempt
              _ = assert(dup.left.exists { case e: StreamFailure => e.code == "listener_exists"; case _ => false })

              // Cannot remove stream with attached listeners unless force=true
              delBlocked <- svc.remove("orders", force = false).attempt
              _ = assert(delBlocked.left.exists { case e: StreamFailure => e.code == "stream_has_listeners"; case _ => false })

              // Publish valid event and verify GraalJS received pure event + meta
              receipt <- svc.publish("orders", json("""{"orderId":"ord-42","amount":99.5}"""))
              _ = assertEquals(receipt.dispatched, 1)
              got <- recorded.take.timeout(10.seconds)
              _ = assertEquals(got, "ord-42:99.5:orders")
              _ <- awaitUntil(svc.listListeners(Some("orders")))(_.headOption.exists(_.succeeded == 1L))
            yield ()
          } *>
            // Restart StreamService against same KV: definitions & listeners must survive
            StreamService.resource(kv, graaljs).use { restarted =>
              for
                streams <- restarted.list
                _ = assertEquals(streams.map(_.name), List("orders"))
                listeners <- restarted.listListeners(Some("orders"))
                _ = assertEquals(listeners.map(_.name), List("audit"))
                _ <- restarted.remove("orders", force = true)
                empty <- restarted.list
                _ = assertEquals(empty, Nil)
              yield ()
            }
        }
      }
    }.timeout(30.seconds)
  }

  test("push backpressure blocks publish when listener concurrency is saturated") {
    temporary.use { home =>
      for
        firstEntered <- Deferred[IO, Unit]
        releaseFirst <- Deferred[IO, Unit]
        secondDone <- Deferred[IO, Unit]
        _ <- {
          val kv = KvService.forHome(home)
          val sdkApp = httpApp {
            command[Unit]("onEvent") {
              val id = param[String]("id", "event id")
              handle {
                if id.value == "e1" then firstEntered.complete(()).void *> releaseFirst.get
                else secondDone.complete(()).void
              }
            }
          }
          GraalManager.resource(home.resolve("graaljs"), IO.pure(GraalCommandSdk(sdkApp)), Signal.constant(GraalJsConfig())).use { graaljs =>
            StreamService.resource(kv, graaljs).use { svc =>
              val schema = json("""{"type":"object","required":["id"],"properties":{"id":{"type":"string"}}}""")
              for
                _ <- svc.add("jobs", StreamDefineRequest(schema))
                _ <- svc.addListener(
                  "jobs",
                  "worker",
                  ListenerAddRequest(
                    code = """await tools.onEvent({ id: event.id });""",
                    concurrency = Some(1)
                  )
                )
                // First publish acquires the single concurrency slot and returns immediately
                r1 <- svc.publish("jobs", json("""{"id":"e1"}"""))
                _ = assertEquals(r1.dispatched, 1)
                _ <- firstEntered.get.timeout(10.seconds)

                // Second publish must block because concurrency=1 is saturated
                secondPublishDone <- Deferred[IO, PublishReceipt]
                fiber <- (svc.publish("jobs", json("""{"id":"e2"}""")).flatMap(secondPublishDone.complete)).start
                _ <- IO.sleep(250.millis)
                stillBlocked <- secondPublishDone.tryGet
                _ = assertEquals(stillBlocked, None, "second publish should block while concurrency=1 slot is occupied")

                // Release first event -> second publish unblocks and completes
                _ <- releaseFirst.complete(())
                r2 <- secondPublishDone.get.timeout(10.seconds)
                _ = assertEquals(r2.dispatched, 1)
                _ <- fiber.joinWithNever
                _ <- secondDone.get.timeout(10.seconds)
                _ <- awaitUntil(svc.listListeners(Some("jobs")))(_.headOption.exists(l => l.succeeded == 2L && l.inFlight == 0))
              yield ()
            }
          }
        }
      yield ()
    }.timeout(30.seconds)
  }

  test("listener can publish to downstream stream via tools.stream.publish") {
    temporary.use { home =>
      for
        downstreamDone <- Deferred[IO, String]
        sdkRef <- Deferred[IO, GraalCommandSdk]
        kv = KvService.forHome(home)
        _ <- GraalManager.resource(home.resolve("graaljs"), sdkRef.get, Signal.constant(GraalJsConfig())).use { graaljs =>
          StreamService.resource(kv, graaljs).use { svc =>
            val app = httpApp {
              StreamModule.routes(svc)
              command[Unit]("done") {
                val msg = param[String]("msg", "message")
                handle { downstreamDone.complete(msg.value).void }
              }
            }
            for
              _ <- sdkRef.complete(GraalCommandSdk(app))
              _ <- svc.add("raw", StreamDefineRequest(json("""{"type":"object","required":["n"],"properties":{"n":{"type":"integer"}}}""")))
              _ <- svc.add("doubled", StreamDefineRequest(json("""{"type":"object","required":["v"],"properties":{"v":{"type":"integer"}}}""")))
              _ <- svc.addListener("raw", "double", ListenerAddRequest(code = """await tools.stream.publish({ stream: "doubled", body: { v: event.n * 2 } });"""))
              _ <- svc.addListener("doubled", "sink", ListenerAddRequest(code = """await tools.done({ msg: String(event.v) });"""))
              _ <- svc.publish("raw", json("""{"n":21}"""))
              result <- downstreamDone.get.timeout(10.seconds)
              _ = assertEquals(result, "42")
            yield ()
          }
        }
      yield ()
    }.timeout(30.seconds)
  }
