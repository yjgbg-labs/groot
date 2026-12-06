package groot.graaljs

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import framework.rpcDsl.*
import fs2.concurrent.{Signal, SignallingRef}
import io.circe.Json
import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.sql.DriverManager
import munit.CatsEffectSuite
import org.http4s.{Header, Method, Request, Status, Uri}
import org.http4s.circe.*
import org.typelevel.ci.CIString
import org.graalvm.polyglot.Source
import scala.concurrent.duration.*
import scala.util.Using
import GraalTestSupport.*

class GraalManagerSuite extends CatsEffectSuite:
  private case class Invocation(task: GraalTask, source: String, done: Deferred[IO, RunResult], cancellation: Deferred[IO, TaskError])
  private class StubRunner(val calls: Ref[IO, Vector[Invocation]], cleanup: IO[Unit]) extends GraalRunner:
    def start(task: GraalTask, source: Source): IO[GraalExecution] =
      for
        done <- Deferred[IO, RunResult]
        cancellation <- Deferred[IO, TaskError]
        _ <- calls.update(_ :+ Invocation(task, source.getCharacters.toString, done, cancellation))
      yield new GraalExecution:
        def result = done.get
        def cancel(reason: TaskError) =
          val state = if reason.code == "cancelled" || reason.code == "interrupted" then reason.code else "failed"
          cancellation.complete(reason).void *> cleanup *> done.complete(RunResult(state, Some(1d), 2d, Some(reason))).void

    def invocation(id: String): IO[Invocation] = calls.get.map(_.find(_.task.id == id).get)
    def finish(id: String, result: Option[Json] = None): IO[Unit] =
      invocation(id).flatMap(_.done.complete(RunResult("succeeded", Some(1d), 2d, None, result))).void

  private def stub(cleanup: IO[Unit] = IO.unit): IO[StubRunner] = Ref.of[IO, Vector[Invocation]](Vector.empty).map(new StubRunner(_, cleanup))
  private val source = "  const message = '中文🙂';\nreturn message;\n"
  private def defaultCfg: Signal[IO, GraalJsConfig] = Signal.constant(GraalJsConfig())
  private def submit(manager: GraalManager, timeout: String = "30s", resource: Map[String, Double] = Map.empty) =
    manager.submit(Source.newBuilder("js", source, "test.js").buildLiteral(), "10s", timeout, Map.empty, resource)

  private def captureGraalStdout[A](run: IO[A]): IO[(A, Vector[Json])] =
    Resource.make(IO {
      val previous = System.out
      val bytes = new ByteArrayOutputStream
      val stream = new PrintStream(bytes, true, UTF_8)
      System.setOut(stream)
      (previous, bytes, stream)
    }) { (previous, _, stream) => IO { System.setOut(previous); stream.close() } }.use { (_, bytes, _) =>
      run.map { value =>
        val records = bytes.toString(UTF_8).linesIterator
          .flatMap(line => io.circe.parser.parse(line).toOption)
          .filter(_.hcursor.get[String]("type") == Right("graaljs"))
          .toVector
        (value, records)
      }
    }

  test("completion waiters are independent and observe terminal state only after context cleanup and persistence") {
    temporary.use { home =>
      for
        release <- Deferred[IO, Unit]
        observed <- Deferred[IO, GraalTask]
        runner <- stub(release.get)
        _ <- GraalManager.managed(home.resolve("data"), Resource.pure(runner), defaultCfg).use { manager =>
          (for
            task <- submit(manager)
            disconnected <- manager.await(task.id).start
            _ <- disconnected.cancel
            stillRunning <- manager.status(task.id)
            _ = assertEquals(stillRunning.state, "running")
            waiting <- manager.await(task.id).flatMap(observed.complete).start
            _ <- manager.cancel(task.id)
            call <- runner.invocation(task.id)
            _ <- call.cancellation.get
            pending <- observed.tryGet
            _ = assertEquals(pending, None)
            _ <- release.complete(())
            result <- observed.get.timeout(5.seconds)
            _ = assertEquals(result.state, "cancelled")
            saved <- manager.status(task.id)
            _ = assertEquals(result, saved)
            resView <- manager.result(task.id, wait = false)
            _ = assertEquals(resView.state, "cancelled")
            _ = assert(!resView.hasResult)
            completed <- manager.await(task.id)
            _ = assertEquals(completed, saved)
            _ <- waiting.joinWithNever
          yield ()).guarantee(release.complete(()).void)
        }
      yield ()
    }
  }

  test("concurrent admissions reserve exactly sixteen slots and release them in FIFO order") {
    temporary.use { home =>
      for
        runner <- stub()
        _ <- GraalManager.managed(home.resolve("data"), Resource.pure(runner), defaultCfg).use { manager =>
          for
            _ <- (1 to 19).toList.parTraverse(_ => submit(manager))
            active <- manager.list
            _ = assertEquals(active.count(_.state == "running"), 16)
            queued = active.filter(_.state == "queued")
            _ = assertEquals(queued.size, 3)
            cancelled <- manager.cancel(queued(1).id)
            _ = assertEquals(cancelled.state, "cancelled")
            _ <- runner.finish(active.head.id)
            _ <- awaitUntil(manager.status(queued.head.id))(_.state == "running")
            first <- runner.invocation(queued.head.id)
            _ = assertEquals(first.source, source)
            _ <- runner.finish(active(1).id)
            _ <- awaitUntil(manager.status(queued(2).id))(_.state == "running")
            calls <- runner.calls.get
            _ = assertEquals(calls.takeRight(2).map(_.task.id), Vector(queued.head.id, queued(2).id))
            _ = assert(!calls.exists(_.task.id == cancelled.id))
            repeated <- manager.cancel(cancelled.id)
          yield assertEquals(repeated, cancelled)
        }
      yield ()
    }
  }

  test("a finalization failure releases completion waiters with an error instead of hanging shutdown") {
    temporary.use { home =>
      for
        runner <- stub()
        _ <- GraalManager.managed(home.resolve("data"), Resource.pure(runner), defaultCfg).use { manager =>
          for
            task <- submit(manager)
            waiting <- manager.await(task.id).attempt.start
            _ <- IO.sleep(20.millis)
            _ <- IO.blocking {
              Using.resource(DriverManager.getConnection(s"jdbc:sqlite:${home.resolve("data/tasks.sqlite3")}")) { db =>
                Using.resource(db.createStatement())(_.executeUpdate("DELETE FROM tasks"))
              }
            }
            _ <- runner.finish(task.id)
            result <- waiting.joinWithNever.timeout(5.seconds)
          yield assert(result.isLeft)
        }.timeout(10.seconds)
      yield ()
    }
  }

  test("cancellation keeps the reservation until cleanup finishes, and queued time does not consume timeout") {
    temporary.use { home =>
      for
        release <- Deferred[IO, Unit]
        runner <- stub(release.get)
        _ <- GraalManager.managed(home.resolve("data"), Resource.pure(runner), Signal.constant(GraalJsConfig(maxConcurrent = 1))).use { manager =>
          (for
            first <- submit(manager)
            second <- submit(manager, "50ms")
            _ <- IO.sleep(100.millis)
            waiting <- manager.status(second.id)
            _ = assertEquals(waiting.state, "queued")
            cancelled <- manager.cancel(first.id)
            _ = assertEquals(cancelled.state, "cancelling")
            call <- runner.invocation(first.id)
            _ <- call.cancellation.get
            stillWaiting <- manager.status(second.id)
            _ = assertEquals(stillWaiting.state, "queued")
            _ <- release.complete(())
            finalState <- awaitUntil(manager.status(second.id))(_.terminal)
            _ = assertEquals(finalState.error.map(_.code), Some("timeout"))
            _ = assert(finalState.elapsedTimeMs >= 100d)
          yield ()).guarantee(release.complete(()).void)
        }
      yield ()
    }
  }

  test("graaljs.result distinguishes undefined, null and structured JSON values, awaits when requested, and logs JSON to stdout") {
    temporary.use { home =>
      for
        runner <- stub()
        captured <- captureGraalStdout {
          GraalManager.managed(home.resolve("data"), Resource.pure(runner), defaultCfg).use { manager =>
            for
              tUndef <- submit(manager)
              tNull <- submit(manager)
              tObj <- submit(manager)
              inFlight <- manager.result(tObj.id, wait = false)
              _ = assertEquals(inFlight.state, "running")
              _ = assert(!inFlight.hasResult)
              _ = assertEquals(inFlight.result, None)
              waiter <- manager.result(tObj.id, wait = true).start
              _ <- runner.finish(tUndef.id, None)
              _ <- runner.finish(tNull.id, Some(Json.Null))
              expectedJson = Json.obj("ok" -> Json.True, "items" -> Json.arr(Json.fromInt(1), Json.fromString("中文🙂")))
              _ <- runner.finish(tObj.id, Some(expectedJson))
              awaitedObj <- waiter.joinWithNever.timeout(5.seconds)
              rUndef <- manager.result(tUndef.id, wait = false)
              rNull <- manager.result(tNull.id, wait = false)
            yield (tUndef.id, tNull.id, tObj.id, rUndef, rNull, awaitedObj, expectedJson)
          }
        }
      yield
        val ((idUndef, idNull, idObj, rUndef, rNull, awaitedObj, expectedJson), logs) = captured
        assertEquals(rUndef.hasResult, false)
        assertEquals(rUndef.result, None)
        assertEquals(rNull.hasResult, true)
        assertEquals(rNull.result, Some(Json.Null))
        assertEquals(awaitedObj.hasResult, true)
        assertEquals(awaitedObj.result, Some(expectedJson))
        val taskEvents = logs.filter(_.hcursor.get[String]("event") == Right("task"))
        assertEquals(taskEvents.flatMap(_.hcursor.get[String]("taskId").toOption).toSet, Set(idUndef, idNull, idObj))
        assertEquals(
          taskEvents.find(_.hcursor.get[String]("taskId") == Right(idObj)).flatMap(_.hcursor.get[Boolean]("hasResult").toOption),
          Some(true)
        )
    }
  }

  test("SQLite migrates v1 databases, retains completed tasks and results, and recovery interrupts abandoned tasks") {
    temporary.use { home =>
      val data = home.resolve("data")
      for
        // Seed a legacy v1 SQLite database (without result_json column and with legacy logPath field in task_json)
        _ <- IO.blocking {
          java.nio.file.Files.createDirectories(data)
          Class.forName("org.sqlite.JDBC")
          Using.resource(DriverManager.getConnection(s"jdbc:sqlite:${data.resolve("tasks.sqlite3")}")) { db =>
            Using.resource(db.createStatement()) { st =>
              st.execute("""CREATE TABLE tasks (
                seq INTEGER PRIMARY KEY AUTOINCREMENT,
                id TEXT NOT NULL UNIQUE,
                state TEXT NOT NULL,
                task_json TEXT NOT NULL,
                source TEXT NOT NULL
              )""")
              st.execute("PRAGMA user_version=1")
              st.executeUpdate(
                """INSERT INTO tasks(id, state, task_json, source) VALUES (
                  'gjs_legacy1', 'running',
                  '{"id":"gjs_legacy1","state":"running","cpuLimitMs":1000,"timeoutMs":5000,"memoryLimitBytes":4194304,"createdAt":"2026-11-01T00:00:00Z","startedAt":"2026-11-01T00:00:00Z","finishedAt":null,"cpuTimeMs":null,"elapsedTimeMs":0.0,"runTimeMs":null,"logPath":"/old/gjs_legacy1.log","error":null,"script":"/old/script.js"}',
                  'return 1;'
                )"""
              )
            }
          }
        }
        runner <- stub()
        id <- GraalManager.managed(data, Resource.pure(runner), defaultCfg).use { manager =>
          for
            second <- GraalManager.managed(data, Resource.pure(runner), defaultCfg).use(_ => IO.unit).attempt
            _ = assert(second.isLeft)
            recovered <- manager.status("gjs_legacy1")
            _ = assertEquals(recovered.state, "interrupted")
            _ = assertEquals(recovered.cpuTimeMs, None)
            task <- submit(manager)
            _ <- runner.finish(task.id, Some(Json.fromInt(99)))
            _ <- awaitUntil(manager.status(task.id))(_.terminal)
          yield task.id
        }
        _ <- GraalStore.resource(data).use { store =>
          for
            (saved, resOpt) <- store.getWithResult(id)
            _ = assertEquals(saved.state, "succeeded")
            _ = assertEquals(saved.hasResult, true)
            _ = assertEquals(resOpt, Some(Json.fromInt(99)))
            savedSource <- store.source(id)
            _ = assertEquals(savedSource, source)
          yield ()
        }
        header <- IO.blocking(java.nio.file.Files.readAllBytes(data.resolve("tasks.sqlite3")).take(16))
      yield assertEquals(new String(header, UTF_8), "SQLite format 3\u0000")
    }
  }

  test("HTTP validates required CPU/timeout, exposes graaljs.result, and removes logs/notifyOnFinish") {
    temporary.use { home =>
      for
        runner <- stub()
        _ <- GraalManager.managed(home.resolve("data"), Resource.pure(runner), Signal.constant(GraalJsConfig(resources = Map("adb" -> 2d)))).use { manager =>
          val app = httpApp { GraalJsRoutes.register(manager) }
          def request(path: String, query: (String, String)*) =
            Request[IO](uri = Uri.unsafeFromString(path).withQueryParams(query.toMap))
          val input = Seq("cpu" -> "1s", "timeout" -> "10s")
          def start(query: Seq[(String, String)] = input, code: String = source) =
            request("/graaljs/submit", query*).withMethod(Method.POST).withEntity(code)
          for
            created <- app.httpApp(start())
            json <- created.as[Json]
            _ = assertEquals(created.status, Status.Ok)
            id = json.hcursor.get[String]("id").toOption.get
            call <- runner.invocation(id)
            _ = assertEquals(call.source, JavaScript.source(source).getCharacters.toString)
            _ = assert(!json.asObject.get.contains("logPath"))
            missingCpu <- app.httpApp(start(input.filterNot(_._1 == "cpu")))
            _ = assertEquals(missingCpu.status, Status.BadRequest)
            missingTimeout <- app.httpApp(start(input.filterNot(_._1 == "timeout")))
            _ = assertEquals(missingTimeout.status, Status.BadRequest)
            badCpu <- app.httpApp(start(input.filterNot(_._1 == "cpu") :+ ("cpu" -> "0s")))
            _ = assertEquals(badCpu.status, Status.BadRequest)
            missingBody <- app.httpApp(request("/graaljs/submit", input*).withMethod(Method.POST))
            _ = assertEquals(missingBody.status, Status.BadRequest)
            _ <- List("", " \n\t").traverse_ { code =>
              app.httpApp(start(code = code)).map(response => assertEquals(response.status, Status.BadRequest))
            }
            unsupported <- app.httpApp(start().putHeaders(Header.Raw(CIString("Content-Type"), "application/json")))
            _ = assertEquals(unsupported.status, Status.UnsupportedMediaType)
            oversized <- app.httpApp(start(code = "中" * (Limits.maxSourceBytes / 3 + 1)))
            _ = assertEquals(oversized.status, Status.PayloadTooLarge)
            invalidUtf8 <- app.httpApp(start().withBodyStream(fs2.Stream.emits(Array[Byte](0xc3.toByte, 0x28)).covary[IO]))
            _ = assertEquals(invalidUtf8.status, Status.BadRequest)
            absent <- app.httpApp(request("/graaljs/result", "id" -> "gjs_missing", "wait" -> "false"))
            _ = assertEquals(absent.status, Status.NotFound)
            removedNotify <- app.httpApp(request("/graaljs/notifyOnFinish", "id" -> id))
            _ = assertEquals(removedNotify.status, Status.NotFound)
            removedLogs <- app.httpApp(request("/graaljs/logsFollow", "id" -> id))
            _ = assertEquals(removedLogs.status, Status.NotFound)
            runningRes <- app.httpApp(request("/graaljs/result", "id" -> id, "wait" -> "false")).flatMap(_.as[Json])
            _ = assertEquals(runningRes.hcursor.get[String]("state"), Right("running"))
            _ = assertEquals(runningRes.hcursor.get[Boolean]("hasResult"), Right(false))
            _ <- runner.finish(id, Some(Json.fromString("中文🙂")))
            doneRes <- app.httpApp(request("/graaljs/result", "id" -> id)).flatMap(_.as[Json])
            _ = assertEquals(doneRes.hcursor.get[String]("state"), Right("succeeded"))
            _ = assertEquals(doneRes.hcursor.get[Boolean]("hasResult"), Right(true))
            _ = assertEquals(doneRes.hcursor.get[String]("result"), Right("中文🙂"))
            openapi <- app.httpApp(request("/openapi.json")).flatMap(_.as[Json])
          yield
            assertEquals(openapi.hcursor.downField("paths").focus.get.asObject.get.keys.toSet,
              Set("/graaljs/submit", "/graaljs/list", "/graaljs/status", "/graaljs/result", "/graaljs/cancel"))
            val operation = openapi.hcursor.downField("paths").downField("/graaljs/submit").downField("post")
            assertEquals(operation.downField("requestBody").get[Boolean]("required"), Right(true))
            assertEquals(operation.downField("requestBody").downField("content").downField("text/plain").downField("schema").get[String]("type"), Right("string"))
            assertEquals(operation.get[List[Json]]("parameters").toOption.get.map(_.hcursor.get[String]("name").toOption.get), List("cpu", "timeout", "resource", "sessionId", "cwd"))
        }
      yield ()
    }
  }

  test("named resource pool allows non-conflicting head-of-line skip while reserving skipped declarations against starvation") {
    temporary.use { home =>
      for
        runner <- stub()
        cfg <- SignallingRef.of[IO, GraalJsConfig](GraalJsConfig(maxConcurrent = 8, resources = Map("cpu" -> 100d, "adb" -> 1d)))
        _ <- GraalManager.managed(home.resolve("data"), Resource.pure(runner), cfg).use { manager =>
          for
            unconfigured <- submit(manager, resource = Map("gpu" -> 1d)).attempt
            _ = assert(unconfigured.isLeft)
            overCap <- submit(manager, resource = Map("cpu" -> 150d)).attempt
            _ = assert(overCap.isLeft)

            tA <- submit(manager, resource = Map("cpu" -> 60d, "adb" -> 1d))
            _ = assertEquals(tA.state, "running")

            tB <- submit(manager, resource = Map("cpu" -> 50d))
            _ = assertEquals(tB.state, "queued")

            tC <- submit(manager, resource = Map("cpu" -> 30d))
            _ = assertEquals(tC.state, "queued")

            tD <- submit(manager, resource = Map.empty)
            _ = assertEquals(tD.state, "running")

            _ <- cfg.update(_.copy(resources = Map("cpu" -> 150d, "adb" -> 1d)))
            _ <- awaitUntil(manager.status(tB.id))(_.state == "running")
            _ <- awaitUntil(manager.status(tC.id))(_.state == "running")

            tE <- submit(manager, resource = Map("adb" -> 1d, "cpu" -> 8d))
            _ = assertEquals(tE.state, "queued")
            tF <- submit(manager, resource = Map("cpu" -> 2d))
            _ = assertEquals(tF.state, "running")
            tG <- submit(manager, resource = Map("cpu" -> 5d))
            _ = assertEquals(tG.state, "queued")

            _ <- manager.cancel(tE.id)
            _ <- awaitUntil(manager.status(tG.id))(_.state == "running")

            active <- manager.list
            _ <- active.filter(_.state == "running").traverse_(t => runner.finish(t.id))
            _ <- awaitUntil(manager.list)(_.isEmpty)
          yield ()
        }
      yield ()
    }
  }
