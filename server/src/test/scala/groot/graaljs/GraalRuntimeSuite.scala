package groot.graaljs

import cats.effect.{Deferred, IO, Resource}
import cats.syntax.all.*
import framework.rpcDsl.*
import fs2.concurrent.{Signal, SignallingRef}
import io.circe.Json
import java.io.{ByteArrayOutputStream, InputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{Callable, CountDownLatch, Executors, TimeUnit}
import munit.CatsEffectSuite
import org.graalvm.polyglot.{Context, Engine, SandboxPolicy, Source}
import scala.concurrent.duration.*
import GraalTestSupport.*

class GraalRuntimeSuite extends CatsEffectSuite:
  private def captureGraalStdout[A](run: IO[Vector[Json]] => IO[A]): IO[(A, Vector[Json])] =
    Resource.make(IO {
      val previous = System.out
      val bytes = new ByteArrayOutputStream
      val stream = new PrintStream(bytes, true, UTF_8)
      System.setOut(stream)
      (previous, bytes, stream)
    }) { (previous, _, stream) => IO { System.setOut(previous); stream.close() } }.use { (_, bytes, _) =>
      val readRecords = IO {
        bytes.toString(UTF_8).linesIterator
          .flatMap(line => io.circe.parser.parse(line).toOption)
          .toVector
      }
      run(readRecords.map(_.filter(_.hcursor.get[String]("type") == Right("graaljs"))))
        .flatMap(res => readRecords.map(res -> _))
    }

  test("orthogonal isolate limit (engineBytes + maxConcurrent * taskBytes) supports sixteen independent 4 MiB contexts sharing one engine") {
    IO.blocking {
      val cfg = GraalJsConfig()
      assertEquals(cfg.isolateBytes, 128L * 1024 * 1024)
      val output = new ByteArrayOutputStream()
      val engine = Engine.newBuilder("js")
        .sandbox(SandboxPolicy.ISOLATED).spawnIsolate(true)
        .out(output).err(output).option("engine.MaxIsolateMemory", s"${cfg.isolateBytes}B").build()
      try
        val contexts = (1 to 16).map { _ =>
          Context.newBuilder("js").engine(engine).sandbox(SandboxPolicy.ISOLATED)
            .in(InputStream.nullInputStream()).out(output).err(output)
            .option("sandbox.MaxHeapMemory", "4MB").option("sandbox.MaxCPUTime", "5s").build()
        }
        try
          contexts.zipWithIndex.foreach { (context, index) =>
            assert(context.getEngine eq engine)
            assertEquals(context.eval("js", "typeof marker").asString(), "undefined")
            assertEquals(context.eval("js", s"globalThis.marker = $index; marker").asInt(), index)
          }
          val pool = Executors.newFixedThreadPool(16)
          try
            val ready = new CountDownLatch(16)
            val go = new CountDownLatch(1)
            val futures = contexts.map { context => pool.submit(new Callable[Int]:
              def call(): Int =
                ready.countDown()
                go.await()
                context.eval("js", "for(let i=0;i<10000;i++) Math.sqrt(i); marker").asInt()
            ) }
            assert(ready.await(5, TimeUnit.SECONDS))
            go.countDown()
            assertEquals(futures.map(_.get(10, TimeUnit.SECONDS)).toList, (0 to 15).toList)
          finally pool.shutdownNow()
        finally contexts.foreach(_.close(true))
      finally engine.close(true)
    }
  }

  test("real isolate disables built-in console/print, emits awaited tools.log.* JSON records with taskId, and enforces CPU, wall, heap and result limits") {
    temporary.use { home =>
      captureGraalStdout { readLogs =>
        val app = httpApp {
          server { accessLog() }
          LogRoutes.register(IO.pure(framework.runtime.LogLevel.info))
        }
        GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk(app)), Signal.constant(GraalJsConfig())).use { manager =>
          def run(code: String, cpu: String = "5s", timeout: String = "10s") =
            manager.submit(JavaScript.source(code), cpu, timeout)
              .flatMap(task => manager.result(task.id, wait = true))
          for
            success <- run("""
              if (typeof console !== "undefined") throw new Error("console must be disabled");
              if (typeof print !== "undefined") throw new Error("print must be disabled");
              await tools.log.debug("filtered debug");
              await tools.log.info("你好🙂");
              await tools.log.warn({ step: 2, ok: true });
              await tools.log.error("boom-detail");
              await tools.log.info("x".repeat(12000));
              return { answer: 42, ok: true };
            """)
            _ = assertEquals(success.state, "succeeded", success.error.toString)
            _ = assert(success.cpuTimeMs.exists(_ > 0d))
            _ = assert(success.runTimeMs.exists(_ > 0d))
            _ = assert(success.hasResult)
            _ = assertEquals(success.result, Some(Json.obj("answer" -> Json.fromInt(42), "ok" -> Json.True)))
            consoleErr <- run("console.log('should fail');")
            _ = assertEquals(consoleErr.state, "failed")
            _ = assertEquals(consoleErr.error.map(_.code), Some("script_error"))
            nullRes <- run("return null;")
            _ = assert(nullRes.hasResult)
            _ = assertEquals(nullRes.result, Some(Json.Null))
            undefRes <- run("const x = 1;")
            _ = assert(!undefRes.hasResult)
            _ = assertEquals(undefRes.result, None)
            badReturn <- run("return () => 1;")
            _ = assertEquals(badReturn.state, "failed")
            _ = assertEquals(badReturn.error.map(_.code), Some("script_error"))
            oversizedReturn <- run("return 'x'.repeat(1050000);")
            _ = assertEquals(oversizedReturn.error.map(_.code), Some("result_limit"))
            cpu <- run("while(true) {}", "100ms")
            _ = assertEquals(cpu.error.map(_.code), Some("cpu_limit"), cpu.toString)
            _ = assert(cpu.cpuTimeMs.exists(_ >= 50d), cpu.toString)
            wall <- run("while(true) {}", "30s", "100ms")
            _ = assertEquals(wall.error.map(_.code), Some("timeout"), wall.toString)
            syntax <- run("const = ;")
            _ = assertEquals(syntax.error.map(_.code), Some("syntax_error"))
            _ = assert(syntax.error.exists(_.message.contains("inline.graal.js")))
            scriptError <- run("throw new Error('expected script failure');")
            _ = assertEquals(scriptError.error.map(_.code), Some("script_error"))
            host <- run("Java.type('java.lang.System').exit(0)")
            _ = assertEquals(host.state, "failed")
            long <- manager.submit(JavaScript.source("await tools.log.info('ready'); while(true) {}"), "30s", "30s")
            _ <- awaitUntil(readLogs)(_.exists(j => j.hcursor.get[String]("taskId") == Right(long.id) && j.hcursor.get[String]("message") == Right("ready")))
            _ <- manager.cancel(long.id)
            cancelled <- awaitUntil(manager.status(long.id))(_.terminal)
            _ = assertEquals(cancelled.state, "cancelled")
            memory <- run("globalThis.leak = new Array(1000000).fill('retained'); while(true) {}")
            _ = assertEquals(memory.error.map(_.code), Some("memory_limit"), memory.toString)
            finalTask <- run("return 'still usable';")
            _ = assertEquals(finalTask.state, "succeeded", finalTask.error.toString)
            _ = assertEquals(finalTask.result, Some(Json.fromString("still usable")))
            active <- manager.list
            _ = assertEquals(active, Nil)
          yield success.id
        }
      }.map { (successId, allRecords) =>
        val accessLogs = allRecords.filter(_.hcursor.get[String]("type") == Right("access"))
        assertEquals(accessLogs, Vector.empty, s"log.* commands must skip AccessLog: $accessLogs")
        val logs = allRecords.filter(_.hcursor.get[String]("type") == Right("graaljs"))
        val outForSuccess = logs.filter(j => j.hcursor.get[String]("taskId") == Right(successId) && j.hcursor.get[String]("event") == Right("log"))
        assertEquals(outForSuccess.flatMap(_.hcursor.get[String]("level").toOption), Vector("info", "warn", "error", "info"))
        assertEquals(outForSuccess(0).hcursor.get[String]("message"), Right("你好🙂"))
        assertEquals(outForSuccess(1).hcursor.downField("message").focus, Some(Json.obj("step" -> Json.fromInt(2), "ok" -> Json.True)))
        assertEquals(outForSuccess(2).hcursor.get[String]("message"), Right("boom-detail"))
        assertEquals(outForSuccess(3).hcursor.get[Boolean]("truncated"), Right(true))
        assert(logs.forall(_.noSpaces.getBytes(UTF_8).length <= 8192))
      }
    }.timeout(45.seconds)
  }

  test("shutdown closes an actively executing context before releasing the database and engine") {
    temporary.use { home =>
      val data = home.resolve("data")
      for
        ready <- Deferred[IO, Unit]
        app = httpApp {
          command[Unit]("ready") { handle { ready.complete(()).void } }
        }
        id <- GraalManager.resource(data, IO.pure(GraalCommandSdk(app)), Signal.constant(GraalJsConfig())).use { manager =>
          for
            task <- manager.submit(JavaScript.source("await tools.ready(); while(true) {}"), "30s", "30s")
            _ <- ready.get.timeout(5.seconds)
          yield task.id
        }
        _ <- GraalStore.resource(data).use { store =>
          store.get(id).map { task =>
            assertEquals(task.state, "interrupted")
            assert(task.cpuTimeMs.exists(_ > 0d))
          }
        }
      yield ()
    }.timeout(10.seconds)
  }

  test("submit accepts native synchronous and Promise Sources and reuses them across isolated Contexts") {
    temporary.use { home => GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk.empty), Signal.constant(GraalJsConfig())).use { manager =>
      val source = Source.newBuilder("js",
        "globalThis.count = (globalThis.count || 0) + 1; [globalThis.count, 42];", "native.js").cached(true).buildLiteral()
      (1 to 3).toList.parTraverse_ { _ =>
        for
          task <- manager.submit(source, "1s", "30s")
          res <- manager.result(task.id)
        yield
          assertEquals(res.state, "succeeded", res.error.toString)
          assertEquals(res.result, Some(Json.arr(Json.fromInt(1), Json.fromInt(42))))
      } *> manager.submit(Source.newBuilder("js", "Promise.resolve('settled')", "promise.js").buildLiteral(), "1s", "30s")
        .flatMap(task => manager.result(task.id).map { res =>
          assertEquals(res.state, "succeeded", res.error.toString)
          assertEquals(res.result, Some(Json.fromString("settled")))
        })
    } }
  }

  test("hot-reloading engineBytes, maxConcurrent and taskBytes rotates isolate without interrupting in-flight scripts") {
    temporary.use { home =>
      for
        entered <- Deferred[IO, Unit]
        release <- Deferred[IO, Unit]
        app = httpApp {
          command[String]("hold") { handle { entered.complete(()) *> release.get.as("released") } }
        }
        sig <- SignallingRef.of[IO, GraalJsConfig](GraalJsConfig(engineBytes = 64L * 1024 * 1024, maxConcurrent = 1, taskBytes = 4L * 1024 * 1024))
        _ <- GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk(app)), sig).use { manager =>
          for
            first <- manager.submit(JavaScript.source("return (await tools.hold()).body;"), "5s", "15s")
            _ <- entered.get.timeout(5.seconds)
            second <- manager.submit(JavaScript.source("return 'after-swap';"), "5s", "15s")
            queued <- manager.status(second.id)
            _ = assertEquals(queued.state, "queued")
            _ <- sig.set(GraalJsConfig(engineBytes = 64L * 1024 * 1024, maxConcurrent = 2, taskBytes = 8L * 1024 * 1024))
            third <- manager.submit(JavaScript.source("return 'new-isolate';"), "5s", "15s")
            _ = assertEquals(third.memoryLimitBytes, 8L * 1024 * 1024)
            doneSecond <- manager.result(second.id)
            _ = assertEquals(doneSecond.state, "succeeded", doneSecond.error.toString)
            _ = assertEquals(doneSecond.result, Some(Json.fromString("after-swap")))
            doneThird <- manager.result(third.id)
            _ = assertEquals(doneThird.state, "succeeded", doneThird.error.toString)
            _ = assertEquals(doneThird.result, Some(Json.fromString("new-isolate")))
            stillRunning <- manager.status(first.id)
            _ = assertEquals(stillRunning.state, "running")
            _ <- release.complete(())
            doneFirst <- manager.result(first.id)
            _ = assertEquals(doneFirst.state, "succeeded", doneFirst.error.toString)
            _ = assertEquals(doneFirst.result, Some(Json.fromString("released")))
          yield ()
        }
      yield ()
    }.timeout(20.seconds)
  }
