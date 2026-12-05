package groot.graaljs

import cats.effect.IO
import cats.syntax.all.*
import fs2.concurrent.Signal
import munit.CatsEffectSuite
import java.io.{ByteArrayOutputStream, InputStream}
import org.graalvm.polyglot.{Context, Engine, SandboxPolicy, Source}
import java.util.concurrent.{Callable, CountDownLatch, Executors, TimeUnit}
import scala.concurrent.duration.*
import GraalTestSupport.*

class GraalRuntimeSuite extends CatsEffectSuite:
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

  test("real isolate logs and CPU metrics, CPU and wall limits, cancellation, errors and heap limits leave the shared engine usable") {
    temporary.use { home => GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk.empty), Signal.constant(GraalJsConfig())).use { manager =>
      def run(code: String, cpu: String = "5s", timeout: String = "10s") =
        manager.submit(JavaScript.source(code), cpu, timeout)
          .flatMap(task => awaitUntil(manager.status(task.id))(_.terminal))
      for
        success <- run("console.log('你好🙂');\nconsole.error('stderr'); print('print');")
        _ = assertEquals(success.state, "succeeded", success.error.toString)
        _ = assert(success.cpuTimeMs.exists(_ > 0d))
        _ = assert(success.runTimeMs.exists(_ > 0d))
        log <- manager.logs(success.id)
        _ = assert(log.contains("你好🙂\nstderr\nprint\n"), log.toString)
        _ = assert(log.contains("state=succeeded cpu="))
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
        long <- manager.submit(JavaScript.source("console.log('ready'); while(true) {}"), "30s", "30s")
        _ <- awaitUntil(manager.logs(long.id))(_.contains("ready"))
        _ <- manager.cancel(long.id)
        cancelled <- awaitUntil(manager.status(long.id))(_.terminal)
        _ = assertEquals(cancelled.state, "cancelled")
        memory <- run("globalThis.leak = new Array(1000000).fill('retained'); while(true) {}")
        _ = assertEquals(memory.error.map(_.code), Some("memory_limit"), memory.toString)
        output <- run("const line = 'x'.repeat(8192); for(let i=0;i<1100;i++) console.log(line);")
        _ = assertEquals(output.error.map(_.code), Some("output_limit"), output.toString)
        outputSize <- IO.blocking(java.nio.file.Files.size(java.nio.file.Path.of(output.logPath)))
        _ = assert(outputSize <= GraalJsConfig().maxLogBytes + 8192)
        finalTask <- run("console.log('still usable')")
        _ = assertEquals(finalTask.state, "succeeded", finalTask.error.toString)
        active <- manager.list
      yield assertEquals(active, Nil)
    } }.timeout(45.seconds)
  }

  test("shutdown closes an actively executing context before releasing the database and engine") {
    temporary.use { home =>
      val data = home.resolve("data")
      for
        id <- GraalManager.resource(data, IO.pure(GraalCommandSdk.empty), Signal.constant(GraalJsConfig())).use { manager =>
          for
            task <- manager.submit(JavaScript.source("console.log('ready'); while(true) {}"), "30s", "30s")
            _ <- awaitUntil(manager.logs(task.id))(_.contains("ready"))
          yield task.id
        }
        _ <- GraalStore.resource(data).use { store =>
          for
            task <- store.get(id)
            log <- store.logs(id)
          yield
            assertEquals(task.state, "interrupted")
            assert(task.cpuTimeMs.exists(_ > 0d))
            assert(log.contains("state=interrupted"))
        }
      yield ()
    }.timeout(10.seconds)
  }

  test("submit accepts native synchronous and Promise Sources and reuses them across isolated Contexts") {
    temporary.use { home => GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk.empty), Signal.constant(GraalJsConfig())).use { manager =>
      val source = Source.newBuilder("js",
        "globalThis.count = (globalThis.count || 0) + 1; console.log('count', globalThis.count); 42;", "native.js").cached(true).buildLiteral()
      (1 to 3).toList.parTraverse_ { _ =>
        for
          task <- manager.submit(source, "1s", "30s")
          result <- manager.await(task.id)
          log <- manager.logs(task.id)
        yield
          assertEquals(result.state, "succeeded", result.error.toString)
          assert(log.contains("count 1"), log.toString)
      } *> manager.submit(Source.newBuilder("js", "Promise.resolve().then(() => console.log('settled'))", "promise.js").buildLiteral(), "1s", "30s")
        .flatMap(task => manager.await(task.id).flatMap { result =>
          assertEquals(result.state, "succeeded", result.error.toString)
          manager.logs(task.id).map(log => assert(log.contains("settled"), log.toString))
        })
    } }
  }

  test("hot-reloading engineBytes, maxConcurrent and taskBytes rotates isolate without interrupting in-flight scripts") {
    import cats.effect.Deferred
    import fs2.concurrent.SignallingRef
    import framework.rpcDsl.*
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
            first <- manager.submit(JavaScript.source("console.log(await tools.hold());"), "5s", "15s")
            _ <- entered.get.timeout(5.seconds)
            second <- manager.submit(JavaScript.source("console.log('after-swap');"), "5s", "15s")
            queued <- manager.status(second.id)
            _ = assertEquals(queued.state, "queued")
            // Hot-reload maxConcurrent to 2 and taskBytes to 8 MiB (isolateBytes changes from 68 MiB -> 80 MiB)
            _ <- sig.set(GraalJsConfig(engineBytes = 64L * 1024 * 1024, maxConcurrent = 2, taskBytes = 8L * 1024 * 1024))
            // Trigger dispatch via third task; both second and third run on the new isolate while first stays alive on old isolate
            third <- manager.submit(JavaScript.source("console.log('new-isolate');"), "5s", "15s")
            _ = assertEquals(third.memoryLimitBytes, 8L * 1024 * 1024)
            doneSecond <- awaitUntil(manager.status(second.id))(_.terminal)
            _ = assertEquals(doneSecond.state, "succeeded", doneSecond.error.toString)
            doneThird <- awaitUntil(manager.status(third.id))(_.terminal)
            _ = assertEquals(doneThird.state, "succeeded", doneThird.error.toString)
            stillRunning <- manager.status(first.id)
            _ = assertEquals(stillRunning.state, "running")
            _ <- release.complete(())
            doneFirst <- awaitUntil(manager.status(first.id))(_.terminal)
            _ = assertEquals(doneFirst.state, "succeeded", doneFirst.error.toString)
          yield ()
        }
      yield ()
    }.timeout(20.seconds)
  }
