package groot.log

import cats.effect.{Deferred, IO, Ref, Resource}
import framework.rpcDsl.*
import framework.runtime.{LogConfig, LogLevel}
import fs2.concurrent.Signal
import groot.core.graaljs.{GraalCommandSdk, GraalJsConfig, GraalManager, GraalTestSupport, JavaScript}
import groot.graaljs.GraalJsRoutes
import io.circe.Json
import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import munit.CatsEffectSuite

class LogSuite extends CatsEffectSuite:
  private def captureStdout[A](run: IO[Vector[Json]] => IO[A]): IO[(A, Vector[Json])] =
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
      run(readRecords).flatMap(res => readRecords.map(res -> _))
    }

  test("tools.log.* injects per-task taskId, respects hot-reloaded LogConfig.level, skips AccessLog, and bounds lines to 8 KiB") {
    GraalTestSupport.temporary.use { home =>
      captureStdout { _ =>
        for
          cfgRef <- Ref.of[IO, LogConfig](LogConfig(LogLevel.info))
          commands <- Deferred[IO, GraalCommandSdk]
          ids <- GraalManager.resource(home.resolve("data"), commands.get, Signal.constant(GraalJsConfig())).use { manager =>
            val app = httpApp {
              server { accessLog() }
              GraalJsRoutes.register(manager)
              LogRoutes.register(new LogService(cfgRef.get))
            }
            def runTask(code: String) =
              manager.submit(JavaScript.source(code), "5s", "10s")
                .flatMap(t => manager.result(t.id, wait = true))
            for
              _ <- commands.complete(GraalCommandSdk(app))
              parent <- runTask("""
                await tools.log.trace("dropped trace");
                await tools.log.debug("dropped debug");
                await tools.log.info("你好🙂");
                await tools.log.warn({ step: 2, ok: true });
                await tools.log.error("boom");
                await tools.log.info("x".repeat(12000));
                await tools.log.warn({ big: "y".repeat(12000) });
                const child = await tools.graaljs.submit({ cpu: "1s", timeout: "5s", body: 'await tools.log.info("from-child"); return "child-done";' });
                const childRes = await tools.graaljs.result({ id: child.body.id });
                return { childId: child.body.id, childResult: childRes.body.result };
              """)
              _ = assertEquals(parent.state, "succeeded", parent.error.toString)
              childId = parent.result.flatMap(_.hcursor.get[String]("childId").toOption).get
              _ <- cfgRef.set(LogConfig(LogLevel.trace))
              debugTask <- runTask("""
                await tools.log.trace("trace-visible");
                await tools.log.debug("debug-visible");
              """)
              _ = assertEquals(debugTask.state, "succeeded", debugTask.error.toString)
            yield (parent.id, childId, debugTask.id)
          }
        yield ids
      }.map { case ((parentId, childId, debugId), records) =>
        val accessForLog = records.filter(j =>
          j.hcursor.get[String]("type") == Right("access") &&
            j.hcursor.get[String]("command").toOption.exists(_.startsWith("log."))
        )
        assertEquals(accessForLog, Vector.empty)

        val logRecords = records.filter(_.hcursor.get[String]("type") == Right("log"))
        assert(logRecords.forall(_.noSpaces.getBytes(UTF_8).length <= LogService.maxLineBytes))

        val parentLogs = logRecords.filter(_.hcursor.get[String]("taskId") == Right(parentId))
        assertEquals(parentLogs.flatMap(_.hcursor.get[String]("level").toOption), Vector("info", "warn", "error", "info", "warn"))
        assertEquals(parentLogs(0).hcursor.get[String]("message"), Right("你好🙂"))
        assertEquals(parentLogs(1).hcursor.downField("message").focus, Some(Json.obj("step" -> Json.fromInt(2), "ok" -> Json.True)))
        assertEquals(parentLogs(2).hcursor.get[String]("message"), Right("boom"))
        assertEquals(parentLogs(3).hcursor.get[Boolean]("truncated"), Right(true))
        assertEquals(parentLogs(4).hcursor.get[Boolean]("truncated"), Right(true))

        val childLogs = logRecords.filter(_.hcursor.get[String]("taskId") == Right(childId))
        assertEquals(childLogs.flatMap(_.hcursor.get[String]("message").toOption), Vector("from-child"))

        val debugLogs = logRecords.filter(_.hcursor.get[String]("taskId") == Right(debugId))
        assertEquals(debugLogs.flatMap(_.hcursor.get[String]("message").toOption), Vector("trace-visible", "debug-visible"))
      }
    }
  }
