package groot.graaljs

import groot.graaljs.{GraalJsModule}

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import framework.rpcDsl.*
import fs2.concurrent.Signal
import io.circe.Json
import munit.CatsEffectSuite
import scala.concurrent.duration.*
import GraalTestSupport.*

object GraalSdkSuite:
  case class Payload(text: String, values: List[Int]) derives JsonModel

class GraalSdkSuite extends CatsEffectSuite:
  import GraalSdkSuite.*

  private val defaultCfg: Signal[IO, GraalJsConfig] = Signal.constant(GraalJsConfig())

  private def run(manager: GraalManager, source: String, cpu: String = "5s", timeout: String = "10s", context: Map[String, String] = Map.empty): IO[GraalTaskResult] =
    for
      submitted <- manager.submit(JavaScript.source(source), cpu, timeout, context)
      res <- manager.result(submitted.id, wait = true)
    yield res

  test("the read-only command tree supports native Promises, nested/hyphenated names, typed inputs, all response kinds and API errors") {
    temporary.use { home =>
      for
        calls <- Ref.of[IO, Int](0)
        app = httpApp {
          middleware { next => calls.update(_ + 1) *> next }
          command[PlainText]("health") { handle { IO.pure(PlainText("ok")) } }
          command[PlainText]("sample") { handle { IO.pure(PlainText("also a namespace")) } }
          commands("sample") {
            val scale = param[Int]("scale", "Scale") { default(2); minimum(1) }
            commands("deep") {
              command[PlainText]("echo-text") {
                val words = param[List[String]]("words", "Words")
                val text = body.text("Text")
                handle { IO.pure(PlainText(s"${scale.value}:${words.value.mkString("|")}:${text.value}")) }
              }
            }
            command[Payload]("json") {
              val payload = body[Payload]("Payload")
              handle { IO.pure(payload.value.copy(values = payload.value.values.map(_ * scale.value))) }
            }
            command[Unit]("empty") { handle { IO.unit } }
            command[PlainText]("name") { handle { IO.pure(PlainText("name")) } }
            command[PlainText]("length") { handle { IO.pure(PlainText("length")) } }
            command[PlainText]("prototype") { handle { IO.pure(PlainText("prototype")) } }
            command[Shell]("shell") { handle { IO.pure(Shell("echo sdk-does-not-execute-shell")) } }
            command[SSE[PlainText]]("events") { handle { IO.pure(SSE(fs2.Stream.emits(List(PlainText("one"), PlainText("two"))))) } }
            command[PlainText]("denied") {
              val denied = response.text(409) { description("Conflict") }
              handle { denied.raise("conflict") }
            }
          }
        }
        _ <- GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk(app)), defaultCfg).use { manager =>
          run(manager, """
            if (typeof search !== "undefined" || typeof Java !== "undefined" || typeof fetch !== "undefined") throw Error("unexpected SDK");
            const originalTools = tools, health = tools.health;
            for (const mutate of [() => { tools.health = null; }, () => { delete tools.health; },
                 () => { tools.extra = 42; }, () => { globalThis.tools = {}; },
                 () => { Object.defineProperty(tools, "health", {value: null}); }]) {
              try { mutate(); } catch (_) {}
            }
            if (tools !== originalTools || tools.health !== health || tools.extra !== undefined) throw Error("mutable tree");
            if (!Object.keys(tools).includes("sample") || tools.getClass !== undefined) throw Error("invalid namespace");
            const promise = tools.health(undefined);
            if (!(promise instanceof Promise) || (await promise).body !== "ok") throw Error("expected native Promise");
            const rootPair = `${(await tools.health()).body} ${(await tools.sample()).body}`;
            const reserved = `${(await tools.sample.name()).body} ${(await tools.sample.length()).body} ${(await tools.sample.prototype()).body}`;
            const echoed = (await tools.sample.deep["echo-text"]({words: ["a&b", "中文/🙂"], body: "raw\ntext"})).body;
            const result = await tools.sample.json({scale: 3, body: {text: "你好", values: [2, 4]}});
            if (result.status !== 200 || result.headers["content-type"] !== "application/json" || result.body.text !== "你好" || result.body.values.join(',') !== "6,12") throw Error("invalid JSON response");
            const emptyIsNull = (await tools.sample.empty()).body === null;
            const shellText = (await tools.sample.shell()).body;
            const eventsText = (await tools.sample.events()).body;
            const apiErrors = [];
            for (const invoke of [() => tools.sample.denied(), () => tools.sample.json({body: {text: "missing values"}}),
                 () => tools.sample.json({scale: 0, body: {text: "x", values: []}})]) {
              try { await invoke(); throw Error("expected rejection"); }
              catch (error) { if (!(error instanceof Error) || error.name !== "ApiError") throw error; apiErrors.push(`${error.operationId} ${error.response.status}`); }
            }
            const cyclic = {}; cyclic.self = cyclic;
            for (const input of [{scale: "3"}, {typo: 1}, {query: {scale: 3}}, {unknown: true}, null, cyclic, 1n, () => {}]) {
              const rejected = tools.sample.empty(input);
              if (!(rejected instanceof Promise)) throw Error("validation did not return a Promise");
              try { await rejected; throw Error("accepted invalid input"); }
              catch (error) { if (!(error instanceof Error) || error.message === "accepted invalid input") throw error; }
            }
            return { rootPair, reserved, echoed, jsonBody: result.body, emptyIsNull, shellText, eventsText, apiErrors };
          """).flatMap { res =>
            IO {
              assertEquals(res.state, "succeeded", res.error.toString)
              val c = res.result.get.hcursor
              assertEquals(c.get[String]("rootPair"), Right("ok also a namespace"))
              assertEquals(c.get[String]("reserved"), Right("name length prototype"))
              assertEquals(c.get[String]("echoed"), Right("2:a&b|中文/🙂:raw\ntext"))
              assertEquals(c.downField("jsonBody").focus, Some(Json.obj("text" -> Json.fromString("你好"), "values" -> Json.arr(Json.fromInt(6), Json.fromInt(12)))))
              assertEquals(c.get[Boolean]("emptyIsNull"), Right(true))
              assertEquals(c.get[String]("shellText"), Right("echo sdk-does-not-execute-shell"))
              assert(c.get[String]("eventsText").toOption.exists(s => s.contains("data: one") && s.contains("data: two")))
              assertEquals(c.get[List[String]]("apiErrors"), Right(List("sample.denied 409", "sample.json 400", "sample.json 400")))
            } *> calls.get.map(count => assert(count >= 8))
          }
        }
      yield ()
    }
  }

  test("exposure removes unavailable commands and namespaces while retaining callable namespace children") {
    temporary.use { home =>
      val app = httpApp {
        commands("external") {
          exposeOn(cli, codemode)
          command[Int]("read") { handle { IO.pure(1) } }
        }
        command[Int]("mixed") { exposeOn(cli); handle { IO.pure(2) } }
        commands("mixed") {
          command[Int]("read") { exposeOn(framework.Client.graaljs); handle { IO.pure(3) } }
          command[Int]("hidden") { exposeOn(codemode); handle { IO.pure(4) } }
        }
        command[Int]("shared") { handle { IO.pure(5) } }
      }
      GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk(app)), defaultCfg).use { manager =>
        run(manager, """
          if (tools.external !== undefined || tools.mixed.hidden !== undefined) throw Error("leaked command");
          if (typeof tools.mixed === "function") throw Error("leaked callable namespace");
          if (Object.keys(tools).sort().join(",") !== "mixed,shared") throw Error("leaked namespace");
          return [(await tools.mixed.read()).body, (await tools.shared()).body];
        """).map { res =>
          assertEquals(res.state, "succeeded", res.error.toString)
          assertEquals(res.result, Some(Json.arr(Json.fromInt(3), Json.fromInt(5))))
        }
      }
    }
  }

  test("body-only commands accept JSON values and text directly, distinguishing omitted input from null") {
    temporary.use { home =>
      val app = httpApp {
        command[io.circe.Json]("json") {
          val input = body[io.circe.Json]("JSON") { default(io.circe.Json.fromString("omitted")) }
          handle { IO.pure(input.value) }
        }
        command[String]("text") {
          val input = body.text("Text")
          handle { IO.pure(input.value) }
        }
        command[String]("namedBody") {
          val input = param[String]("body", "A parameter named body without a request body")
          handle { IO.pure(input.value) }
        }
      }
      GraalManager.resource(home.resolve("tasks"), IO.pure(GraalCommandSdk(app)), defaultCfg).use { manager =>
        run(manager, """
          for (const input of [{url:"https://example.com", body:"payload", query:{x:1}}, [], [1,"x"], null, false, 0, ""]) {
            const result = await tools.json(input);
            if (JSON.stringify(result.body) !== JSON.stringify(input)) throw Error("JSON body changed");
          }
          for (const promise of [tools.json(), tools.json(undefined)]) {
            if ((await promise).body !== "omitted") throw Error("missing body default");
          }
          for (const text of ["", "中文🙂\r\nraw text"]) {
            if ((await tools.text(text)).body !== text) throw Error("text changed");
          }
          for (const invoke of [() => tools.text(), () => tools.text({body:"wrapped"})]) {
            try { await invoke(); throw Error("expected rejection"); }
            catch (e) { if (e.message === "expected rejection") throw e; }
          }
          if ((await tools.namedBody({body:"parameter"})).body !== "parameter") throw Error("parameter consumed as body");
        """).map { res => assertEquals(res.state, "succeeded", res.error.toString) }
      }
    }
  }

  test("schedule new uses flat name plus body while config write accepts the config directly") {
    temporary.use { home =>
      Deferred[IO, GraalCommandSdk].flatMap { commands => GraalManager.resource(home.resolve("tasks"), commands.get, defaultCfg).use { manager =>
        groot.schedule.Scheduler.resource(manager, home.resolve("schedule"), startLoop = false).use { scheduler =>
          val app = httpApp { groot.schedule.ScheduleModule.routes(scheduler) }
          commands.complete(GraalCommandSdk(app)) *>
          run(manager, """
            const body = {every:"5m", script:"/scripts/hello.js", enabled:false};
            const created = await tools.schedule.new({name:"example", body});
            if (created.body.every !== "5m") throw Error("wrong creation result");
            if (created.body.script !== body.script || "source" in created.body) throw Error("wrong script contract");
            const config = (await tools.schedule.config.read()).body;
            if (config.jobs.example.enabled !== false) throw Error("job missing");
            config.jobs.example.every = "10m";
            await tools.schedule.config.write(config);
            const jobs = (await tools.schedule.list()).body;
            if (jobs.length !== 1 || jobs[0].name !== "example" || jobs[0].every !== "10m") throw Error("config not written");
            await tools.schedule.delete({name:"example"});
          """).map { res => assertEquals(res.state, "succeeded", res.error.toString) }
        }
      } }
    }
  }

  test("SQLite environments, parameterized execute and transactional batch are available through the GraalJS command SDK") {
    temporary.use { home =>
      groot.sqlite.SqliteService.resource(home.resolve("sqlite")).use { sqlite =>
        val app = httpApp { groot.sqlite.SqliteModule.routes(sqlite) }
        GraalManager.resource(home.resolve("tasks"), IO.pure(GraalCommandSdk(app)), defaultCfg).use { manager =>
          run(manager, """
            const env = await tools.sqlite.env.add({name: "from-js"});
            await tools.sqlite.execute({
              env: "from-js",
              sql: "CREATE TABLE values_table(id INTEGER PRIMARY KEY, value TEXT)"
            });
            const ins = (await tools.sqlite.execute({
              env: "from-js",
              sql: "INSERT INTO values_table VALUES (?, ?)",
              params: [1, "hello"]
            })).body;
            if (ins.changes !== 1) throw Error("missing write count");

            const batched = (await tools.sqlite.batch({
              env: "from-js",
              sql: "INSERT INTO values_table VALUES (?, ?)",
              params: [[2, "world"], [3, "中文🙂"]]
            })).body;
            if (batched.changes !== 2) throw Error("missing batch count");

            const queried = (await tools.sqlite.execute({
              env: "from-js",
              sql: "SELECT value, 9223372036854775807 AS large FROM values_table WHERE id = ?",
              params: [1]
            })).body;
            const row = queried.rows[0];
            if (row.value !== "hello" || row.large !== "9223372036854775807") throw Error("invalid SQL values");

            try {
              await tools.sqlite.batch({
                env: "from-js",
                sql: "INSERT INTO values_table VALUES (?, ?)",
                params: [[4, "rolled-back"], [1, "duplicate"]]
              });
              throw Error("expected constraint failure");
            } catch (error) {
              if (error.name !== "ApiError" || error.response.status !== 409) throw error;
            }

            const countRes = (await tools.sqlite.execute({
              env: "from-js",
              sql: "SELECT COUNT(*) AS cnt FROM values_table"
            })).body;
            if (countRes.rows[0].cnt !== 3) throw Error("batch rollback failed");

            await tools.sqlite.env.delete({name: "from-js"});
            await tools.sqlite.env.import({name: "imported", path: env.body.path});
            const entries = (await tools.sqlite.env.list()).body;
            if (entries.length !== 1 || entries[0].name !== "imported" || entries[0].managed) throw Error("invalid environments");
            return [row.value, row.large];
          """).map { res =>
            assertEquals(res.state, "succeeded", res.error.toString)
            assertEquals(res.result, Some(Json.arr(Json.fromString("hello"), Json.fromString("9223372036854775807"))))
          }
        }
      }
    }
  }

  test("Promise.all starts independent command IO concurrently and resumes on the guest thread") {
    temporary.use { home =>
      for
        gate <- Deferred[IO, Unit]
        arrivals <- Ref.of[IO, Int](0)
        app = httpApp {
          command[Int]("arrive") {
            handle { arrivals.updateAndGet(_ + 1).flatMap { count =>
              (if count == 2 then gate.complete(()).void else IO.unit) *> gate.get *> IO.sleep(150.millis).as(count)
            } }
          }
        }
        _ <- GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk(app)), defaultCfg).use { manager =>
          run(manager, "const results = await Promise.all([tools.arrive(), tools.arrive()]); return results.map(r => r.body).sort().join(',');")
            .map { res => assertEquals(res.state, "succeeded", res.error.toString); assertEquals(res.result, Some(Json.fromString("1,2"))) }
        }
      yield ()
    }
  }

  test("cancellation retains the task reservation until in-flight command finalizers finish") {
    temporary.use { home =>
      for
        started <- Deferred[IO, Unit]
        finalizing <- Deferred[IO, Unit]
        release <- Deferred[IO, Unit]
        app = httpApp {
          command[Unit]("wait") {
            handle { (started.complete(()) *> IO.never[Unit]).onCancel(finalizing.complete(()) *> release.get) }
          }
        }
        oneCfg = Signal.constant[IO, GraalJsConfig](GraalJsConfig(maxConcurrent = 1))
        _ <- GraalManager.managed(home.resolve("data"), GraalRunner.resource(IO.pure(GraalCommandSdk(app)), oneCfg.get), oneCfg).use { manager =>
          (for
            first <- manager.submit(JavaScript.source("await tools.wait();"), "5s", "10s")
            _ <- started.get.timeout(5.seconds)
            second <- manager.submit(JavaScript.source("return 'next';"), "5s", "10s")
            _ <- manager.cancel(first.id)
            _ <- finalizing.get.timeout(5.seconds)
            waiting <- manager.status(second.id)
            _ = assertEquals(waiting.state, "queued")
            current <- manager.status(first.id)
            _ = assertEquals(current.state, "cancelling")
            _ <- release.complete(())
            cancelled <- awaitUntil(manager.status(first.id))(_.terminal)
            _ = assertEquals(cancelled.state, "cancelled")
            finished <- manager.result(second.id)
          yield
            assertEquals(finished.state, "succeeded")
            assertEquals(finished.result, Some(Json.fromString("next")))
          ).guarantee(release.complete(()).void)
        }
      yield ()
    }
  }

  test("wall timeout cancels awaited IO, CPU limits survive await, and rejected async scripts fail") {
    temporary.use { home =>
      for
        cancelled <- Deferred[IO, Unit]
        app = httpApp {
          command[Unit]("wait") { handle { IO.never[Unit].onCancel(cancelled.complete(()).void) } }
          command[PlainText]("health") { handle { IO.pure(PlainText("ok")) } }
        }
        _ <- GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk(app)), defaultCfg).use { manager =>
          for
            timed <- run(manager, "await tools.wait();", timeout = "500ms")
            _ = assertEquals(timed.error.map(_.code), Some("timeout"), timed.toString)
            _ <- cancelled.get.timeout(5.seconds)
            cpu <- run(manager, "await tools.health(); while(true) {}", cpu = "100ms")
            _ = assertEquals(cpu.error.map(_.code), Some("cpu_limit"), cpu.toString)
            failed <- run(manager, "await tools.health(); throw new Error('async failure');")
            _ = assertEquals(failed.error.map(_.code), Some("script_error"), failed.toString)
            _ = assert(failed.error.exists(_.message.contains("async failure")), failed.toString)
            unresolved <- run(manager, "await new Promise(() => {});", timeout = "100ms")
          yield assertEquals(unresolved.error.map(_.code), Some("timeout"), unresolved.toString)
        }
      yield ()
    }
  }

  test("multi-MiB SDK inputs and responses, >64 concurrent calls, and unawaited IO cancellation succeed") {
    temporary.use { home =>
      for
        active <- Ref.of[IO, Int](0)
        largeLen = 1200000
        app = httpApp {
          command[PlainText]("large") {
            val text = body.text("Large input")
            handle { IO.pure(PlainText(s"${text.value.length}:${"y" * largeLen}")) }
          }
          command[Int]("echoIdx") {
            val n = param[Int]("n", "index")
            handle { IO.sleep(10.millis).as(n.value) }
          }
          command[Unit]("wait") { handle { active.update(_ + 1).bracket(_ => IO.never[Unit])(_ => active.update(_ - 1)) } }
        }
        largeTaskCfg = Signal.constant[IO, GraalJsConfig](GraalJsConfig(taskBytes = 16L * 1024 * 1024))
        _ <- GraalManager.resource(home.resolve("data"), IO.pure(GraalCommandSdk(app)), largeTaskCfg).use { manager =>
          for
            bounded <- run(manager, s"""
              const echoed = (await tools.large("x".repeat($largeLen))).body;
              if (!echoed.startsWith("${largeLen}:") || echoed.length !== ${largeLen + largeLen.toString.length + 1}) {
                throw Error("unexpected large payload length: " + echoed.length);
              }
              const fanout = await Promise.all(Array.from({length: 100}, (_, i) => tools.echoIdx({n: i})));
              if (fanout.length !== 100 || fanout[99].body !== 99) throw Error("fanout failed");
              const dangling = Array.from({length: 80}, () => tools.wait());
              if (dangling.length !== 80) throw Error("unexpected");
              return "fanout100 ok";
            """)
            _ = assertEquals(bounded.state, "succeeded", bounded.error.toString)
            _ = assertEquals(bounded.result, Some(Json.fromString("fanout100 ok")))
            count <- active.get
          yield assertEquals(count, 0)
        }
      yield ()
    }
  }

  test("the complete live registry includes GraalJS itself and retrieves nested task results via graaljs.result") {
    temporary.use { home =>
      for
        commands <- Deferred[IO, GraalCommandSdk]
        _ <- GraalManager.resource(home.resolve("data"), commands.get, defaultCfg).use { manager =>
          val app = httpApp {
            GraalJsModule.routes(manager)
            command[PlainText]("health") { handle { IO.pure(PlainText("ok")) } }
          }
          commands.complete(GraalCommandSdk(app)) *> run(manager, """
            if (tools.graaljs.notifyOnFinish !== undefined || tools.graaljs.logs !== undefined || tools.graaljs.logsFollow !== undefined) {
              throw Error("legacy commands must not exist");
            }
            const child = await tools.graaljs.submit({cpu: "1s", timeout: "5s", body: 'return (await tools.health()).body;'});
            const childRes = await tools.graaljs.result({id: child.body.id});
            if (childRes.body.state !== "succeeded" || childRes.body.result !== "ok") throw Error(JSON.stringify(childRes));
            return { childId: child.body.id, childResult: childRes.body.result };
          """).map { res =>
            assertEquals(res.state, "succeeded", res.error.toString)
            assertEquals(res.result.flatMap(_.hcursor.get[String]("childResult").toOption), Some("ok"))
          }
        }
      yield ()
    }
  }

  test("graaljs.submit context implicitly supplies and hides sessionId/cwd, while omitting context keeps them explicit") {
    temporary.use { home =>
      for
        commands <- Deferred[IO, GraalCommandSdk]
        _ <- GraalManager.resource(home.resolve("data"), commands.get, defaultCfg).use { manager =>
          val app = httpApp {
            GraalJsModule.routes(manager)
            command[PlainText]("echoCtx") {
              val sessionId = param[String]("sessionId", "Session")
              val cwd = param[Option[String]]("cwd", "Cwd")
              val bodyText = body[Payload]("Payload")
              handle { IO.pure(PlainText(s"${sessionId.value}|${cwd.value.getOrElse("-")}|${bodyText.value.text}")) }
            }
          }
          for
            _ <- commands.complete(GraalCommandSdk(app))
            implicitRun <- run(
              manager,
              """
                const direct = await tools.echoCtx({ text: "hello", values: [1] });
                const child = await tools.graaljs.submit({ cpu: "1s", timeout: "5s", body: 'return (await tools.echoCtx({ text: "nested", values: [] })).body;' });
                const childRes = await tools.graaljs.result({ id: child.body.id });
                return { direct: direct.body, child: childRes.body.result };
              """,
              context = Map("sessionId" -> "ses_ctx_1", "cwd" -> "/work/dir")
            )
            _ = assertEquals(implicitRun.state, "succeeded", implicitRun.error.toString)
            _ = assertEquals(implicitRun.result.flatMap(_.hcursor.get[String]("direct").toOption), Some("ses_ctx_1|/work/dir|hello"))
            _ = assertEquals(implicitRun.result.flatMap(_.hcursor.get[String]("child").toOption), Some("ses_ctx_1|/work/dir|nested"))
            explicitRun <- run(
              manager,
              """
                const res = await tools.echoCtx({ sessionId: "ses_explicit", body: { text: "manual", values: [] } });
                return res.body;
              """
            )
            _ = assertEquals(explicitRun.state, "succeeded", explicitRun.error.toString)
            _ = assertEquals(explicitRun.result, Some(Json.fromString("ses_explicit|-|manual")))
          yield ()
        }
      yield ()
    }
  }
