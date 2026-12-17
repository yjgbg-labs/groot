package groot.core.graaljs

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import fs2.concurrent.Signal
import io.circe.Json
import java.nio.file.Path
import org.graalvm.polyglot.Source

/** Uses the real admission, persistence, completion and cancellation machinery with controllable guests. */
object ScheduleTestSupport:
  case class Call(task: GraalTask, source: String, done: Deferred[IO, RunResult], cancelled: Deferred[IO, TaskError], snapshot: Source)

  class Control private[ScheduleTestSupport] (val calls: Ref[IO, Vector[Call]]):
    def finish(id: String, state: String = "succeeded", result: Option[Json] = None): IO[Unit] = calls.get.flatMap { values =>
      values.find(_.task.id == id).get.done.complete(
        RunResult(
          state = state,
          cpuTimeMs = Some(1d),
          runTimeMs = 2d,
          error = Option.when(state != "succeeded")(TaskError("script_error", "test failure")),
          result = if state == "succeeded" then result else None
        )
      ).void
    }

  def resource(
      home: Path,
      cleanup: IO[Unit] = IO.unit,
      autoFinish: Boolean = false,
      config: Signal[IO, GraalJsConfig] = Signal.constant(GraalJsConfig())
  ): Resource[IO, (GraalManager, Control)] =
    for
      calls <- Resource.eval(Ref.of[IO, Vector[Call]](Vector.empty))
      runner = new GraalRunner:
        def start(task: GraalTask, source: Source): IO[GraalExecution] =
          for
            done <- Deferred[IO, RunResult]
            cancelled <- Deferred[IO, TaskError]
            text = source.getCharacters.toString.stripPrefix(JavaScript.prefix).stripSuffix(JavaScript.suffix)
            _ <- calls.update(_ :+ Call(task, text, done, cancelled, source))
            _ <- IO.whenA(autoFinish)(done.complete(RunResult("succeeded", Some(1d), 2d, None)).void)
          yield new GraalExecution:
            def result = done.get
            def cancel(reason: TaskError) = cancelled.complete(reason).void *> cleanup *>
              done.complete(RunResult(if reason.code == "timeout" then "failed" else reason.code, Some(1d), 2d, Some(reason))).void
      manager <- GraalManager.managed(home, Resource.pure(runner), config)
    yield (manager, new Control(calls))
