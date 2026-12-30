package groot.core.graaljs

import cats.effect.{Deferred, IO, Resource}
import cats.effect.std.{Mutex, Supervisor}
import cats.syntax.all.*
import fs2.concurrent.Signal
import io.circe.Json
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import java.time.Instant
import java.util.UUID
import org.graalvm.polyglot.Source
import scala.concurrent.duration.*

final class GraalManager private (
    store: GraalStore,
    runner: GraalRunner,
    mutex: Mutex[IO],
    supervisor: Supervisor[IO],
    config: Signal[IO, GraalJsConfig]
):
  private case class Running(execution: GraalExecution, done: Deferred[IO, Unit], resource: Map[String, Double])
  private var running = Map.empty[String, Running]
  private var submitted = Map.empty[String, FiniteDuration]
  private var sources = Map.empty[String, Source]
  private var contexts = Map.empty[String, Map[String, String]]
  private var taskArgs = Map.empty[String, List[Json]]
  private var completions = Map.empty[String, Deferred[IO, Either[Throwable, GraalTask]]]
  private var accepting = true

  private def serial[A](operation: => IO[A]): IO[A] = mutex.lock.surround(IO.uncancelable(_ => IO.defer(operation)))

  private def elapsed(task: GraalTask): IO[GraalTask] =
    if task.terminal then IO.pure(task)
    else IO.monotonic.map { now =>
      task.copy(elapsedTimeMs = submitted.get(task.id).fold(
        math.max(0L, java.time.Duration.between(Instant.parse(task.createdAt), Instant.now()).toMillis).toDouble
      )(start => (now - start).toNanos.toDouble / 1000000d))
    }

  def submit(
      source: Source,
      cpu: String,
      timeout: String,
      context: Map[String, String] = Map.empty,
      resource: Map[String, Double] = Map.empty,
      args: List[Json] = Nil
  ): IO[GraalTask] =
    IO(GraalManager.taskId()).flatMap(id => submitTask(id, source, cpu, timeout, context, resource, args))

  private def submitTask(
      id: String,
      source: Source,
      cpu: String,
      timeout: String,
      context: Map[String, String],
      resource: Map[String, Double],
      args: List[Json]
  ): IO[GraalTask] =
    for
      limits <- IO {
        Validation.resources(resource)
        (Validation.durationMs("cpu", cpu), Validation.durationMs("timeout", timeout))
      }
      _ <- IO.raiseUnless(source.getLanguage == "js" && source.hasCharacters)(InvalidGraalTask("Source must contain JavaScript characters"))
      text <- IO(source.getCharacters.toString)
      _ <- IO.raiseWhen(text.trim.isEmpty || text.getBytes(UTF_8).length > JavaScript.maxExecutableBytes)(InvalidGraalTask("Invalid JavaScript Source size"))
      task <- serial {
        for
          latestCfg <- config.get
          _ <- IO(Validation.resourcesAgainstPool(resource, latestCfg.resources))
          _ <- IO.raiseUnless(accepting)(GraalStopping())
          pending <- store.active
          _ <- IO.raiseWhen(pending.count(_.state == "queued") >= latestCfg.maxQueued)(GraalQueueFull())
          now <- IO.realTimeInstant
          clock <- IO.monotonic
          task = GraalTask(id, "queued", limits._1, limits._2,
            latestCfg.taskBytes, now.toString, None, None, None, 0d, None, None, resource, hasResult = false)
          _ <- store.insert(task, text)
          completed <- Deferred[IO, Either[Throwable, GraalTask]]
          _ <- IO {
            submitted += id -> clock
            completions += id -> completed
            sources += id -> source
            contexts += id -> context
            if args.nonEmpty then taskArgs += id -> args
          }
          _ <- dispatch
          current <- store.get(id).flatMap(elapsed)
        yield current
      }
    yield task

  def status(id: String): IO[GraalTask] = serial(store.get(id).flatMap(elapsed))

  /** Waiting is cancellable and never owns the worker. Completion follows Context cleanup and persistence. */
  def await(id: String): IO[GraalTask] = serial {
    store.get(id).map(task => if task.terminal then IO.pure(task) else completions.get(id).fold(
      IO.raiseError[GraalTask](new IllegalStateException(s"Cannot await untracked GraalJS task $id")))(_.get.rethrow))
  }.flatten

  def result(id: String, wait: Boolean = true): IO[GraalTaskResult] =
    val ready = if wait then await(id).void else IO.unit
    ready *> serial(store.getWithResult(id).flatMap { (task, res) =>
      elapsed(task).map { current =>
        GraalTaskResult(
          id = current.id,
          state = current.state,
          hasResult = res.isDefined,
          result = res,
          cpuTimeMs = current.cpuTimeMs,
          runTimeMs = current.runTimeMs,
          elapsedTimeMs = current.elapsedTimeMs,
          error = current.error
        )
      }
    })

  def list: IO[List[GraalTask]] = serial(store.active.flatMap(_.traverse(elapsed)))

  private[groot] def validateResources(requested: Map[String, Double], owner: Option[String] = None): IO[Unit] =
    config.get.flatMap(cfg => IO(Validation.resourcesAgainstPool(requested, cfg.resources, owner)))

  /**
   * Unified concurrency + named-resource admission with anti-starvation backfilling.
   * Each running task holds 1 concurrency slot plus its declared `resource` map.
   * When a queued task cannot fit, it may be skipped by subsequent non-conflicting tasks,
   * while its declared `resource` claims are added into `reserved` so skipped tasks are never starved.
   */
  private def dispatch: IO[Unit] = config.get.flatMap { cfg =>
    if !accepting then IO.unit
    else
      store.active.flatMap { activeTasks =>
        val queuedList = activeTasks.filter(_.state == "queued")
        val initialUsed = running.values.toList.flatMap(_.resource).groupMapReduce(_._1)(_._2)(_ + _)
        val topLevelRunning = running.keys.count { id =>
          !contexts.get(id).flatMap(_.get("parentTaskId")).exists(running.contains)
        }
        def step(remaining: List[GraalTask], slotsUsed: Int, reserved: Map[String, Double]): IO[Unit] =
          remaining match
            case Nil => IO.unit
            case _ if !accepting => IO.unit
            case queued :: tail =>
              val isNestedChild = contexts.get(queued.id).flatMap(_.get("parentTaskId")).exists(running.contains)
              val hasSlot = isNestedChild || slotsUsed < cfg.maxConcurrent
              val fits = hasSlot && queued.resource.forall { case (k, req) =>
                req <= 0d || reserved.getOrElse(k, 0d) + req <= cfg.resources.getOrElse(k, 0d)
              }
              val nextReserved = GraalManager.addResources(reserved, queued.resource)
              if !fits then
                step(tail, slotsUsed, nextReserved)
              else
                for
                  now <- IO.realTimeInstant
                  task = queued.copy(state = "running", startedAt = Some(now.toString))
                  _ <- store.save(task)
                  source <- IO.fromOption(sources.get(task.id))(new IllegalStateException(s"Missing admission snapshot for ${task.id}"))
                  taskContext = contexts.getOrElse(task.id, Map.empty)
                  args = taskArgs.getOrElse(task.id, Nil)
                  startClock <- IO.monotonic
                  started <- runner.start(task, source, taskContext, args).attempt
                  nextState <- started match
                    case Left(error) =>
                      complete(task, RunResult("failed", None, 0d, Some(TaskError("startup_error", error.toString.take(8192))))) *>
                        IO { submitted -= task.id }.as((slotsUsed, reserved))
                    case Right(execution) =>
                      for
                        done <- Deferred[IO, Unit]
                        _ <- IO { running += task.id -> Running(execution, done, task.resource) }
                        _ <- supervisor.supervise(watch(task, execution, startClock + task.timeoutMs.millis).guarantee(done.complete(()).void))
                        nextSlots = if isNestedChild then slotsUsed else slotsUsed + 1
                      yield (nextSlots, nextReserved)
                  _ <- step(tail, nextState._1, nextState._2)
                yield ()
        step(queuedList, topLevelRunning, initialUsed)
      }
  }

  private def watch(task: GraalTask, execution: GraalExecution, deadline: FiniteDuration): IO[Unit] =
    (IO.monotonic.flatMap(now => IO.sleep((deadline - now).max(Duration.Zero))) *>
      execution.cancel(GraalRunner.timeout)).background.use { _ =>
      execution.result.flatMap { result => serial {
        (store.get(task.id).flatMap(complete(_, result))).guarantee(IO {
          running -= task.id
          submitted -= task.id
        }) *> dispatch
      } }
    }.handleErrorWith { error =>
      serial {
        IO { accepting = false } *> completions.get(task.id).traverse_(_.complete(Left(error)).void) *>
          IO { completions -= task.id }
      } *> IO(scribe.error(s"Cannot finalize GraalJS task ${task.id}", error))
    }

  private def complete(task: GraalTask, result: RunResult): IO[Unit] =
    for
      current <- elapsed(task)
      now <- IO.realTimeInstant
      finished = current.copy(
        state = result.state,
        finishedAt = Some(now.toString),
        cpuTimeMs = result.cpuTimeMs,
        runTimeMs = if result.state == "interrupted" && !submitted.contains(task.id) then None else Some(result.runTimeMs),
        error = result.error,
        hasResult = result.result.isDefined
      )
      _ <- store.saveTerminal(finished, result.result)
      _ <- completions.get(task.id).traverse_(_.complete(Right(finished)).void)
      _ <- IO { completions -= task.id; sources -= task.id; contexts -= task.id; taskArgs -= task.id }
    yield ()

  def cancel(id: String): IO[GraalTask] = serial {
    store.get(id).flatMap { task =>
      if task.terminal || task.state == "cancelling" then elapsed(task)
      else if task.state == "queued" then
        complete(task, RunResult("cancelled", None, 0d, Some(GraalRunner.cancelled))) *>
          IO { submitted -= id } *> dispatch *> store.get(id)
      else
        val current = task.copy(state = "cancelling")
        store.save(current) *> supervisor.supervise(running(id).execution.cancel(GraalRunner.cancelled)).void *> elapsed(current)
    }
  }

  /** Atomically cancels `id` only if it is still `queued`; returns `false` if already running or terminal. */
  private[groot] def cancelIfQueued(id: String): IO[Boolean] = serial {
    store.get(id).flatMap { task =>
      if task.state == "queued" then
        complete(task, RunResult("cancelled", None, 0d, Some(GraalRunner.cancelled))) *>
          IO { submitted -= id } *> dispatch.as(true)
      else IO.pure(false)
    }
  }

  private def recover: IO[Unit] = store.active.flatMap(_.traverse_ { task =>
    complete(task, RunResult("interrupted", None, 0d, Some(TaskError("interrupted", "Server restarted before task completion"))))
  })

  private def shutdown: IO[Unit] =
    serial {
      for
        _ <- IO { accepting = false }
        tasks <- store.active
        _ <- tasks.filter(_.state == "queued").traverse_(task => complete(task, RunResult("interrupted", None, 0d, Some(GraalRunner.stopped))))
      yield running.values.toList
    }.flatMap { active =>
      active.parTraverse_(_.execution.cancel(GraalRunner.stopped)) *> active.parTraverse_(_.done.get)
    }

object GraalManager:
  private def taskId(): String = "gjs_" + UUID.randomUUID().toString.replace("-", "")

  private[graaljs] def addResources(base: Map[String, Double], delta: Map[String, Double]): Map[String, Double] =
    delta.foldLeft(base) { case (acc, (k, v)) =>
      if v <= 0d then acc else acc.updated(k, acc.getOrElse(k, 0d) + v)
    }

  def resource(
      home: Path,
      commands: IO[GraalCommandSdk],
      config: Signal[IO, GraalJsConfig]
  ): Resource[IO, GraalManager] =
    managed(home, GraalRunner.resource(commands, config.get), config)

  private[graaljs] def managed(
      home: Path,
      runnerResource: Resource[IO, GraalRunner],
      config: Signal[IO, GraalJsConfig]
  ): Resource[IO, GraalManager] =
    for
      store <- GraalStore.resource(home)
      runner <- runnerResource
      mutex <- Resource.eval(Mutex[IO])
      supervisor <- Supervisor[IO](await = true)
      manager = new GraalManager(store, runner, mutex, supervisor, config)
      _ <- Resource.make(manager.recover)(_ => manager.shutdown)
      _ <- config.discrete.changes(using cats.kernel.Eq.fromUniversalEquals).evalMap(_ => manager.serial(manager.dispatch)).compile.drain.background
    yield manager
