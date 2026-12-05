package groot.graaljs

import cats.effect.{IO, Resource}
import cats.effect.std.Dispatcher
import cats.syntax.all.*
import java.io.{IOException, InputStream, OutputStream}
import java.lang.management.ManagementFactory
import java.nio.file.{Files, Path, StandardOpenOption}
import java.util.concurrent.CompletableFuture
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import org.graalvm.polyglot.{Context, Engine, HostAccess, PolyglotException, SandboxPolicy, Source}
import scala.util.control.NonFatal

private[graaljs] case class RunResult(
    state: String,
    cpuTimeMs: Option[Double],
    runTimeMs: Double,
    error: Option[TaskError]
)

private[graaljs] trait GraalExecution:
  def result: IO[RunResult]
  /** Returns only after an installed context has stopped; also handles cancellation during construction. */
  def cancel(reason: TaskError): IO[Unit]

private[graaljs] trait GraalRunner:
  def start(task: GraalTask, source: Source, log: Path): IO[GraalExecution]
  def start(task: GraalTask, source: Source, log: Path, context: Map[String, String]): IO[GraalExecution] =
    start(task, source, log)

private[graaljs] object GraalRunner:
  val cancelled = TaskError("cancelled", "Cancelled by user")
  val timeout = TaskError("timeout", "Wall-clock timeout exceeded")
  val stopped = TaskError("interrupted", "Server stopped before task completion")

  private final class LogOutput(path: Path, limitBytes: Long) extends OutputStream:
    private val output = Files.newOutputStream(path, StandardOpenOption.APPEND)
    private var written = 0L
    val exceeded = new AtomicBoolean(false)
    override def write(value: Int): Unit = write(Array(value.toByte), 0, 1)
    override def write(bytes: Array[Byte], offset: Int, length: Int): Unit = synchronized {
      if length > limitBytes - written then
        exceeded.set(true)
        throw new IOException(s"Task output exceeded ${framework.validation.Contracts.formatBytes(limitBytes)}")
      output.write(bytes, offset, length)
      written += length
    }
    override def flush(): Unit = synchronized(output.flush())
    override def close(): Unit = synchronized(output.close())

  private def failure(error: Throwable): TaskError =
    val message = Option(error.getMessage).getOrElse(error.getClass.getSimpleName).take(8192)
    val lower = message.toLowerCase(java.util.Locale.ROOT)
    val code = error match
      case value: PolyglotException if value.isResourceExhausted =>
        if lower.contains("cpu") then "cpu_limit"
        else if lower.contains("memory") || lower.contains("heap") then "memory_limit"
        else "resource_limit"
      case value: PolyglotException if value.isSyntaxError => "syntax_error"
      case _: PolyglotException => "script_error"
      case _ => "runtime_error"
    TaskError(code, message)

  private def buildEngine(isolateBytes: Long): Engine =
    Engine.newBuilder("js")
      .sandbox(SandboxPolicy.ISOLATED)
      .spawnIsolate(true)
      .out(OutputStream.nullOutputStream())
      .err(OutputStream.nullOutputStream())
      .option("engine.MaxIsolateMemory", s"${isolateBytes}B")
      .build()

  private final class EngineSlot(val isolateBytes: Long, val engine: Engine):
    var refs: Int = 0
    var retired: Boolean = false

  private final class EnginePool(initial: EngineSlot):
    private var current: EngineSlot = initial
    private var closed: Boolean = false

    def acquire(targetIsolateBytes: Long): EngineSlot =
      var toClose: Engine = null
      val slot = synchronized {
        if closed then throw new IllegalStateException("GraalJS EnginePool is closed")
        if current.isolateBytes == targetIsolateBytes then
          current.refs += 1
          current
        else
          val fresh = new EngineSlot(targetIsolateBytes, buildEngine(targetIsolateBytes))
          fresh.refs = 1
          val prev = current
          prev.retired = true
          if prev.refs == 0 then toClose = prev.engine
          current = fresh
          fresh
      }
      if toClose != null then
        try toClose.close(true)
        catch case NonFatal(_) => ()
      slot

    def release(slot: EngineSlot): Unit =
      var toClose: Engine = null
      synchronized {
        slot.refs = math.max(0, slot.refs - 1)
        if slot.retired && slot.refs == 0 then toClose = slot.engine
      }
      if toClose != null then
        try toClose.close(true)
        catch case NonFatal(_) => ()

    def shutdown(): Unit =
      val activeEngine = synchronized {
        if closed then null
        else
          closed = true
          current.retired = true
          current.engine
      }
      if activeEngine != null then
        try activeEngine.close(true)
        catch case NonFatal(_) => ()

  private final class Runner(pool: EnginePool, dispatcher: Dispatcher[IO], commands: IO[GraalCommandSdk], config: IO[GraalJsConfig]) extends GraalRunner:
    private val cpu = ManagementFactory.getThreadMXBean
    if cpu.isThreadCpuTimeSupported && !cpu.isThreadCpuTimeEnabled then cpu.setThreadCpuTimeEnabled(true)

    private def cpuNanos(): Option[Long] =
      if !cpu.isCurrentThreadCpuTimeSupported then None
      else Option(cpu.getCurrentThreadCpuTime).filter(_ >= 0)

    def start(task: GraalTask, source: Source, log: Path): IO[GraalExecution] =
      start(task, source, log, Map.empty)

    override def start(task: GraalTask, source: Source, log: Path, taskContext: Map[String, String]): IO[GraalExecution] = (commands, config).tupled.flatMap { (sdk, cfg) => IO {
      val context = new AtomicReference[Context]()
      val stop = new AtomicReference[TaskError]()
      val completed = new CompletableFuture[RunResult]()
      val session = new GraalSdkSession(sdk, dispatcher, taskContext)
      val execution = new GraalExecution:
        // Cancelling an observer never cancels the worker or its completion signal.
        def result: IO[RunResult] = IO.async_ { callback =>
          completed.whenComplete { (value, error) =>
            callback(if error == null then Right(value) else Left(error))
          }
          ()
        }
        def cancel(reason: TaskError): IO[Unit] = IO.blocking {
          if !completed.isDone then
            stop.compareAndSet(null, reason)
            session.wake()
            val current = context.get()
            if current != null then current.close(true)
        }

      Thread.ofPlatform().daemon().name(s"graaljs-${task.id}").start(() => {
        val started = System.nanoTime()
        val initialCpu = cpuNanos()
        var output: LogOutput = null
        var slot: EngineSlot = null
        var error: Option[TaskError] = None
        var returned = false
        try
          output = new LogOutput(log, cfg.maxLogBytes)
          if stop.get() == null then
            slot = pool.acquire(cfg.isolateBytes)
            val current = Context.newBuilder("js").engine(slot.engine).sandbox(SandboxPolicy.ISOLATED)
              .allowHostAccess(HostAccess.ISOLATED)
              .in(InputStream.nullInputStream()).out(output).err(output)
              .option("js.console", "true")
              .option("sandbox.MaxHeapMemory", s"${task.memoryLimitBytes}B")
              .option("sandbox.MaxCPUTime", s"${task.cpuLimitMs}ms")
              .build()
            context.set(current)
            if stop.get() == null then
              session.install(current)
              var settled = false
              val success = GraalSdkSession.callback { _ => settled = true; null }
              val rejected = GraalSdkSession.callback { arguments =>
                val value = arguments(0)
                val detail = if value.hasMember("stack") then value.getMember("stack") else value
                val message = if detail.isString then detail.asString() else detail.toString
                error = Some(TaskError("script_error", message.take(8192)))
                settled = true
                null
              }
              val value = current.eval(source)
              if value.hasMember("then") && value.getMember("then").canExecute then
                value.invokeMember("then", success, rejected)
                while !settled && stop.get() == null do session.next()
          returned = true
        catch case NonFatal(cause) => error = Some(failure(cause))
        finally
          try session.close()
          catch case NonFatal(cause) => if error.isEmpty then error = Some(failure(cause))
          val current = context.get()
          if current != null then
            try current.close(true)
            catch case NonFatal(cause) => if error.isEmpty then error = Some(failure(cause))
          if slot != null then pool.release(slot)
          if output != null then
            try output.close()
            catch case NonFatal(cause) => if error.isEmpty then error = Some(failure(cause))
            if output.exceeded.get() then error = Some(TaskError("output_limit", s"Task output exceeded ${framework.validation.Contracts.formatBytes(cfg.maxLogBytes)}"))
          error = Option(stop.get()).orElse(error)
          if !returned && error.isEmpty then error = Some(TaskError("runtime_error", "Worker terminated unexpectedly"))
          val state = error.map(_.code) match
            case Some("cancelled") => "cancelled"
            case Some("interrupted") => "interrupted"
            case Some(_) => "failed"
            case None => "succeeded"
          val usedCpu = for initial <- initialCpu; end <- cpuNanos() yield math.max(0L, end - initial).toDouble / 1000000d
          completed.complete(RunResult(state, usedCpu, (System.nanoTime() - started).toDouble / 1000000d, error))
      })
      execution
    } }

  def resource(commands: IO[GraalCommandSdk] = IO.pure(GraalCommandSdk.empty), config: IO[GraalJsConfig] = IO.pure(GraalJsConfig())): Resource[IO, GraalRunner] = for
    dispatcher <- Dispatcher.parallel[IO]
    initCfg <- Resource.eval(config)
    pool <- Resource.make(IO.blocking {
      new EnginePool(new EngineSlot(initCfg.isolateBytes, buildEngine(initCfg.isolateBytes)))
    })(p => IO.blocking(p.shutdown()))
  yield new Runner(pool, dispatcher, commands, config)
