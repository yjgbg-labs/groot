package groot.log

import cats.effect.{IO, Resource}
import cats.kernel.Eq
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.runtime.LogLevel
import framework.runtime.{LogConfig, Logging}
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import io.circe.Json

object LogModule extends GrootModule.Configured("log", LogConfig()):
  type Service = LogService

  override def service(ctx: ServerContext, cfg: Signal[IO, LogConfig]): Resource[IO, LogService] =
    for
      init <- Resource.eval(cfg.get)
      _ <- Resource.eval(Logging.applyLevel(init.level))
      _ <- cfg.discrete.map(_.level).changes(using Eq.fromUniversalEquals).evalMap(Logging.applyLevel).compile.drain.background
    yield new LogService(cfg.get)

  override def routes(service: LogService): CommandsScope ?=> Unit = commands("log") {
    exposeOn(graaljs)
    logSkip()
    description("Write structured single-line JSON log records with taskId to server stdout")

    def levelCommand(lvl: LogLevel, summary: String): Unit =
      command[Unit](lvl.toString) {
        description(summary)
        val taskId = param[Option[String]]("taskId", "Implicit caller GraalJS task ID")
        val message = body[Json]("Log message string or structured JSON value")
        handle { service.write(lvl, taskId.value, message.value) }
      }

    levelCommand(LogLevel.trace, "Write a trace-level log record to server stdout (emitted when log.level == trace)")
    levelCommand(LogLevel.debug, "Write a debug-level log record to server stdout (emitted when log.level <= debug)")
    levelCommand(LogLevel.info, "Write an info-level log record to server stdout")
    levelCommand(LogLevel.warn, "Write a warn-level log record to server stdout")
    levelCommand(LogLevel.error, "Write an error-level log record to server stdout")
  }
