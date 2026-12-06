package groot.log

import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.runtime.LogLevel
import io.circe.Json

object LogRoutes:
  def register(service: LogService)(using CommandsScope): Unit = commands("log") {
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
