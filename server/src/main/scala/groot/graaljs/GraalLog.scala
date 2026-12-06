package groot.graaljs

import cats.effect.IO
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import framework.runtime.LogLevel
import io.circe.Json
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant

/** Single-line JSON records on stdout for GraalJS task logs and terminal states, matching AccessLog. */
private[graaljs] object GraalLog:
  private val maxLineBytes = 8192

  // Surrogate-safe prefix truncation, matching AccessLog.shorten.
  private def shorten(text: String, count: Int): String =
    if count <= 0 then "…"
    else if text.length <= count then text
    else text.take(if Character.isHighSurrogate(text.charAt(count - 1)) then count - 1 else count) + "…"

  def log(minLevel: IO[LogLevel], level: LogLevel, taskId: Option[String], message: Json): IO[Unit] =
    minLevel.flatMap { currentMin =>
      if level.ordinal < currentMin.ordinal then IO.unit
      else IO.blocking {
        try
          val now = Instant.now().toString
          def build(payload: Json, truncated: Boolean): String =
            val base = Vector(
              "type" -> Json.fromString("graaljs"),
              "event" -> Json.fromString("log"),
              "time" -> Json.fromString(now),
              "taskId" -> taskId.fold(Json.Null)(Json.fromString),
              "level" -> Json.fromString(level.toString),
              "message" -> payload
            )
            val fields = if truncated then base :+ ("truncated" -> Json.True) else base
            Json.fromFields(fields).noSpaces

          var rendered = build(message, truncated = false)
          if rendered.getBytes(UTF_8).length > maxLineBytes then
            message.asString match
              case Some(rawText) =>
                var current = rawText
                rendered = build(Json.fromString(current), truncated = true)
                while rendered.getBytes(UTF_8).length > maxLineBytes && current.nonEmpty do
                  val targetChars = math.max(0, math.min(current.length - 1, (current.length * 3) / 4))
                  current = if targetChars == 0 then "" else shorten(rawText, targetChars)
                  rendered = build(Json.fromString(if targetChars == 0 then "…" else current), truncated = true)
              case None =>
                val encoded = message.noSpaces
                var previewLen = 1024
                rendered = build(Json.obj("preview" -> Json.fromString(shorten(encoded, previewLen))), truncated = true)
                while rendered.getBytes(UTF_8).length > maxLineBytes && previewLen > 0 do
                  previewLen = previewLen / 2
                  rendered = build(Json.obj("preview" -> Json.fromString(shorten(encoded, previewLen))), truncated = true)
          System.out.println(rendered)
        catch case _: Throwable => ()
      }
    }

  def task(finished: GraalTask): IO[Unit] = IO.blocking {
    try
      val base = Vector(
        "type" -> Json.fromString("graaljs"),
        "event" -> Json.fromString("task"),
        "time" -> Json.fromString(finished.finishedAt.getOrElse(Instant.now().toString)),
        "taskId" -> Json.fromString(finished.id),
        "state" -> Json.fromString(finished.state),
        "cpuTimeMs" -> finished.cpuTimeMs.fold(Json.Null)(v => Json.fromDoubleOrNull(v)),
        "runTimeMs" -> finished.runTimeMs.fold(Json.Null)(v => Json.fromDoubleOrNull(v)),
        "elapsedTimeMs" -> Json.fromDoubleOrNull(finished.elapsedTimeMs),
        "hasResult" -> Json.fromBoolean(finished.hasResult)
      )
      val errFields = finished.error.toVector.flatMap { err =>
        Vector(
          "errorCode" -> Json.fromString(shorten(err.code, 128)),
          "errorMessage" -> Json.fromString(shorten(err.message, 512))
        )
      }
      System.out.println(Json.fromFields(base ++ errFields).noSpaces)
    catch case _: Throwable => ()
  }

object LogRoutes:
  def register(minLevel: IO[LogLevel] = IO.pure(LogLevel.info))(using CommandsScope): Unit = commands("log") {
    exposeOn(graaljs)
    logSkip()
    description("Write structured single-line JSON log records with taskId to server stdout")

    def levelCommand(lvl: LogLevel, summary: String): Unit =
      command[Unit](lvl.toString) {
        description(summary)
        val taskId = param[Option[String]]("taskId", "Implicit caller GraalJS task ID")
        val message = body[Json]("Log message string or structured JSON value")
        handle { GraalLog.log(minLevel, lvl, taskId.value, message.value) }
      }

    levelCommand(LogLevel.debug, "Write a debug-level log record to server stdout (emitted when log.level <= debug)")
    levelCommand(LogLevel.info, "Write an info-level log record to server stdout")
    levelCommand(LogLevel.warn, "Write a warn-level log record to server stdout")
    levelCommand(LogLevel.error, "Write an error-level log record to server stdout")
  }
