package groot.log

import cats.effect.IO
import framework.runtime.{LogConfig, LogLevel}
import io.circe.Json
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant

/** Structured single-line JSON logging on stdout for GraalJS scripts, matching AccessLog. */
final class LogService(config: IO[LogConfig] = IO.pure(LogConfig())):
  import LogService.*

  def write(level: LogLevel, taskId: Option[String], message: Json): IO[Unit] =
    config.flatMap { cfg =>
      if level.ordinal < cfg.level.ordinal then IO.unit
      else IO.blocking {
        try
          val now = Instant.now().toString
          def build(payload: Json, truncated: Boolean): String =
            val base = Vector(
              "type" -> Json.fromString("log"),
              "time" -> Json.fromString(now),
              "level" -> Json.fromString(level.toString),
              "taskId" -> taskId.fold(Json.Null)(Json.fromString),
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

  def trace(taskId: Option[String], message: Json): IO[Unit] = write(LogLevel.trace, taskId, message)
  def debug(taskId: Option[String], message: Json): IO[Unit] = write(LogLevel.debug, taskId, message)
  def info(taskId: Option[String], message: Json): IO[Unit] = write(LogLevel.info, taskId, message)
  def warn(taskId: Option[String], message: Json): IO[Unit] = write(LogLevel.warn, taskId, message)
  def error(taskId: Option[String], message: Json): IO[Unit] = write(LogLevel.error, taskId, message)

object LogService:
  val maxLineBytes = 8192

  // Surrogate-safe prefix truncation, matching AccessLog.shorten.
  private def shorten(text: String, count: Int): String =
    if count <= 0 then "…"
    else if text.length <= count then text
    else text.take(if Character.isHighSurrogate(text.charAt(count - 1)) then count - 1 else count) + "…"
