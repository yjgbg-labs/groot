package groot.graaljs

import cats.effect.IO
import framework.validation.Contracts
import io.circe.Json
import java.io.{ByteArrayOutputStream, IOException, OutputStream}
import java.nio.ByteBuffer
import java.nio.charset.CodingErrorAction
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong}

/** Single-line JSON records on stdout for GraalJS task console output and terminal states, matching AccessLog. */
private[graaljs] object GraalLog:
  private val maxLineBytes = 8192
  private val maxBufferPreviewBytes = 16384

  final class OutputLimiter(val limitBytes: Long):
    private val written = new AtomicLong(0L)
    val exceeded = new AtomicBoolean(false)

    def claim(count: Int): Unit =
      if count > 0 then
        val total = written.addAndGet(count.toLong)
        if total > limitBytes then
          exceeded.set(true)
          throw new IOException(s"Task output exceeded ${Contracts.formatBytes(limitBytes)}")

  // Surrogate-safe prefix truncation, matching AccessLog.shorten.
  private def shorten(text: String, count: Int): String =
    if count <= 0 then "…"
    else if text.length <= count then text
    else text.take(if Character.isHighSurrogate(text.charAt(count - 1)) then count - 1 else count) + "…"

  private def decodeUtf8(bytes: Array[Byte]): String =
    val decoder = UTF_8.newDecoder()
      .onMalformedInput(CodingErrorAction.REPLACE)
      .onUnmappableCharacter(CodingErrorAction.REPLACE)
    decoder.decode(ByteBuffer.wrap(bytes)).toString

  def emitOutput(taskId: String, stream: String, rawLine: String, preTruncated: Boolean = false): Unit =
    try
      val now = Instant.now().toString
      def build(msg: String, trunc: Boolean): String =
        Json.obj(
          "type" -> Json.fromString("graaljs"),
          "event" -> Json.fromString("output"),
          "time" -> Json.fromString(now),
          "taskId" -> Json.fromString(taskId),
          "stream" -> Json.fromString(stream),
          "message" -> Json.fromString(msg),
          "truncated" -> Json.fromBoolean(trunc)
        ).noSpaces

      var current = rawLine
      var truncated = preTruncated
      var rendered = build(current, truncated)
      while rendered.getBytes(UTF_8).length > maxLineBytes && current.nonEmpty do
        truncated = true
        val targetChars = math.max(0, math.min(current.length - 1, (current.length * 3) / 4))
        current = if targetChars == 0 then "" else shorten(rawLine, targetChars)
        if targetChars == 0 then rendered = build("…", true)
        else rendered = build(current, true)
      System.out.println(rendered)
    catch case _: Throwable => ()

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

  def streamWriter(taskId: String, stream: String, limiter: OutputLimiter): OutputStream = new OutputStream:
    private val buf = new ByteArrayOutputStream(256)
    private var lineOverflowed = false
    private var closed = false

    private def flushLine(): Unit =
      val rawBytes = buf.toByteArray
      buf.reset()
      val overflow = lineOverflowed
      lineOverflowed = false
      val cleaned =
        if !overflow && rawBytes.nonEmpty && rawBytes(rawBytes.length - 1) == '\r'.toByte then
          java.util.Arrays.copyOf(rawBytes, rawBytes.length - 1)
        else rawBytes
      emitOutput(taskId, stream, decodeUtf8(cleaned), preTruncated = overflow)

    override def write(b: Int): Unit = write(Array(b.toByte), 0, 1)

    override def write(bytes: Array[Byte], offset: Int, length: Int): Unit = synchronized {
      if length > 0 then
        limiter.claim(length)
        var i = offset
        val end = offset + length
        while i < end do
          val byte = bytes(i)
          if byte == '\n'.toByte then
            flushLine()
          else if buf.size() < maxBufferPreviewBytes then
            buf.write(byte.toInt)
          else
            lineOverflowed = true
          i += 1
    }

    override def flush(): Unit = ()

    override def close(): Unit = synchronized {
      if !closed then
        closed = true
        if buf.size() > 0 || lineOverflowed then flushLine()
    }
