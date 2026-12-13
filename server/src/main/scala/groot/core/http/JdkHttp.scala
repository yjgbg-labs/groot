package groot.core.http

import cats.effect.{IO, Resource}
import java.io.{ByteArrayOutputStream, InputStream}
import java.net.http.HttpClient
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration as JDuration

final case class MultipartField(
    name: String,
    filename: Option[String],
    contentType: Option[String],
    bytes: Array[Byte]
)

object JdkHttp:
  def clientResource(connectTimeout: JDuration = JDuration.ofSeconds(15)): Resource[IO, HttpClient] =
    Resource.make(
      IO(
        HttpClient.newBuilder()
          .connectTimeout(connectTimeout)
          .followRedirects(HttpClient.Redirect.NEVER)
          .build()
      )
    )(client =>
      IO.blocking {
        try client.shutdownNow()
        catch case _: Throwable => ()
      }
    )

  def readBounded(in: InputStream, maxBytes: Int, onLimit: => Throwable): Array[Byte] =
    try
      val out = new ByteArrayOutputStream(math.min(maxBytes, 8192))
      val buf = new Array[Byte](8192)
      var total = 0L
      var n = in.read(buf)
      while n != -1 do
        total += n.toLong
        if total > maxBytes.toLong then throw onLimit
        out.write(buf, 0, n)
        n = in.read(buf)
      out.toByteArray
    finally
      try in.close()
      catch case _: Throwable => ()

  def encodeMultipart(boundary: String, parts: Vector[MultipartField]): Array[Byte] =
    val totalHint = parts.map(_.bytes.length).sum + parts.size * 256 + 128
    val out = new ByteArrayOutputStream(math.max(512, totalHint))
    val crlf = "\r\n".getBytes(UTF_8)
    parts.foreach { part =>
      out.write(s"--$boundary\r\n".getBytes(UTF_8))
      val disposition = part.filename match
        case Some(fn) => s"""Content-Disposition: form-data; name="${escapeQuotes(part.name)}"; filename="${escapeQuotes(fn)}"\r\n"""
        case None     => s"""Content-Disposition: form-data; name="${escapeQuotes(part.name)}"\r\n"""
      out.write(disposition.getBytes(UTF_8))
      part.contentType match
        case Some(ct) => out.write(s"Content-Type: $ct\r\n\r\n".getBytes(UTF_8))
        case None     => out.write(crlf)
      out.write(part.bytes)
      out.write(crlf)
    }
    out.write(s"--$boundary--\r\n".getBytes(UTF_8))
    out.toByteArray

  private def escapeQuotes(s: String): String =
    s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\r", "").replace("\n", "")
