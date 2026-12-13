package framework.http

import cats.effect.{IO, Resource}
import java.io.{ByteArrayOutputStream, InputStream}
import java.net.{InetSocketAddress, ProxySelector, URI}
import java.net.http.HttpClient
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration as JDuration
import java.util.concurrent.atomic.AtomicReference

final case class MultipartField(
    name: String,
    filename: Option[String],
    contentType: Option[String],
    bytes: Array[Byte]
)

final class ProxyHttpClient private (
    connectTimeout: JDuration,
    invalidProxy: String => Throwable,
    cached: AtomicReference[(String, HttpClient)]
):
  def clientFor(proxyUrl: String): IO[HttpClient] = IO {
    val normalized = proxyUrl.trim
    val fast = cached.get()
    if fast != null && fast._1 == normalized then fast._2
    else
      cached.synchronized {
        val current = cached.get()
        if current != null && current._1 == normalized then current._2
        else
          val builder = HttpClient.newBuilder()
            .connectTimeout(connectTimeout)
            .followRedirects(HttpClient.Redirect.NEVER)
          if normalized.nonEmpty then
            val uri = URI.create(normalized)
            val host = Option(uri.getHost).filter(_.nonEmpty).getOrElse(throw invalidProxy(normalized))
            val port =
              if uri.getPort > 0 then uri.getPort
              else if "https".equalsIgnoreCase(uri.getScheme) then 443
              else 80
            builder.proxy(ProxySelector.of(new InetSocketAddress(host, port)))
          val built = builder.build()
          val prev = cached.getAndSet((normalized, built))
          if prev != null && (prev._2 ne built) then
            try prev._2.shutdown()
            catch case _: Throwable => ()
          built
      }
  }

  def shutdown: IO[Unit] = IO.blocking {
    cached.synchronized {
      val prev = cached.getAndSet(null)
      if prev != null then
        try prev._2.shutdownNow()
        catch case _: Throwable => ()
    }
  }

object ProxyHttpClient:
  def resource(
      invalidProxy: String => Throwable,
      connectTimeout: JDuration = JDuration.ofSeconds(15)
  ): Resource[IO, ProxyHttpClient] =
    Resource.make(
      IO(new ProxyHttpClient(connectTimeout, invalidProxy, new AtomicReference[(String, HttpClient)](null)))
    )(_.shutdown)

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
