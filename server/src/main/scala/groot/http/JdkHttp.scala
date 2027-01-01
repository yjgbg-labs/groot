package groot.http

import cats.effect.{IO, Resource}
import cats.effect.kernel.Outcome
import fs2.{Chunk, Stream}
import groot.GrootModule
import groot.core.config.ConfigRegistry
import java.io.{ByteArrayOutputStream, InputStream}
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration as JDuration
import java.util.concurrent.Executors
import org.http4s.{Header, Headers, Method, Response, Status}
import org.http4s.client.Client
import org.typelevel.ci.CIString
import scala.jdk.CollectionConverters.*

final case class MultipartField(
    name: String,
    filename: Option[String],
    contentType: Option[String],
    bytes: Array[Byte]
)

object JdkHttp extends GrootModule[Unit, HttpClient]:
  override def service(in: Unit): ConfigRegistry ?=> Resource[IO, HttpClient] =
    clientResource()

  private val restrictedHeaders = Set(
    "connection",
    "content-length",
    "expect",
    "host",
    "transfer-encoding",
    "upgrade"
  )

  def clientResource(connectTimeout: JDuration = JDuration.ofSeconds(15)): Resource[IO, HttpClient] =
    Resource.make(
      IO {
        val executor = Executors.newVirtualThreadPerTaskExecutor()
        val client = HttpClient
          .newBuilder()
          .connectTimeout(connectTimeout)
          .followRedirects(HttpClient.Redirect.NEVER)
          .executor(executor)
          .build()
        (client, executor)
      }
    ) { (client, executor) =>
      IO.blocking {
        try client.shutdownNow()
        catch case _: Throwable => ()
        try executor.close()
        catch case _: Throwable => ()
      }
    }.map(_._1)

  def sharedOrManaged(shared: Option[HttpClient], connectTimeout: JDuration = JDuration.ofSeconds(15)): Resource[IO, HttpClient] =
    shared match
      case Some(client) => Resource.pure(client)
      case None         => clientResource(connectTimeout)

  /** Thin `org.http4s.client.Client[IO]` adapter backed by JDK `HttpClient` (eliminates `http4s-ember-client` pools). */
  def http4sClientResource(
      connectTimeout: JDuration = JDuration.ofSeconds(15),
      requestTimeout: Option[JDuration] = None
  ): Resource[IO, Client[IO]] =
    clientResource(connectTimeout).map(fromJdkClient(_, requestTimeout))

  def fromJdkClient(
      jdkClient: HttpClient,
      requestTimeout: Option[JDuration] = None
  ): Client[IO] =
    Client[IO] { req =>
      Resource
        .eval(req.body.compile.to(Array))
        .flatMap { bodyBytes =>
          val sendIO = IO.defer {
            val builder = HttpRequest.newBuilder(URI.create(req.uri.renderString))
            if req.uri.scheme.exists(_.value.equalsIgnoreCase("http")) then
              builder.version(HttpClient.Version.HTTP_1_1)
            requestTimeout.foreach(builder.timeout)
            req.headers.headers.foreach { h =>
              val lower = h.name.toString.toLowerCase(java.util.Locale.ROOT)
              if !restrictedHeaders.contains(lower) then builder.header(h.name.toString, h.value)
            }
            val publisher =
              if bodyBytes.isEmpty && (req.method == Method.GET || req.method == Method.HEAD) then
                HttpRequest.BodyPublishers.noBody()
              else HttpRequest.BodyPublishers.ofByteArray(bodyBytes)
            builder.method(req.method.name, publisher)
            IO.fromCompletableFuture(IO(jdkClient.sendAsync(builder.build(), HttpResponse.BodyHandlers.ofInputStream())))
          }
          Resource.make(sendIO)(resp =>
            IO.blocking {
              try resp.body().close()
              catch case _: Throwable => ()
            }
          )
        }
        .map { resp =>
          val status = Status.fromInt(resp.statusCode()).getOrElse(Status.InternalServerError)
          val rawHeaders = resp
            .headers()
            .map()
            .asScala
            .toVector
            .filterNot(_._1.startsWith(":"))
            .flatMap { (name, vals) =>
              vals.asScala.map(v => Header.Raw(CIString(name), v))
            }
          val bodyStream = cancellableInputStream(resp.body(), chunkSize = 8192)
          Response[IO](status = status, headers = Headers(rawHeaders), body = bodyStream)
        }
    }

  /** Reads an `InputStream` on a detached blocking fiber so fiber cancellation immediately closes `in` to unblock mid-stream stalled reads. */
  private def cancellableInputStream(in: InputStream, chunkSize: Int): Stream[IO, Byte] =
    val closeIn = IO.blocking {
      try in.close()
      catch case _: Throwable => ()
    }
    Stream.repeatEval {
      IO.defer {
        val buf = new Array[Byte](chunkSize)
        IO.blocking(in.read(buf)).attempt.start.bracketCase { reader =>
          reader.joinWithNever.flatMap(IO.fromEither)
        } {
          case (reader, Outcome.Canceled()) => closeIn *> reader.cancel
          case _                            => IO.unit
        }.map(n => if n < 0 then None else Some(Chunk.array(buf, 0, n)))
      }
    }.unNoneTerminate.unchunks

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
