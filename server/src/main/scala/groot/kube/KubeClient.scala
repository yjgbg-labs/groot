package groot.kube

import cats.effect.{IO, Resource}
import framework.validation.Contracts
import io.circe.Json
import io.circe.parser.parse as parseJson
import java.io.{ByteArrayOutputStream, InputStream}
import java.net.{URI, URLEncoder}
import java.net.http.{HttpClient, HttpRequest, HttpResponse, HttpTimeoutException}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration as JDuration
import java.util.{Base64, Locale}
import java.util.concurrent.ConcurrentHashMap
import scala.concurrent.TimeoutException
import scala.jdk.CollectionConverters.*

final class KubeClient private (
    clients: ConcurrentHashMap[String, HttpClient]
):
  import KubeClient.*

  private def clientFor(resolved: ResolvedKubeContext): IO[HttpClient] = IO.blocking {
    val key = resolved.cacheKey
    clients.computeIfAbsent(
      key,
      _ =>
        val builder = HttpClient.newBuilder()
          .connectTimeout(JDuration.ofSeconds(15))
          .followRedirects(HttpClient.Redirect.NEVER)
        if resolved.cluster.server.toLowerCase(Locale.ROOT).startsWith("https://") then
          builder.sslContext(KubeConfigParser.buildSslContext(resolved))
        builder.build()
    )
  }

  private[kube] def shutdown: IO[Unit] = IO.blocking {
    val all = clients.values().asScala.toVector
    clients.clear()
    all.foreach { c =>
      try c.shutdownNow()
      catch case _: Throwable => ()
    }
  }

  def rest(resolved: ResolvedKubeContext, req: KubeRestRequest, cfg: KubeConfig): IO[KubeRestResponse] =
    for
      method <- IO {
        val m = Option(req.method).map(_.trim.toUpperCase(Locale.ROOT)).filter(_.nonEmpty).getOrElse("GET")
        if !AllowedMethods.contains(m) then
          throw KubeFailure("invalid_kube", s"Unsupported HTTP method '$m'; allowed: ${AllowedMethods.mkString(", ")}")
        m
      }
      _ <-
        if cfg.controlPolicy.trim.equalsIgnoreCase("readonly") && !ReadOnlyMethods.contains(method) && !req.query.get("dryRun").contains("All") then
          IO.raiseError(KubeFailure("kube_forbidden", s"Kubernetes REST $method blocked by kube.controlPolicy=readonly"))
        else IO.unit
      cleanPath <- IO {
        val p = Option(req.path).map(_.trim).getOrElse("")
        if !p.startsWith("/") then
          throw KubeFailure("invalid_kube", s"Kubernetes REST path must start with '/': '$p'")
        p
      }
      _ <-
        if req.body.isDefined && req.rawBody.isDefined then
          IO.raiseError(KubeFailure("invalid_kube", "Provide either 'body' or 'rawBody', not both"))
        else IO.unit
      timeoutDuration = Contracts.parseDuration(cfg.timeout)
      url = buildUrl(resolved.cluster.server, cleanPath, req.query)
      client <- clientFor(resolved)
      payloadOpt = req.rawBody.orElse(req.body.map(_.noSpaces))
      res <- IO.blocking {
        val builder = HttpRequest.newBuilder(URI.create(url))
          .timeout(JDuration.ofMillis(timeoutDuration.toMillis.max(1000L)))
          .header("Accept", "application/json")
          .header("User-Agent", "groot-kube/1.0")

        resolved.user.token.map(_.trim).filter(_.nonEmpty) match
          case Some(tok) => builder.header("Authorization", s"Bearer $tok")
          case None =>
            for
              u <- resolved.user.username.filter(_.nonEmpty)
              p <- resolved.user.password
            yield
              val encoded = Base64.getEncoder.encodeToString(s"$u:$p".getBytes(UTF_8))
              builder.header("Authorization", s"Basic $encoded")

        val hasCustomContentType = req.headers.keys.exists(_.equalsIgnoreCase("content-type"))
        req.headers.foreach { case (k, v) =>
          val nk = k.trim
          if nk.nonEmpty && !nk.equalsIgnoreCase("host") && !nk.equalsIgnoreCase("content-length") then
            builder.header(nk, v)
        }

        val publisher = payloadOpt match
          case Some(text) =>
            if !hasCustomContentType then
              val ct = req.contentType.map(_.trim).filter(_.nonEmpty).getOrElse {
                if method == "PATCH" then "application/strategic-merge-patch+json"
                else "application/json"
              }
              builder.header("Content-Type", ct)
            HttpRequest.BodyPublishers.ofString(text, UTF_8)
          case None =>
            HttpRequest.BodyPublishers.noBody()

        builder.method(method, publisher)
        try
          val resp = client.send(builder.build(), HttpResponse.BodyHandlers.ofInputStream())
          val bytes = readBounded(resp.body(), cfg.maxResponseBytes)
          val headers = resp.headers().map().asScala.map { case (k, vs) =>
            k -> vs.asScala.mkString(", ")
          }.toMap
          val text = new String(bytes, UTF_8)
          val bodyJson =
            if text.trim.isEmpty then Json.Null
            else parseJson(text).getOrElse(Json.fromString(text))
          KubeRestResponse(
            status = resp.statusCode(),
            headers = headers,
            body = bodyJson,
            context = Some(resolved.name)
          )
        catch
          case e: KubeFailure => throw e
          case e: HttpTimeoutException =>
            throw KubeFailure("kube_timeout", s"Kubernetes API request timed out: ${e.getMessage}")
          case e: TimeoutException =>
            throw KubeFailure("kube_timeout", s"Kubernetes API request timed out: ${e.getMessage}")
          case e: Throwable =>
            throw KubeFailure("kube_upstream", s"Kubernetes API request failed: ${Option(e.getMessage).getOrElse(e.getClass.getSimpleName)}")
      }
    yield res

object KubeClient:
  private val AllowedMethods = Set("GET", "HEAD", "OPTIONS", "POST", "PUT", "PATCH", "DELETE")
  private val ReadOnlyMethods = Set("GET", "HEAD", "OPTIONS")

  def resource: Resource[IO, KubeClient] =
    Resource.make(IO(new KubeClient(new ConcurrentHashMap[String, HttpClient]())))(_.shutdown)

  private def buildUrl(server: String, path: String, query: Map[String, String]): String =
    val base = server.trim.stripSuffix("/")
    val full = s"$base$path"
    if query.isEmpty then full
    else
      val sep = if full.contains("?") then "&" else "?"
      val qs = query.toVector.sortBy(_._1).map { case (k, v) =>
        s"${URLEncoder.encode(k, UTF_8)}=${URLEncoder.encode(v, UTF_8)}"
      }.mkString("&")
      s"$full$sep$qs"

  private def readBounded(in: InputStream, maxBytes: Int): Array[Byte] =
    try
      val out = new ByteArrayOutputStream()
      val buf = new Array[Byte](8192)
      var total = 0
      var n = in.read(buf)
      while n != -1 do
        total += n
        if total > maxBytes then
          throw KubeFailure("kube_limit", s"Kubernetes API response exceeded maxResponseBytes ($maxBytes bytes)")
        out.write(buf, 0, n)
        n = in.read(buf)
      out.toByteArray
    finally
      try in.close()
      catch case _: Throwable => ()
