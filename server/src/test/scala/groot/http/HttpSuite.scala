package groot.http

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import com.comcast.ip4s.*
import framework.rpcDsl.*
import groot.graaljs.{GraalCommandSdk, GraalManager, JavaScript}
import fs2.{Chunk, Stream}
import io.circe.Json
import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Base64
import java.util.zip.{DeflaterOutputStream, GZIPOutputStream}
import munit.CatsEffectSuite
import org.http4s.{Header, HttpApp, Method, Request, Response, Status, Uri}
import org.http4s.client.Client
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class HttpSuite extends CatsEffectSuite:
  private def temporary: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory(Path.of("/tmp/opencode"), "http-test-"))
  )(path => IO.blocking {
    val files = Files.walk(path)
    try files.iterator().asScala.toList.reverse.foreach(Files.deleteIfExists)
    finally files.close()
  })

  private def awaitUntil[A](action: IO[A])(check: A => Boolean): IO[A] =
    def loop: IO[A] = action.flatMap(value => if check(value) then IO.pure(value) else IO.sleep(10.millis) *> IO.defer(loop))
    loop.timeout(10.seconds)

  private def header(name: String, value: String): Header.Raw = Header.Raw(CIString(name), value)
  private def serve(app: HttpApp[IO]): Resource[IO, String] = EmberServerBuilder.default[IO]
    .withHost(ipv4"127.0.0.1").withPort(port"0").withHttpApp(app).build.map(s => s"http://127.0.0.1:${s.address.getPort}")
  private def sdk(service: HttpService): GraalCommandSdk = GraalCommandSdk(httpApp { HttpModule.routes(service) })
  private def call(sdk: GraalCommandSdk, request: HttpRequest): IO[Json] =
    sdk.call("http", JsonModel[HttpRequest].encoder(request))
  private def http(sdk: GraalCommandSdk, request: HttpRequest): IO[HttpResponse] = call(sdk, request).flatMap { result =>
    assertEquals(result.hcursor.get[Int]("status"), Right(200), result.noSpaces)
    IO.fromEither(JsonModel[HttpResponse].decoder.decodeJson(result.hcursor.downField("body").focus.get))
  }
  private def bytes(response: HttpResponse): Array[Byte] = Base64.getDecoder.decode(response.bodyBase64)
  private def text(response: HttpResponse): String = new String(bytes(response), UTF_8)
  private def json(response: HttpResponse): Json = io.circe.parser.parse(text(response).stripPrefix("\ufeff")).toOption.get
  private def compress(bytes: Array[Byte], gzip: Boolean): Array[Byte] =
    val out = new ByteArrayOutputStream
    val encoder = if gzip then new GZIPOutputStream(out) else new DeflaterOutputStream(out)
    encoder.write(bytes)
    encoder.close()
    out.toByteArray
  private def run(manager: GraalManager, source: String): IO[Unit] = for
    submitted <- manager.submit(JavaScript.source(source), "5s", "10s")
    task <- manager.result(submitted.id)
  yield assertEquals(task.state, "succeeded", task.error.toString)

  private val echo = HttpApp[IO] { request => request.body.compile.to(Array).map { body =>
    val values = request.headers.headers.groupMap(_.name.toString.toLowerCase(java.util.Locale.ROOT))(_.value)
    val json = Json.obj("method" -> Json.fromString(request.method.name), "text" -> Json.fromString(new String(body, UTF_8)),
      "bytes" -> Json.fromValues(body.map(b => Json.fromInt(b & 0xff))),
      "headers" -> Json.fromFields(values.map((k, v) => k -> Json.fromString(v.mkString(", ")))))
    Response[IO](Status.Ok).withEntity(json.noSpaces).putHeaders(header("Content-Type", "application/json"), header("X-Reply", "yes"))
  } }

  test("the declared command preserves UTF-8, binary bodies, response metadata and request framing over HTTP") {
    (serve(echo), HttpService.resource()).tupled.use { (url, service) =>
      val commands = sdk(service)
      for
        response <- http(commands, HttpRequest(s"$url/echo?x=1", "post", Map("X-Test" -> "value"), Some("中文🙂")))
        _ = assertEquals((response.status, response.statusText, response.ok, response.redirected, response.url),
          (200, "OK", true, false, s"$url/echo?x=1"))
        _ = assertEquals(response.headers("x-reply"), "yes")
        _ = assertEquals(response.setCookies, Nil)
        first = json(response).hcursor
        _ = assertEquals(first.get[String]("text"), Right("中文🙂"))
        _ = assertEquals(first.get[String]("method"), Right("POST"))
        _ = assertEquals(first.downField("headers").get[String]("x-test"), Right("value"))
        _ = assertEquals(first.downField("headers").get[String]("content-type"), Right("text/plain;charset=UTF-8"))
        binary <- http(commands, HttpRequest(url, "PUT", Map("x-duplicate" -> "one", "X-Duplicate" -> "two",
          "Content-Length" -> "999", "Transfer-Encoding" -> "chunked"), Some("AH+A/w=="), BodyEncoding.base64))
        data = json(binary).hcursor
        _ = assertEquals(data.get[List[Int]]("bytes"), Right(List(0, 127, 128, 255)))
        _ = assertEquals(data.downField("headers").get[String]("x-duplicate").map(_.split(", ").toSet), Right(Set("one", "two")))
        _ = assertEquals(data.downField("headers").get[String]("content-length"), Right("4"))
        _ = assert(!data.downField("headers").downField("content-type").succeeded)
        _ = assert(!data.downField("headers").downField("transfer-encoding").succeeded)
        reused <- http(commands, HttpRequest(url, headers = response.headers))
      yield assertEquals(json(reused).hcursor.downField("headers").get[String]("x-reply"), Right("yes"))
    }
  }

  test("redirects resolve relative URLs, rewrite POST, retain 307 bodies, strip cross-origin credentials and reject loops") {
    serve(echo).use { target =>
      val app = HttpApp[IO] { request => request.uri.path.renderString match
        case "/post" => request.body.compile.drain.as(Response[IO](Status.Found).putHeaders(header("Location", "./echo")))
        case "/keep" => request.body.compile.drain.as(Response[IO](Status.TemporaryRedirect).putHeaders(header("Location", "/echo")))
        case "/cross" => request.body.compile.drain.as(Response[IO](Status.Found).putHeaders(header("Location", target)))
        case "/loop" => request.body.compile.drain.as(Response[IO](Status.Found).putHeaders(header("Location", "/loop")))
        case _ => echo(request)
      }
      (serve(app), HttpService.resource()).tupled.use { (url, service) =>
        val commands = sdk(service)
        for
          post <- http(commands, HttpRequest(s"$url/post", "POST", Map("Content-Type" -> "application/json"), Some("data")))
          _ = assert(post.redirected)
          _ = assertEquals(post.url, s"$url/echo")
          _ = assertEquals(json(post).hcursor.get[String]("method"), Right("GET"))
          _ = assertEquals(json(post).hcursor.get[String]("text"), Right(""))
          _ = assert(!json(post).hcursor.downField("headers").downField("content-type").succeeded)
          kept <- http(commands, HttpRequest(s"$url/keep", "POST", body = Some("keep")))
          _ = assertEquals(json(kept).hcursor.get[String]("method"), Right("POST"))
          _ = assertEquals(json(kept).hcursor.get[String]("text"), Right("keep"))
          cross <- http(commands, HttpRequest(s"$url/cross", headers = Map("Authorization" -> "Bearer secret", "Cookie" -> "a=b", "X-Keep" -> "safe")))
          headers = json(cross).hcursor.downField("headers")
          _ = assert(!headers.downField("authorization").succeeded && !headers.downField("cookie").succeeded)
          _ = assertEquals(headers.get[String]("x-keep"), Right("safe"))
          loop <- call(commands, HttpRequest(s"$url/loop"))
        yield
          assertEquals(loop.hcursor.get[Int]("status"), Right(400))
          assert(loop.hcursor.downField("body").get[String]("message").toOption.get.contains("20 redirects"))
      }
    }
  }

  test("HTTP errors and empty responses remain data, gzip/deflate decode, and binary bytes are preserved") {
    def compressed(gzip: Boolean): Array[Byte] = compress("\ufeff{\"text\":\"中文\"}".getBytes(UTF_8), gzip)
    val app = HttpApp[IO] { request => IO.pure(request.uri.path.renderString match
      case "/missing" => Response[IO](Status.NotFound).withEntity("missing")
      case "/empty" => Response[IO](Status.NoContent)
      case "/binary" => Response[IO](Status.Ok).withBodyStream(Stream.chunk(Chunk.array(Array[Byte](0, 127, -128, -1))))
      case path => Response[IO](Status.Ok).withBodyStream(Stream.chunk(Chunk.array(compressed(path == "/gzip"))))
        .putHeaders(header("Content-Encoding", if path == "/gzip" then "gzip" else "deflate"))) }
    (serve(app), HttpService.resource()).tupled.use { (url, service) =>
      val commands = sdk(service)
      for
        missing <- http(commands, HttpRequest(s"$url/missing"))
        _ = assertEquals((missing.status, missing.ok, text(missing)), (404, false, "missing"))
        empty <- http(commands, HttpRequest(s"$url/empty"))
        _ = assertEquals((empty.status, empty.bodyBase64), (204, ""))
        _ <- List("gzip", "deflate").traverse_ { encoding => http(commands, HttpRequest(s"$url/$encoding")).map { response =>
          assertEquals(json(response).hcursor.get[String]("text"), Right("中文"))
          assertEquals(response.headers("content-encoding"), encoding)
        } }
        binary <- http(commands, HttpRequest(s"$url/binary"))
        _ = assertEquals(bytes(binary).toVector, Vector[Byte](0, 127, -128, -1))
        head <- http(commands, HttpRequest(s"$url/gzip", "HEAD"))
      yield assertEquals(head.bodyBase64, "")
    }
  }

  test("content-coding lists and repeated headers decode in reverse order over HTTP") {
    val plain = "中文🙂 layered response".getBytes(UTF_8)
    val gzip = compress(plain, gzip = true)
    val deflate = compress(plain, gzip = false)
    val cases = List(
      (compress(gzip, gzip = true), List("gzip, gzip")),
      (compress(gzip, gzip = true), List("gzip", "gzip")),
      (compress(gzip, gzip = false), List(" GZip , DEFLATE ")),
      (compress(deflate, gzip = true), List("deflate", "gzip")),
      (compress(compress(gzip, gzip = false), gzip = true), List("gzip, deflate", "x-gzip"))
    )
    val app = HttpApp[IO] { request =>
      val (encoded, encodings) = cases(request.uri.path.renderString.drop(1).toInt)
      IO.pure(Response[IO](Status.Ok).withBodyStream(Stream.chunk(Chunk.array(encoded)))
        .withHeaders(org.http4s.Headers(encodings.map(header("Content-Encoding", _)))))
    }
    (serve(app), HttpService.resource()).tupled.use { (url, service) =>
      val commands = sdk(service)
      cases.indices.toList.traverse_ { index =>
        http(commands, HttpRequest(s"$url/$index")).map { response =>
          assertEquals(bytes(response).toVector, plain.toVector, s"case $index")
        }
      }
    }
  }

  test("layered decoding handles multi-MiB payloads, surfaces corrupt streams, and leaves unsupported chains intact") {
    val largePayload = Array.fill[Byte](2 * 1024 * 1024)(65)
    val large = compress(compress(largePayload, gzip = true), gzip = false)
    val opaque = Array[Byte](0, 127, -128, -1)
    Ref.of[IO, Int](0).flatMap { active =>
      val client = Client[IO](request =>
        val (body, encodings) = request.uri.path.renderString match
          case "/large" => (large, List("gzip", "deflate"))
          case "/broken" => (compress(opaque, gzip = true), List("deflate, gzip"))
          case "/unknown-list" => (opaque, List("gzip, br"))
          case _ => (opaque, List("gzip", "br"))
        Resource.make(active.update(_ + 1))(_ => active.update(_ - 1)).as(
          Response[IO](Status.Ok).withBodyStream(Stream.chunk(Chunk.array(body)))
            .withHeaders(org.http4s.Headers(encodings.map(header("Content-Encoding", _)))))
      )
      val commands = sdk(new HttpService(client))
      for
        decodedLarge <- http(commands, HttpRequest("http://example.com/large"))
        _ = assertEquals(bytes(decodedLarge).length, largePayload.length)
        broken <- call(commands, HttpRequest("http://example.com/broken"))
        _ = assertEquals(broken.hcursor.get[Int]("status"), Right(400))
        _ <- List("unknown-list", "unknown-fields").traverse_ { path =>
          http(commands, HttpRequest(s"http://example.com/$path")).map { response =>
            assertEquals(bytes(response).toVector, opaque.toVector)
            assertEquals(response.headers("content-encoding"), "gzip, br")
          }
        }
        count <- active.get
      yield assertEquals(count, 0)
    }
  }

  test("setCookies preserves response order and comma-containing values through HTTP and GraalJS") {
    val cookies = List("session=first; Expires=Wed, 21 Oct 2037 07:28:00 GMT; Path=/; HttpOnly",
      "session=second; Path=/api; SameSite=Lax", "other=value; extension=a, b=c")
    val app = HttpApp[IO] { request => request.bodyText.compile.string.map { body =>
      Response[IO](Status.Ok).withEntity(body).putHeaders(
        header("Set-Cookie", cookies(0)), header("set-cookie", cookies(1)), header("sEt-CoOkIe", cookies(2)),
        header("X-Value", "one"), header("x-value", "two"))
    } }
    (serve(app), HttpService.resource()).tupled.use { (url, service) =>
      val commands = sdk(service)
      for
        response <- http(commands, HttpRequest(url))
        _ = assertEquals(response.setCookies, cookies)
        _ = assertEquals(response.headers("set-cookie"), cookies.mkString(", "))
        _ = assertEquals(response.headers("x-value"), "one, two")
        _ <- temporary.use { home => GraalManager.resource(home, IO.pure(commands), fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig())).use { manager => run(manager, s"""
          const result = await tools.http({url: "$url", method: "POST", body: "hello"});
          if (result.body.bodyBase64 !== "aGVsbG8=") throw Error("body-only command input");
          const expected = ${Json.fromValues(cookies.map(Json.fromString)).noSpaces};
          if (JSON.stringify(result.body.setCookies) !== JSON.stringify(expected)) throw Error("cookie boundaries");
        """) } }
      yield ()
    }
  }

  test("command validation and network failures have structured errors") {
    val client = Client[IO](_ => Resource.eval(IO.raiseError(new java.io.IOException("connection failed"))))
    val commands = sdk(new HttpService(client))
    val invalid = List(HttpRequest("relative"), HttpRequest("file:///tmp/file"), HttpRequest("ftp://example.com"),
      HttpRequest("http://user:pass@example.com"), HttpRequest("http://example.com", body = Some("")),
      HttpRequest("http://example.com", "CONNECT"), HttpRequest("http://example.com", headers = Map("bad name" -> "x")),
      HttpRequest("http://example.com", headers = Map("x-bad" -> "injected\r\nheader")),
      HttpRequest("http://example.com", "POST", body = Some("!"), bodyEncoding = BodyEncoding.base64), HttpRequest("http://example.com"))
    invalid.traverse_ { request => call(commands, request).map { result =>
      assertEquals(result.hcursor.get[Int]("status"), Right(400))
      assertEquals(result.hcursor.downField("body").get[String]("name"), Right("TypeError"))
    } }
  }

  test("multi-MiB requests/responses pass through SDK and deadlines abort stalled mid-body chunked streams") {
    val largeBytes = Array.fill[Byte](1536 * 1024)(65)
    val resourceTest = Ref.of[IO, Int](0).flatMap { active =>
      val client = Client[IO](request => Resource.make(active.update(_ + 1))(_ => active.update(_ - 1)).as(
        Response[IO](Status.Ok).withBodyStream(request.uri.path.renderString match
          case "/large" => Stream.chunk(Chunk.array(largeBytes))
          case "/echo-len" => Stream.eval(request.body.compile.count.map(n => Chunk.array(n.toString.getBytes(UTF_8)))).unchunks
          case _ => Stream.eval(IO.never[Byte]))))
      val commands = sdk(new HttpService(client, 150.millis))
      for
        large <- http(commands, HttpRequest("http://example.com/large"))
        _ = assertEquals(bytes(large).length, largeBytes.length)
        posted <- http(commands, HttpRequest("http://example.com/echo-len", "POST", body = Some("x" * (1536 * 1024))))
        _ = assertEquals(text(posted), (1536 * 1024).toString)
        slow <- call(commands, HttpRequest("http://example.com/slow"))
        _ = assertEquals(slow.hcursor.get[Int]("status"), Right(504))
        count <- active.get
      yield assertEquals(count, 0)
    }

    // Real TCP mid-body chunked stall over JdkHttp.fromJdkClient: sends 200 + partial chunk, then hangs without closing
    val stalledJdkTest = Resource.make(IO.blocking {
      val latch = new java.util.concurrent.CountDownLatch(1)
      val server = com.sun.net.httpserver.HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0)
      server.setExecutor(java.util.concurrent.Executors.newCachedThreadPool())
      server.createContext("/stall", exchange => {
        exchange.sendResponseHeaders(200, 0L) // chunked transfer
        val os = exchange.getResponseBody
        os.write("partial-chunk".getBytes(UTF_8))
        os.flush()
        val _ = latch.await(5, java.util.concurrent.TimeUnit.SECONDS)
      })
      server.start()
      (server, latch)
    }) { (server, latch) =>
      IO.blocking {
        latch.countDown()
        server.stop(0)
      }
    }.use { (server, _) =>
      JdkHttp.http4sClientResource().use { jdkClient =>
        val commands = sdk(new HttpService(jdkClient, 250.millis))
        val port = server.getAddress.getPort
        call(commands, HttpRequest(s"http://127.0.0.1:$port/stall")).timeout(3.seconds).map { stalled =>
          assertEquals(stalled.hcursor.get[Int]("status"), Right(504), stalled.noSpaces)
        }
      }
    }

    resourceTest *> stalledJdkTest
  }

  test("the generic GraalJS SDK runs >64 http calls concurrently with other commands and cancels unawaited IO") {
    for
      arrivals <- Ref.of[IO, Int](0)
      active <- Ref.of[IO, Int](0)
      waitEntered <- Ref.of[IO, Int](0)
      ready <- Deferred[IO, Unit]
      allWaiting <- Deferred[IO, Unit]
      arrive = arrivals.updateAndGet(_ + 1).flatMap(n => (if n == 2 then ready.complete(()).void else IO.unit) *> ready.get)
      client = Client[IO](request => Resource.make(active.update(_ + 1))(_ => active.update(_ - 1)).evalMap { _ =>
        request.uri.path.renderString match
          case "/arrive" => arrive.as(Response[IO](Status.Ok).withEntity("http"))
          case "/fast" => IO.pure(Response[IO](Status.Ok).withEntity("ok"))
          case _ =>
            waitEntered.updateAndGet(_ + 1).flatMap(n => if n == 40 then allWaiting.complete(()).void else IO.unit) *> IO.never[Response[IO]]
      })
      app = httpApp {
        HttpModule.routes(new HttpService(client))
        command[String]("arrive") { handle { arrive.as("tool") } }
        command[Unit]("wait") { handle { IO.never[Unit] } }
        command[Unit]("awaitWaiting") { handle { allWaiting.get } }
      }
      _ <- temporary.use { home => GraalManager.resource(home, IO.pure(GraalCommandSdk(app)), fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig())).use { manager =>
        run(manager, """
          if (typeof http !== "undefined") throw Error("unexpected business-specific global");
          const promise = tools.http({url:"http://example.com/arrive"});
          if (!(promise instanceof Promise)) throw Error("not a native Promise");
          const results = await Promise.all([promise, tools.arrive()]);
          if (results[0].body.bodyBase64 !== "aHR0cA==" || results[1].body !== "tool") throw Error("concurrency");
          const fanout = await Promise.all(Array.from({length:80}, () => tools.http({url:"http://example.com/fast"})));
          if (fanout.length !== 80 || fanout.some(r => r.body.bodyBase64 !== "b2s=")) throw Error("fanout > 64 failed");
          const pending = Array.from({length:80}, (_, i) => i % 2 ? tools.wait() : tools.http({url:"http://example.com/wait"}));
          if (pending.length !== 80) throw Error("pending dispatch");
          await tools.awaitWaiting();
        """) *> active.get.map(count => assertEquals(count, 0))
      } }
    yield ()
  }

  test("task cancellation and wall timeout wait for command HTTP finalizers") {
    for
      started <- Deferred[IO, Unit]
      finalizing <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      active <- Ref.of[IO, Int](0)
      client = Client[IO](_ => Resource.make(active.update(_ + 1) *> started.complete(()))(_ =>
        finalizing.complete(()) *> release.get *> active.update(_ - 1)).evalMap(_ => IO.never[Response[IO]]))
      commands = sdk(new HttpService(client))
      _ <- temporary.use { home => GraalManager.resource(home, IO.pure(commands), fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig())).use { manager => (for
        first <- manager.submit(JavaScript.source("await tools.http({url:'http://example.com/wait'});"), "5s", "10s")
        _ <- started.get.timeout(5.seconds)
        _ <- manager.cancel(first.id)
        _ <- finalizing.get.timeout(5.seconds)
        current <- manager.status(first.id)
        _ = assertEquals(current.state, "cancelling")
        _ <- release.complete(())
        done <- awaitUntil(manager.status(first.id))(_.terminal)
        _ = assertEquals(done.state, "cancelled")
        timed <- manager.submit(JavaScript.source("await tools.http({url:'http://example.com/wait'});"), "5s", "150ms")
        timeout <- awaitUntil(manager.status(timed.id))(_.terminal)
        _ = assertEquals(timeout.error.map(_.code), Some("timeout"))
        count <- active.get
      yield assertEquals(count, 0)).guarantee(release.complete(()).void) } }
    yield ()
  }

  test("exposeOn(graaljs) controls discovery and public routes while SDK calls retain validation and middleware") {
    for
      calls <- Ref.of[IO, Int](0)
      sent <- Ref.of[IO, Int](0)
      client = Client[IO](_ => Resource.eval(sent.update(_ + 1).as(Response[IO](Status.NotFound).withEntity("missing"))))
      app = httpApp {
        middleware { next => calls.update(_ + 1) *> next }
        HttpModule.routes(new HttpService(client))
      }
      document = io.circe.parser.parse(app.openApiJson).toOption.get
      _ = assertEquals(document.hcursor.downField("paths").downField("/http").downField("post").get[List[String]]("x-expose-on"), Right(List("graaljs")))
      commands = GraalCommandSdk(app)
      _ = assertEquals(commands.commands, Vector("http"))
      _ <- serve(app.httpApp).use { url => JdkHttp.http4sClientResource().use { external =>
        List(Method.GET, Method.POST, Method.HEAD, Method.OPTIONS).traverse_ { method =>
          external.run(Request[IO](method, Uri.unsafeFromString(s"$url/http"))).use(r => IO(assertEquals(r.status, Status.NotFound)))
        }
      } }
      before <- calls.get
      _ = assertEquals(before, 0)
      invalid <- commands.call("http", Json.obj("url" -> Json.fromInt(42)))
      _ = assertEquals(invalid.hcursor.get[Int]("status"), Right(400))
      _ <- temporary.use { home => GraalManager.resource(home, IO.pure(commands), fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig())).use { manager => run(manager, """
        if (typeof http !== "undefined" || typeof fetch !== "undefined") throw Error("unexpected business global");
        if (typeof tools.fetch !== "undefined") throw Error("unexpected legacy fetch command");
        const result = await tools.http({url:"http://example.com"});
        if (result.status !== 200 || result.body.status !== 404 || result.body.ok || result.body.bodyBase64 !== "bWlzc2luZw==") throw Error(JSON.stringify(result));
        for (const request of [{url:"relative"}, {url:"http://example.com", headers:{"bad name":"x"}},
          {url:"http://example.com", method:"POST", body:"!", bodyEncoding:"base64"}]) {
          try { await tools.http(request); throw Error("missing command validation"); }
          catch(e) { if (e.name !== "ApiError" || e.response.status !== 400) throw e; }
        }
      """) } }
      after <- calls.get
      executed <- sent.get
    yield
      assertEquals(after, 4)
      assertEquals(executed, 1)
  }

  test("the generic SDK omits commands excluded from the GraalJS catalog") {
    val hidden = httpApp { command[Unit]("http") { exposeOn(cli, codemode); handle { IO.unit } } }
    List(GraalCommandSdk.empty, GraalCommandSdk(hidden)).traverse_ { commands =>
      temporary.use { home => GraalManager.resource(home, IO.pure(commands), fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig())).use { manager =>
        run(manager, "if (typeof http !== 'undefined' || typeof tools.http !== 'undefined') throw Error('http exposure bypassed');")
      } }
    }
  }
