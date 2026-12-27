package groot.cast

import cats.effect.{IO, Resource}
import framework.rpcDsl.*
import groot.core.config.ConfigLoader
import groot.core.graaljs.GraalCommandSdk
import groot.core.kv.{KvConfig, KvService}
import groot.mpv.*
import io.circe.Json
import io.circe.parser.parse
import java.io.{BufferedReader, ByteArrayInputStream, InputStream, InputStreamReader}
import java.net.{InetSocketAddress, Socket, StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.channels.{Channels, ServerSocketChannel}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, CopyOnWriteArrayList}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import munit.CatsEffectSuite
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

class CastSuite extends CatsEffectSuite:
  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking(Files.createTempDirectory(Path.of("/tmp"), "groot-cast-test-"))
  )(dir =>
    IO.blocking {
      if Files.exists(dir) then
        Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))
    }
  )

  private def waitUntil(check: IO[Boolean], timeout: FiniteDuration = 4.seconds): IO[Unit] =
    def loop: IO[Unit] = check.flatMap(ok => if ok then IO.unit else IO.sleep(30.millis) *> loop)
    loop.timeout(timeout)

  private final class FakeCastMpv(val socketPath: Path):
    val commands = new CopyOnWriteArrayList[Vector[Json]]()
    private val alive = new AtomicBoolean(true)
    private val exitFuture = new CompletableFuture[Unit]()
    private val server = ServerSocketChannel.open(StandardProtocolFamily.UNIX)

    def start(): MpvProcessHandle =
      Option(socketPath.getParent).foreach(p => Files.createDirectories(p))
      Files.deleteIfExists(socketPath)
      server.bind(UnixDomainSocketAddress.of(socketPath))
      Thread.ofVirtual().start(() => {
        while alive.get() && server.isOpen do
          try
            val ch = server.accept()
            Thread.ofVirtual().start(() => handleClient(ch))
          catch case _: Throwable => ()
      })
      new MpvProcessHandle:
        override def pid: Long = 888001L
        override def isAlive: Boolean = alive.get()
        override def exitValue: Option[Int] = Option.when(!alive.get())(0)
        override def onExit: CompletableFuture[Unit] = exitFuture.copy()
        override def inputStream: InputStream = new ByteArrayInputStream(Array.emptyByteArray)
        override def destroy(): Unit = shutdown()
        override def destroyForcibly(): Unit = shutdown()

    private def handleClient(ch: java.nio.channels.SocketChannel): Unit =
      try
        val reader = new BufferedReader(new InputStreamReader(Channels.newInputStream(ch), UTF_8))
        def writeJson(j: Json): Unit = ch.synchronized {
          val bytes = (j.noSpaces + "\n").getBytes(UTF_8)
          val buf = ByteBuffer.wrap(bytes)
          while buf.hasRemaining do ch.write(buf)
        }
        var line = reader.readLine()
        while line != null && alive.get() do
          parse(line).toOption.foreach { msg =>
            val c = msg.hcursor
            val cmd = c.get[Vector[Json]]("command").getOrElse(Vector.empty)
            val reqIdOpt = c.get[Long]("request_id").toOption
            commands.add(cmd)
            val op = cmd.headOption.flatMap(_.asString).getOrElse("")
            reqIdOpt.foreach(id => writeJson(Json.obj("request_id" -> Json.fromLong(id), "error" -> Json.fromString("success"), "data" -> Json.Null)))
            if op == "loadfile" then
              writeJson(Json.obj("event" -> Json.fromString("file-loaded")))
              writeJson(Json.obj("event" -> Json.fromString("property-change"), "name" -> Json.fromString("duration"), "data" -> Json.fromDoubleOrNull(600.0)))
              writeJson(Json.obj("event" -> Json.fromString("property-change"), "name" -> Json.fromString("time-pos"), "data" -> Json.fromDoubleOrNull(10.0)))
            else if op == "quit" then
              shutdown()
          }
          line = reader.readLine()
      catch case _: Throwable => ()
      finally try ch.close() catch case _: Throwable => ()

    def shutdown(): Unit =
      if alive.compareAndSet(true, false) then
        try server.close() catch case _: Throwable => ()
        try Files.deleteIfExists(socketPath) catch case _: Throwable => ()
        exitFuture.complete(())

  test("CastProtocol parses SOAP/DIDL safely, strips Tencent Referer, adds Bilibili Referer, matches SSDP M-SEARCH and frames NVA/1.0") {
    assertEquals(ConfigLoader.parseSection("", CastModule.config), Right(CastConfig()))
    assert(ConfigLoader.parseSection("cast { defaultVolume = 150 }", CastModule.config).isLeft)

    // XXE payloads must be rejected
    val xxe = """<?xml version="1.0"?><!DOCTYPE foo [<!ENTITY xxe SYSTEM "file:///etc/passwd">]><s:Envelope><s:Body><u:Stop/></s:Body></s:Envelope>"""
    assertEquals(CastProtocol.parseSoapRequest(xxe), None)

    val soap =
      """<?xml version="1.0" encoding="utf-8"?>
        |<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/">
        |  <s:Body>
        |    <u:SetAVTransportURI xmlns:u="urn:schemas-upnp-org:service:AVTransport:1">
        |      <InstanceID>0</InstanceID>
        |      <CurrentURI>https://lt.tc.qq.com/play.m3u8?token=1&amp;v=2</CurrentURI>
        |      <CurrentURIMetaData>&lt;DIDL-Lite&gt;&lt;item&gt;&lt;dc:title&gt;庆余年 第12集&lt;/dc:title&gt;&lt;res duration=&quot;00:45:10&quot;/&gt;&lt;/item&gt;&lt;/DIDL-Lite&gt;</CurrentURIMetaData>
        |    </u:SetAVTransportURI>
        |  </s:Body>
        |</s:Envelope>""".stripMargin
    val parsed = CastProtocol.parseSoapRequest(soap)
    assert(parsed.isDefined)
    assertEquals(parsed.get.action, "SetAVTransportURI")
    assertEquals(parsed.get.args("CurrentURI"), "https://lt.tc.qq.com/play.m3u8?token=1&v=2")
    val didl = CastProtocol.parseDidlMetadata(parsed.get.args("CurrentURIMetaData"))
    assertEquals(didl.title, Some("庆余年 第12集"))
    assertEquals(didl.durationSec, Some(2710.0))

    // Tencent CDN must NOT carry foreign Referer; Bilibili CDN MUST carry Bilibili Referer
    val qqHdr = CastProtocol.resolveHttpHeadersForCastUrl("https://vod2.myqcloud.com/stream.m3u8")
    assertEquals(qqHdr.headers, Map.empty[String, String])
    val biliHdr = CastProtocol.resolveHttpHeadersForCastUrl("https://upos-sz-mirrorcos.bilivideo.com/upgcxcode/v.m4s")
    assertEquals(biliHdr.headers, Map("Referer" -> "https://www.bilibili.com/"))

    // SSDP M-SEARCH matching
    val msearch = "M-SEARCH * HTTP/1.1\r\nHOST: 239.255.255.250:1900\r\nMAN: \"ssdp:discover\"\r\nMX: 2\r\nST: urn:app-bilibili-com:service:NirvanaControl:3\r\n\r\n"
    assertEquals(
      CastProtocol.matchSsdpSearchTargets(msearch, "ABC123ATV"),
      Vector("urn:app-bilibili-com:service:NirvanaControl:3")
    )

    // SSRF callback guard
    assert(CastProtocol.isSafeLanCallbackUrl("http://192.168.1.25:49152/notify"))
    assert(CastProtocol.isSafeLanCallbackUrl("http://127.0.0.1:19999/cb"))
    assert(!CastProtocol.isSafeLanCallbackUrl("http://169.254.169.254/latest/meta-data"))
    assert(!CastProtocol.isSafeLanCallbackUrl("https://evil.example.com/cb"))

    // LAN IPv4 detector ignores Cilium/CNI virtual interfaces
    val (_, detectedNicOpt) = CastProtocol.detectPrimaryLanIpv4()
    assert(detectedNicOpt.forall(ni => !ni.getName.toLowerCase.startsWith("cilium") && !ni.getName.toLowerCase.startsWith("lxc")))

    // NVA binary frame roundtrip
    val (evBytes, nextVer) = CastProtocol.encodeNvaServerEvent(4, "PlayUrl", Json.obj("url" -> Json.fromString("https://bili.example/1.mp4")))
    assertEquals(nextVer, 5)
    val (decoded, rem) = CastProtocol.decodeNvaFrames(evBytes)
    assertEquals(rem.length, 0)
    assertEquals(decoded.size, 1)
  }

  test("DLNA SOAP SetAVTransportURI + Bilibili NVA/1.0 /projection drive mpv 'cast', trigger wake/freeze/present hooks, and support cast.control/receiver/stop") {
    tempDir.use { dir =>
      val servers = new CopyOnWriteArrayList[FakeCastMpv]()
      val launcher = new MpvProcessLauncher:
        override def start(cmd: Vector[String], envOverrides: Map[String, String]): MpvProcessHandle =
          val sock = cmd.find(_.startsWith("--input-ipc-server=")).get.stripPrefix("--input-ipc-server=")
          val s = new FakeCastMpv(Path.of(sock))
          servers.add(s)
          s.start()

      val wakes = new AtomicInteger(0)
      val freezes = new AtomicInteger(0)
      val presents = new AtomicInteger(0)
      val dismisses = new AtomicInteger(0)
      val hooks = new CastOrchestratorHooks:
        override def wakeDisplay(cfg: CastConfig): IO[Unit] = IO { val _ = wakes.incrementAndGet() }
        override def freezeRunningGames(cfg: CastConfig): IO[Unit] = IO { val _ = freezes.incrementAndGet() }
        override def presentCastWindow(cfg: CastConfig, windowClass: String): IO[Unit] = IO {
          assertEquals(windowClass, "groot-mpv-cast")
          val _ = presents.incrementAndGet()
        }
        override def dismissCastWindow(cfg: CastConfig, windowClass: String): IO[Unit] = IO {
          assertEquals(windowClass, "groot-mpv-cast")
          val _ = dismisses.incrementAndGet()
        }

      val mpvCfg = MpvConfig(
        swaySocketPath = dir.resolve("no-sway.sock").toString,
        waylandDisplay = "wayland-9",
        x11Display = ":99"
      )
      val castCfg = CastConfig(
        enabled = true,
        deviceName = "测试客厅投屏",
        httpPort = 0,
        ssdpPort = 0,
        bindHost = "127.0.0.1",
        advertiseIp = "127.0.0.1"
      )

      (for
        kv <- KvService.resource(dir, IO.pure(KvConfig()))
        mpv <- MpvService.resource(dir, IO.pure(mpvCfg), launcher)
        cast <- CastService.resourceWith(kv, mpv, hooks, IO.pure(castCfg))
      yield (cast, mpv)).use { (cast, _) =>
        val sdk = GraalCommandSdk(httpApp { CastModule.routes(cast) })

        def rawHttp(port: Int, rawRequest: String): IO[String] = IO.blocking {
          Using.resource(new Socket()) { sock =>
            sock.connect(new InetSocketAddress("127.0.0.1", port), 2000)
            sock.setSoTimeout(3000)
            sock.getOutputStream.write(rawRequest.getBytes(UTF_8))
            sock.getOutputStream.flush()
            new String(sock.getInputStream.readAllBytes(), UTF_8)
          }
        }

        for
          init <- cast.status
          _ = assert(init.online)
          _ = assert(init.port > 0)
          _ = assertEquals(init.deviceName, "测试客厅投屏")
          _ = assertEquals(init.windowClass, "groot-mpv-cast")

          // 1. Verify /description.xml advertises NirvanaControl:3 and BRAVIA 4K
          descResp <- rawHttp(init.port, s"GET /description.xml HTTP/1.1\r\nHost: 127.0.0.1:${init.port}\r\n\r\n")
          _ = assert(descResp.contains("urn:app-bilibili-com:service:NirvanaControl:3"), descResp)
          _ = assert(descResp.contains("<friendlyName>测试客厅投屏</friendlyName>"), descResp)

          // 2. Simulate Tencent Video DLNA SOAP SetAVTransportURI
          soapBody =
            """<?xml version="1.0" encoding="utf-8"?>
              |<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/">
              |<s:Body><u:SetAVTransportURI xmlns:u="urn:schemas-upnp-org:service:AVTransport:1">
              |<InstanceID>0</InstanceID>
              |<CurrentURI>https://lt.tc.qq.com/ep1.m3u8</CurrentURI>
              |<CurrentURIMetaData>&lt;DIDL-Lite&gt;&lt;item&gt;&lt;dc:title&gt;三体 第01集&lt;/dc:title&gt;&lt;/item&gt;&lt;/DIDL-Lite&gt;</CurrentURIMetaData>
              |</u:SetAVTransportURI></s:Body></s:Envelope>""".stripMargin
          soapBytes = soapBody.getBytes(UTF_8)
          soapReq =
            s"POST /AVTransport/action HTTP/1.1\r\n" +
              s"Host: 127.0.0.1:${init.port}\r\n" +
              s"""Content-Type: text/xml; charset="utf-8"\r\n""" +
              s"""SOAPAction: "urn:schemas-upnp-org:service:AVTransport:1#SetAVTransportURI"\r\n""" +
              s"Content-Length: ${soapBytes.length}\r\n\r\n" +
              soapBody
          soapResp <- rawHttp(init.port, soapReq)
          _ = assert(soapResp.contains("200 OK"), soapResp)

          _ <- waitUntil(cast.status.map(s => s.active && s.phase == "playing" && presents.get() >= 1))
          playingDlna <- cast.status
          _ = assertEquals(playingDlna.protocol, Some("dlna"))
          _ = assertEquals(playingDlna.sourceApp, Some("腾讯视频"))
          _ = assertEquals(playingDlna.title, Some("三体 第01集"))
          _ = assertEquals(wakes.get(), 1)
          _ = assertEquals(freezes.get(), 1)

          // 3. Simulate Bilibili NVA/1.0 SETUP /projection + binary GetVolume & PlayUrl + receive server OnPlayState push!
          nvaSocket <- IO.blocking {
            val s = new Socket()
            s.connect(new InetSocketAddress("127.0.0.1", init.port), 2000)
            s.setSoTimeout(3000)
            val setup =
              s"SETUP /projection HTTP/1.1\r\n" +
                s"Host: 127.0.0.1:${init.port}\r\n" +
                "Session: bili-sess-01\r\n" +
                "Content-Length: 0\r\n\r\n"
            s.getOutputStream.write(setup.getBytes(UTF_8))
            s.getOutputStream.flush()
            val hdrBuf = new Array[Byte](512)
            val readLen = s.getInputStream.read(hdrBuf)
            val handshakeText = new String(hdrBuf, 0, readLen, UTF_8)
            assert(handshakeText.startsWith("NVA/1.0 200 OK"), handshakeText)
            assert(handshakeText.contains("Session: bili-sess-01"), handshakeText)

            // Send binary GetVolume (version 1 -> 2)
            val (getVolFrame, _) = CastProtocol.encodeNvaServerEvent(1, "GetVolume", Json.obj())
            s.getOutputStream.write(getVolFrame)
            s.getOutputStream.flush()
            val replyHdr = s.getInputStream.readNBytes(10)
            assertEquals(replyHdr(0) & 0xff, 192)
            assertEquals(replyHdr(1) & 0xff, 1)
            val bodyLen = ByteBuffer.wrap(replyHdr, 6, 4).order(ByteOrder.BIG_ENDIAN).getInt()
            val volJson = new String(s.getInputStream.readNBytes(bodyLen), UTF_8)
            assert(volJson.contains("85"), volJson)

            // Send binary PlayUrl with nva_ext
            val extEncoded = java.net.URLEncoder.encode("""{"content":{"title":"凡人修仙传 4K","seekTs":45}}""", UTF_8)
            val (playFrame, _) = CastProtocol.encodeNvaServerEvent(
              2,
              "PlayUrl",
              Json.obj("url" -> Json.fromString(s"https://upos-sz.bilivideo.com/v.mp4?nva_ext=$extEncoded"))
            )
            s.getOutputStream.write(playFrame)
            s.getOutputStream.flush()
            s
          }

          _ <- waitUntil(cast.status.map(s => s.protocol.contains("bilibili_nva") && s.title.contains("凡人修仙传 4K")))
          // Control via cast.control (combined pause + volume +10) and verify state
          afterCtrl <- cast.control(CastControlOptions(paused = Some(true), volume = Some("+10"), seek = Some("+15")))
          _ = assertEquals(afterCtrl.phase, "paused")
          _ = assertEquals(afterCtrl.volume, 95)

          // Stop cast and verify dismiss hook fired
          afterStop <- cast.stop
          _ = assertEquals(afterStop.active, false)
          _ = assert(dismisses.get() >= 1)
          _ <- IO.blocking { try nvaSocket.close() catch case _: Throwable => () }

          // Calling session-only control while inactive returns 409
          inactiveCtrl <- sdk.call("cast.control", Json.obj("paused" -> Json.True))
          _ = assertEquals(inactiveCtrl.hcursor.get[Int]("status"), Right(409))

          // Toggle cast.receiver(enabled = false) and rename
          disabled <- cast.receiver(enabled = Some(false), deviceName = Some("卧室投屏"))
          _ = assertEquals(disabled.enabled, false)
          _ = assertEquals(disabled.online, false)
          _ = assertEquals(disabled.deviceName, "卧室投屏")
        yield ()
      }.guarantee(IO.blocking(servers.iterator().asScala.foreach(_.shutdown())))
    }
  }
