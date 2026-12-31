package groot.singbox

import cats.effect.{IO, Ref, Resource}
import framework.rpc.PlainText
import framework.rpcDsl.*
import fs2.Stream
import groot.core.config.ConfigLoader
import groot.core.graaljs.GraalCommandSdk
import groot.core.kv.{KvConfig, KvService}
import groot.core.shell.{ShellConfig, ShellEnvironment, ShellKind, ShellRequest, ShellResult, ShellService}
import io.circe.Json
import io.circe.parser.parse
import io.swagger.v3.parser.OpenAPIV3Parser
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import munit.CatsEffectSuite
import org.http4s.{HttpApp, Method, Request, Response, Status, Uri}
import org.http4s.client.Client
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

class SingboxSuite extends CatsEffectSuite:

  private val sampleSingboxSubJson =
    """{
      |  "outbounds": [
      |    {"type": "selector", "tag": "节点选择", "outbounds": ["自动选择", "🇭🇰 香港 01"]},
      |    {"type": "urltest", "tag": "自动选择", "outbounds": ["🇭🇰 香港 01"]},
      |    {"type": "direct", "tag": "direct"},
      |    {"type": "hysteria2", "tag": "剩余流量：398 GB", "server": "info.example.com", "server_port": 443, "password": "pw"},
      |    {"type": "hysteria2", "tag": "🇭🇰 香港 01", "server": "hk1.example.com", "server_port": 443, "password": "pw1", "tls": {"enabled": true}},
      |    {"type": "trojan", "tag": "🇯🇵 日本 02", "server": "jp2.example.com", "server_port": 443, "password": "pw2", "tls": {"enabled": true}},
      |    {"type": "trojan", "tag": "🇰🇷 韩国 家宽", "server": "kr.example.com", "server_port": 443, "password": "pw3", "tls": {"enabled": true}}
      |  ]
      |}""".stripMargin

  private val sampleClashSubYaml =
    """proxies:
      |  - { name: "套餐到期：长期有效", type: hysteria2, server: info.example.com, port: 443, password: pw }
      |  - { name: "🇺🇸 美国 01", type: trojan, server: us1.example.com, port: 8443, password: pw4, sni: us1.example.com, skip-cert-verify: false, udp: true }
      |  - { name: "🇨🇭 瑞士 家宽", type: anytls, server: ch.example.com, port: 443, password: pw5, sni: ch.example.com, alpn: [h2, http/1.1], client-fingerprint: chrome }
      |""".stripMargin

  private def tempDir: Resource[IO, Path] = Resource.make(
    IO.blocking {
      val base = Path.of("/tmp/opencode")
      Files.createDirectories(base)
      Files.createTempDirectory(base, "singbox-suite-")
    }
  )(dir => IO.blocking {
    Using.resource(Files.walk(dir))(_.iterator().asScala.toList.reverse.foreach(Files.deleteIfExists))
  })

  private final class Harness(
      val service: SingboxService,
      val kv: KvService,
      val subFailRef: Ref[IO, Boolean],
      val reloadCount: Ref[IO, Int],
      val selectedNode: Ref[IO, String],
      val activeSecret: Ref[IO, String],
      val configPath: Path
  )

  private def buildHarness(root: Path, maxBackups: Int = 2): IO[Harness] =
    for
      subFailRef <- Ref.of[IO, Boolean](false)
      reloadCount <- Ref.of[IO, Int](0)
      selectedNode <- Ref.of[IO, String]("🇰🇷 韩国 家宽")
      activeSecret <- Ref.of[IO, String]("sb-secret")
      binDir <- IO.blocking {
        val bin = root.resolve("bin")
        val etc = root.resolve("etc/sing-box")
        val dataDir = root.resolve("var/lib/sing-box")
        Files.createDirectories(bin)
        Files.createDirectories(etc)
        Files.createDirectories(dataDir)
        val stateFile = root.resolve("service-state")
        Files.writeString(stateFile, "active", UTF_8)

        def writeExec(name: String, body: String): Path =
          val file = bin.resolve(name)
          Files.writeString(file, body, UTF_8)
          Files.setPosixFilePermissions(file, PosixFilePermissions.fromString("rwxr-xr-x"))
          file

        writeExec(
          "sudo",
          """#!/usr/bin/env bash
            |set -euo pipefail
            |if [ "${1:-}" = "-n" ]; then shift; fi
            |if [ "${1:-}" = "install" ]; then
            |  shift
            |  args=()
            |  while [ $# -gt 0 ]; do
            |    case "$1" in
            |      -o|-g) shift 2 ;;
            |      *) args+=("$1"); shift ;;
            |    esac
            |  done
            |  exec install "${args[@]}"
            |fi
            |exec "$@"
            |""".stripMargin
        )

        writeExec(
          "sing-box",
          """#!/usr/bin/env bash
            |set -euo pipefail
            |cmd="${1:-}"
            |shift || true
            |cfg=""
            |while [ $# -gt 0 ]; do
            |  case "$1" in
            |    -c) cfg="$2"; shift 2 ;;
            |    -D) shift 2 ;;
            |    *) shift ;;
            |  esac
            |done
            |if [ "$cmd" != "check" ] || [ -z "$cfg" ]; then
            |  echo "unexpected sing-box invocation" >&2
            |  exit 2
            |fi
            |if grep -q "BROKEN_SINGBOX" "$cfg"; then
            |  echo "FATAL[0000] decode config: unknown field BROKEN_SINGBOX" >&2
            |  exit 1
            |fi
            |exit 0
            |""".stripMargin
        )

        writeExec(
          "systemctl",
          s"""#!/usr/bin/env bash
             |set -euo pipefail
             |state_file="${stateFile.toString}"
             |reload_file="${root.resolve("reload-count").toString}"
             |cmd="$${1:-}"
             |case "$$cmd" in
             |  show)
             |    st=$$(cat "$$state_file")
             |    sub="running"
             |    pid="5150"
             |    if [ "$$st" != "active" ]; then sub="dead"; pid="0"; fi
             |    printf 'ActiveState=%s\\nSubState=%s\\nUnitFileState=enabled\\nMainPID=%s\\nActiveEnterTimestamp=Wed 2026-12-30 09:00:00 UTC\\nMemoryCurrent=33554432\\n' "$$st" "$$sub" "$$pid"
             |    ;;
             |  is-active)
             |    st=$$(cat "$$state_file")
             |    printf '%s\\n' "$$st"
             |    [ "$$st" = "active" ]
             |    ;;
             |  reload)
             |    st=$$(cat "$$state_file")
             |    [ "$$st" = "active" ] || exit 1
             |    cnt=0
             |    if [ -f "$$reload_file" ]; then cnt=$$(cat "$$reload_file"); fi
             |    printf '%d' $$((cnt + 1)) > "$$reload_file"
             |    ;;
             |  start|restart)
             |    printf 'active' > "$$state_file"
             |    ;;
             |  stop)
             |    printf 'inactive' > "$$state_file"
             |    ;;
             |  *)
             |    exit 2
             |    ;;
             |esac
             |""".stripMargin
        )

        writeExec(
          "journalctl",
          """#!/usr/bin/env bash
            |set -euo pipefail
            |printf 'Dec 30 09:00:00 r6s sing-box[5150]: started mixed inbound on :17890\n'
            |""".stripMargin
        )

        bin
      }
      cfgPath = root.resolve("etc/sing-box/config.json")
      kv = KvService.forHome(root.resolve("groot-home"), IO.pure(KvConfig()))
      settings = SingboxConfig(
        shellEnv = "r6s",
        configDir = root.resolve("etc/sing-box").toString,
        configPath = cfgPath.toString,
        dataDir = root.resolve("var/lib/sing-box").toString,
        binaryPath = binDir.resolve("sing-box").toString,
        serviceUnit = "sing-box.service",
        apiUrl = "http://10.0.0.1:19090",
        maxBackups = maxBackups,
        defaultRefreshInterval = "0s"
      )
      mockHttp = buildMockClient(subFailRef, selectedNode, activeSecret)
      mutex <- cats.effect.std.Mutex[IO]
      apiCache <- Ref.of[IO, Option[ApiEndpoint]](None)
      wakeup <- cats.effect.std.Queue.dropping[IO, Unit](1)
      runLocalShell = (script: String, _: String) =>
        IO.blocking {
          val pb = new ProcessBuilder("/bin/bash", "-c", s"export PATH='${binDir.toString}':\"$$PATH\"\n$script")
          val proc = pb.start()
          proc.getOutputStream.close()
          val out = new String(proc.getInputStream.readAllBytes(), UTF_8)
          val err = new String(proc.getErrorStream.readAllBytes(), UTF_8)
          val code = proc.waitFor()
          ShellResult(code, out, err)
        }.flatTap { _ =>
          IO.blocking {
            val rf = root.resolve("reload-count")
            if Files.exists(rf) then Files.readString(rf, UTF_8).trim.toIntOption.getOrElse(0) else 0
          }.flatMap(reloadCount.set)
        }
      service = new SingboxService(
        runShell = runLocalShell,
        resolveShellEnv = IO.pure(ShellEnvironment("r6s", ShellKind.bash, Some("router@10.0.0.1"), "5m")),
        kv = kv,
        subHttp = mockHttp,
        api = new ClashApi(mockHttp),
        config = IO.pure(settings),
        writeMutex = mutex,
        apiCache = apiCache,
        refreshWakeup = wakeup,
        customFollow = Some(n => IO.pure(Stream.emit(PlainText(s"sb-follow-$n-1"))))
      )
    yield new Harness(service, kv, subFailRef, reloadCount, selectedNode, activeSecret, cfgPath)

  private def buildMockClient(
      subFailRef: Ref[IO, Boolean],
      selectedNode: Ref[IO, String],
      activeSecret: Ref[IO, String]
  ): Client[IO] =
    def jsonResp(status: Status, body: Json): Response[IO] =
      Response[IO](status = status).withEntity(body.noSpaces)

    Client.fromHttpApp(HttpApp[IO] { req =>
      val path = req.uri.path.renderString
      val host = req.uri.host.map(_.renderString).getOrElse("")
      if host == "subs.example.com" then
        subFailRef.get.map { shouldFail =>
          if shouldFail then Response[IO](Status.BadGateway).withEntity("upstream down")
          else if path == "/sb.json" then Response[IO](Status.Ok).withEntity(sampleSingboxSubJson)
          else if path == "/clash.yaml" then Response[IO](Status.Ok).withEntity(sampleClashSubYaml)
          else Response[IO](Status.NotFound)
        }
      else
        for
          expected <- activeSecret.get
          auth = req.headers.get(CIString("Authorization")).map(_.head.value).getOrElse("")
          resp <-
            if expected.nonEmpty && auth != s"Bearer $expected" then
              IO.pure(jsonResp(Status.Unauthorized, Json.obj("message" -> Json.fromString("unauthorized"))))
            else
              (req.method, path) match
                case (Method.GET, "/version") =>
                  IO.pure(jsonResp(Status.Ok, Json.obj("version" -> Json.fromString("sing-box 1.14.12"))))
                case (Method.GET, "/proxies") =>
                  selectedNode.get.map { currentAi =>
                    jsonResp(
                      Status.Ok,
                      Json.obj(
                        "proxies" -> Json.obj(
                          "SELECT" -> Json.obj(
                            "name" -> Json.fromString("SELECT"),
                            "type" -> Json.fromString("Selector"),
                            "now" -> Json.fromString("AUTO"),
                            "all" -> Json.arr(Json.fromString("AUTO"), Json.fromString("AI"), Json.fromString("DIRECT"))
                          ),
                          "AUTO" -> Json.obj(
                            "name" -> Json.fromString("AUTO"),
                            "type" -> Json.fromString("URLTest"),
                            "now" -> Json.fromString("🇭🇰 香港 01"),
                            "all" -> Json.arr(Json.fromString("🇭🇰 香港 01"), Json.fromString("🇯🇵 日本 02"))
                          ),
                          "AI" -> Json.obj(
                            "name" -> Json.fromString("AI"),
                            "type" -> Json.fromString("Selector"),
                            "now" -> Json.fromString(currentAi),
                            "all" -> Json.arr(Json.fromString("🇰🇷 韩国 家宽"), Json.fromString("🇨🇭 瑞士 家宽"))
                          ),
                          "🇭🇰 香港 01" -> Json.obj(
                            "name" -> Json.fromString("🇭🇰 香港 01"),
                            "type" -> Json.fromString("hysteria2"),
                            "alive" -> Json.True,
                            "history" -> Json.arr(Json.obj("delay" -> Json.fromInt(42)))
                          ),
                          "🇰🇷 韩国 家宽" -> Json.obj(
                            "name" -> Json.fromString("🇰🇷 韩国 家宽"),
                            "type" -> Json.fromString("trojan"),
                            "alive" -> Json.True,
                            "history" -> Json.arr(Json.obj("delay" -> Json.fromInt(78)))
                          ),
                          "🇨🇭 瑞士 家宽" -> Json.obj(
                            "name" -> Json.fromString("🇨🇭 瑞士 家宽"),
                            "type" -> Json.fromString("anytls"),
                            "alive" -> Json.True,
                            "history" -> Json.arr(Json.obj("delay" -> Json.fromInt(165)))
                          )
                        )
                      )
                    )
                  }
                case (Method.PUT, "/proxies/AI") =>
                  req.as[String].flatMap { body =>
                    val target = parse(body).toOption.flatMap(_.hcursor.get[String]("name").toOption).getOrElse("")
                    selectedNode.set(target).as(Response[IO](Status.NoContent))
                  }
                case (Method.GET, p) if p.startsWith("/proxies/") && p.endsWith("/delay") =>
                  IO.pure(jsonResp(Status.Ok, Json.obj("delay" -> Json.fromInt(66))))
                case (Method.GET, "/connections") =>
                  IO.pure(
                    jsonResp(
                      Status.Ok,
                      Json.obj(
                        "downloadTotal" -> Json.fromLong(2048L),
                        "uploadTotal" -> Json.fromLong(512L),
                        "connections" -> Json.arr(
                          Json.obj(
                            "id" -> Json.fromString("conn-1"),
                            "download" -> Json.fromLong(2048L),
                            "upload" -> Json.fromLong(512L),
                            "rule" -> Json.fromString("domain_suffix"),
                            "rulePayload" -> Json.fromString("google.com"),
                            "chains" -> Json.arr(Json.fromString("AI"), Json.fromString("🇰🇷 韩国 家宽")),
                            "start" -> Json.fromString("2026-12-30T09:05:00Z"),
                            "metadata" -> Json.obj(
                              "host" -> Json.fromString("antigravity.google"),
                              "network" -> Json.fromString("tcp"),
                              "sourceIP" -> Json.fromString("10.0.0.104"),
                              "destinationIP" -> Json.fromString("142.250.1.1"),
                              "destinationPort" -> Json.fromString("443")
                            )
                          )
                        )
                      )
                    )
                  )
                case _ =>
                  IO.pure(jsonResp(Status.NotFound, Json.obj("message" -> Json.fromString(s"unhandled $path"))))
        yield resp
    })

  test("SingboxConfig parses defaults and rejects invalid fields via ConfigLoader") {
    val defaultParsed = ConfigLoader.parseSection("", SingboxModule.config)
    assertEquals(defaultParsed, Right(SingboxConfig()))

    val badUrl = ConfigLoader.parseSection("""singbox { apiUrl = "ftp://10.0.0.1:9090" }""", SingboxModule.config)
    assert(badUrl.isLeft)

    val badRefresh = ConfigLoader.parseSection("""singbox { defaultRefreshInterval = "-5s" }""", SingboxModule.config)
    assert(badRefresh.isLeft)
  }

  test("SubscriptionParser parses both native sing-box JSON and Clash Meta YAML (trojan, hysteria2, anytls)") {
    val sbParsed = SubscriptionParser.parseSubscription(sampleSingboxSubJson, Some("剩余流量|套餐到期"))
    assert(sbParsed.isRight)
    assertEquals(sbParsed.toOption.get.format, "sing-box-json")
    assertEquals(
      sbParsed.toOption.get.nodes.map(SubscriptionParser.tagOf),
      Vector("🇭🇰 香港 01", "🇯🇵 日本 02", "🇰🇷 韩国 家宽")
    )

    val clashParsed = SubscriptionParser.parseSubscription(sampleClashSubYaml, Some("剩余流量|套餐到期"))
    assert(clashParsed.isRight)
    assertEquals(clashParsed.toOption.get.format, "clash-yaml")
    val clashNodes = clashParsed.toOption.get.nodes
    assertEquals(clashNodes.map(SubscriptionParser.tagOf), Vector("🇺🇸 美国 01", "🇨🇭 瑞士 家宽"))
    assertEquals(clashNodes.map(SubscriptionParser.typeOf), Vector("trojan", "anytls"))
    assertEquals(
      clashNodes(1).hcursor.downField("tls").downField("utls").get[String]("fingerprint"),
      Right("chrome")
    )
  }

  test("SingboxRenderer extends root outbounds in-place, preserves native fields, omits unreferenced nodes and rejects legacy groups") {
    val subNodes = Map(
      "sub-a" -> SubscriptionParser.parseSubscription(sampleSingboxSubJson, Some("剩余流量")).toOption.get.nodes
    )
    val sourceWithSelectiveFilter =
      """{
        |  "refreshInterval": "30m",
        |  "subscriptions": [
        |    { "name": "sub-a", "url": "https://subs.example.com/sb.json?token=secret" }
        |  ],
        |  "outbounds": [
        |    {
        |      "type": "selector",
        |      "tag": "SELECT",
        |      "outbounds": ["HK-ONLY", "DIRECT"],
        |      "default": "HK-ONLY"
        |    },
        |    {
        |      "type": "urltest",
        |      "tag": "HK-ONLY",
        |      "use": ["sub-a"],
        |      "filter": "香港",
        |      "url": "https://www.gstatic.com/generate_204",
        |      "interval": "5m",
        |      "tolerance": 50,
        |      "idle_timeout": "30m"
        |    },
        |    { "type": "direct", "tag": "DIRECT" }
        |  ]
        |}""".stripMargin

    val parsed = SingboxRenderer.parseSource(sourceWithSelectiveFilter)
    assert(parsed.isRight)
    val rendered = SingboxRenderer.render(parsed.toOption.get, subNodes)
    assert(rendered.isRight)
    val r = rendered.toOption.get
    // Only the 1 matched HK node is appended; JP and KR nodes from sub-a are omitted
    assertEquals(r.totalNodes, 1)
    assertEquals(r.groupCounts, Map("SELECT" -> 2, "HK-ONLY" -> 1))
    val outArr = r.json.hcursor.downField("outbounds").as[Vector[Json]].toOption.get
    assertEquals(outArr.map(SubscriptionParser.tagOf), Vector("SELECT", "HK-ONLY", "DIRECT", "🇭🇰 香港 01"))
    val hkGroup = outArr(1)
    assertEquals(hkGroup.hcursor.get[String]("idle_timeout"), Right("30m"))
    assert(hkGroup.hcursor.downField("use").focus.isEmpty)
    assert(hkGroup.hcursor.downField("filter").focus.isEmpty)

    // Top-level "groups" is explicitly rejected
    val legacyGroups = SingboxRenderer.parseSource("""{"groups": [{"tag": "SELECT", "type": "selector", "outbounds": ["DIRECT"]}]}""")
    assert(legacyGroups.isLeft)

    // Extension keys on non-group outbounds are rejected
    val invalidExtOnDirect = SingboxRenderer.parseSource(
      """{
        |  "subscriptions": [{ "name": "sub-a", "url": "https://subs.example.com/sb.json" }],
        |  "outbounds": [{ "type": "direct", "tag": "DIRECT", "use": ["sub-a"] }]
        |}""".stripMargin
    )
    assert(invalidExtOnDirect.isLeft)

    // Pre-existing KV entry with legacy top-level "groups" upgrades cleanly into root "outbounds"
    val upgraded = SingboxRenderer.upgradeLegacyGroupsJson(
      """{
        |  "subscriptions": [{ "name": "sub-a", "url": "https://subs.example.com/sb.json" }],
        |  "groups": [
        |    { "tag": "SELECT", "type": "selector", "outbounds": ["HK-ONLY", "DIRECT"], "default": "HK-ONLY" },
        |    { "tag": "HK-ONLY", "type": "urltest", "use": ["sub-a"], "filter": "香港" }
        |  ],
        |  "outbounds": [{ "type": "direct", "tag": "DIRECT" }]
        |}""".stripMargin
    )
    assert(upgraded.isDefined)
    assert(upgraded.get.hcursor.downField("groups").focus.isEmpty)
    assert(SingboxRenderer.parseSourceJson(upgraded.get).isRight)
  }

  test("source write, subscription sync, cache fallback on outage, DNS mutation, backup pruning and OpenAPI/SDK contract") {
    tempDir.use { root =>
      for
        h <- buildHarness(root, maxBackups = 2)
        sourceJson =
          """{
            |  "refreshInterval": "1h",
            |  "subscriptions": [
            |    {
            |      "name": "sub-json",
            |      "url": "https://subs.example.com/sb.json?token=super-secret-1",
            |      "userAgent": "sing-box/1.14.12",
            |      "exclude": "剩余流量|套餐到期"
            |    },
            |    {
            |      "name": "sub-yaml",
            |      "url": "https://subs.example.com/clash.yaml?token=super-secret-2",
            |      "userAgent": "ClashMeta/1.19.25",
            |      "exclude": "剩余流量|套餐到期"
            |    }
            |  ],
            |  "log": { "level": "info", "timestamp": true },
            |  "dns": {
            |    "servers": [
            |      { "type": "hosts", "tag": "dns-hosts", "predefined": { "s3.yjgbg.lab": "10.0.0.30" } },
            |      { "type": "udp", "tag": "dns-direct", "server": "223.5.5.5" }
            |    ],
            |    "rules": [{ "server": "dns-hosts" }],
            |    "final": "dns-direct"
            |  },
            |  "inbounds": [
            |    { "type": "mixed", "tag": "mixed-in", "listen": "0.0.0.0", "listen_port": 17890 }
            |  ],
            |  "outbounds": [
            |    {
            |      "type": "selector",
            |      "tag": "SELECT",
            |      "outbounds": ["AUTO", "AI", "DIRECT"],
            |      "default": "AUTO"
            |    },
            |    {
            |      "type": "urltest",
            |      "tag": "AUTO",
            |      "use": ["sub-json", "sub-yaml"],
            |      "url": "https://cp.cloudflare.com/generate_204",
            |      "interval": "5m",
            |      "tolerance": 100
            |    },
            |    {
            |      "type": "selector",
            |      "tag": "AI",
            |      "use": ["sub-json", "sub-yaml"],
            |      "filter": "家宽",
            |      "default": "🇰🇷 韩国 家宽"
            |    },
            |    { "type": "direct", "tag": "DIRECT" }
            |  ],
            |  "route": {
            |    "default_domain_resolver": "dns-direct",
            |    "rules": [{ "action": "sniff" }],
            |    "final": "SELECT"
            |  },
            |  "experimental": {
            |    "clash_api": { "external_controller": "0.0.0.0:19090", "secret": "sb-secret" }
            |  }
            |}""".stripMargin

        // Write source + immediate sync
        writeRes <- h.service.writeSource(sourceJson, syncNow = true)
        _ = assert(writeRes.saved && writeRes.synced.exists(_.changed))
        sync1 = writeRes.synced.get
        _ = assertEquals(sync1.totalNodes, 5)
        _ = assertEquals(sync1.groupCounts("SELECT"), 3)
        _ = assertEquals(sync1.groupCounts("AI"), 2)
        _ = assertEquals(sync1.groupCounts("AUTO"), 5)
        _ = assertEquals(sync1.usedCacheFallback, Vector.empty)

        // Rendered /etc/sing-box/config.json strips Groot metadata keys and embeds groups + nodes
        renderedText <- h.service.readConfig
        renderedJson = parse(renderedText).toOption.get
        _ = assert(renderedJson.hcursor.downField("subscriptions").focus.isEmpty)
        _ = assert(renderedJson.hcursor.downField("refreshInterval").focus.isEmpty)
        outbounds = renderedJson.hcursor.downField("outbounds").as[Vector[Json]].toOption.get
        aiOut = outbounds.find(SubscriptionParser.tagOf(_) == "AI").get
        _ = assertEquals(aiOut.hcursor.get[String]("default"), Right("🇰🇷 韩国 家宽"))
        _ = assert(aiOut.hcursor.downField("use").focus.isEmpty)
        _ = assert(aiOut.hcursor.downField("filter").focus.isEmpty)

        // Re-sync with identical nodes skips write & reload
        syncNoop <- h.service.sync(forceRefresh = true, allowStale = true)
        _ = assertEquals(syncNoop.changed, false)
        _ = assertEquals(syncNoop.reloaded, false)

        // Subscription list masks secret tokens in URLs
        subs <- h.service.listSubscriptions
        _ = assertEquals(subs.map(_.maskedUrl), Vector("https://subs.example.com/***", "https://subs.example.com/***"))
        _ = assert(!subs.exists(_.maskedUrl.contains("super-secret")))

        // Simulate upstream outage: allowStale=true reuses cached nodes gracefully
        _ <- h.subFailRef.set(true)
        syncFallback <- h.service.sync(forceRefresh = true, allowStale = true)
        _ = assertEquals(syncFallback.totalNodes, 5)
        _ = assertEquals(syncFallback.usedCacheFallback, Vector("sub-json", "sub-yaml"))
        subsAfterFail <- h.service.listSubscriptions
        _ = assert(subsAfterFail.forall(_.lastError.isDefined))

        // Static DNS host mutation re-renders using cached nodes (even while upstream is down!) and hot-reloads
        _ <- IO.sleep(1100.millis)
        dnsSet1 <- h.service.setDns("redis.yjgbg.lab", Vector("10.0.0.34"))
        _ = assert(dnsSet1.changed && dnsSet1.reloaded)
        _ <- IO.sleep(1100.millis)
        dnsSet2 <- h.service.setDns("term.yjgbg.lab", Vector("10.0.0.38"))
        _ = assert(dnsSet2.changed && dnsSet2.reloaded)
        hostsNow <- h.service.listDns
        _ = assert(hostsNow.contains(SingboxDnsHost("redis.yjgbg.lab", Vector("10.0.0.34"))))
        _ = assert(hostsNow.contains(SingboxDnsHost("term.yjgbg.lab", Vector("10.0.0.38"))))
        renderedAfterDns <- h.service.readConfig
        routeRulesAfterDns = parse(renderedAfterDns).toOption.get.hcursor.downField("route").downField("rules").as[Vector[Json]].toOption.get
        _ = assert(routeRulesAfterDns.exists(r => r.hcursor.get[String]("action").toOption.contains("resolve") && r.hcursor.get[String]("server").toOption.contains("dns-hosts")))
        dnsDel <- h.service.deleteDns("term.yjgbg.lab")
        _ = assert(dnsDel.deleted && dnsDel.reloaded)

        // Invalid raw config fails sing-box check and leaves deployed file untouched
        badWrite <- h.service.writeConfig("""{"BROKEN_SINGBOX": true}""").attempt
        _ = assert(badWrite.left.exists(_.asInstanceOf[SingboxFailure].code == "singbox_config_invalid"))

        // Backups pruned to maxBackups = 2, and rollback succeeds
        backups <- IO.blocking {
          Using.resource(Files.list(h.configPath.getParent)) { s =>
            s.iterator().asScala.map(_.getFileName.toString).filter(_.startsWith("config.json.bak.")).toVector
          }
        }
        _ = assertEquals(backups.size, 2)
        rb <- h.service.rollbackConfig
        _ = assert(rb.reloaded && !rb.restarted)

        // OpenAPI 3.0 spec & GraalCommandSdk exposure verification
        app = httpApp {
          openapi {
            endpoint("/openapi.json")
            info {
              title("Groot Singbox Test")
              version("1.0.0")
            }
          }
          SingboxModule.routes(h.service)
        }
        parsedOpenApi = new OpenAPIV3Parser().readContents(app.openApiJson)
        openApiMessages = if parsedOpenApi.getMessages == null then Nil else parsedOpenApi.getMessages.asScala.toList
        _ = assertEquals(openApiMessages, Nil)

        sdk = GraalCommandSdk(app)
        _ = assert(!sdk.commands.contains("singbox.logsFollow"))
        _ = assert(sdk.commands.contains("singbox.sync"))
        _ = assert(sdk.commands.contains("singbox.source.write"))
        _ = assert(sdk.commands.contains("singbox.proxy.use"))

        // Status, proxy switching, delay & connections via ClashApi
        st <- h.service.status
        _ = assertEquals(st.activeState, "active")
        _ = assertEquals(st.version, Some("sing-box 1.14.12"))
        switched <- h.service.proxyUse("AI", "🇨🇭 瑞士 家宽")
        _ = assertEquals(switched, ProxySwitchResult("AI", "🇰🇷 韩国 家宽", "🇨🇭 瑞士 家宽"))
        delays <- h.service.proxyDelay(None, List("AI"), ClashApi.DefaultDelayUrl, 5000)
        _ = assertEquals(delays, Vector(ProxyDelayItem(Some("AI"), "🇨🇭 瑞士 家宽", Some(66), None)))
        conns <- h.service.proxyConnections(Some("antigravity"), None, 10)
        _ = assertEquals(conns.connections.map(_.id), Vector("conn-1"))
      yield ()
    }
  }
