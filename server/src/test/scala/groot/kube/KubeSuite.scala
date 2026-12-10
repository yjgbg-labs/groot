package groot.kube

import cats.effect.{Deferred, IO, Ref, Resource}
import com.comcast.ip4s.*
import framework.rpcDsl.*
import framework.validation.Validator
import groot.config.{ApplicationConfig, ConfigLoader}
import groot.graaljs.{GraalCommandSdk, GraalJsRoutes, GraalManager, JavaScript}
import io.circe.Json
import io.circe.parser.parse
import io.swagger.v3.parser.OpenAPIV3Parser
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import java.security.KeyPairGenerator
import java.util.Base64
import munit.CatsEffectSuite
import org.http4s.{Header, Headers, HttpApp, Method, Response, Status, Uri}
import org.http4s.ember.server.EmberServerBuilder
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class KubeSuite extends CatsEffectSuite:
  private def temporary: Resource[IO, Path] = Resource.make(
    IO.blocking {
      Files.createDirectories(Path.of("/tmp/opencode"))
      Files.createTempDirectory(Path.of("/tmp/opencode"), "kube-test-")
    }
  )(p =>
    IO.blocking {
      val fs = Files.walk(p)
      try fs.iterator().asScala.toList.reverse.foreach(Files.deleteIfExists)
      finally fs.close()
    }
  )

  private def serve(app: HttpApp[IO]): Resource[IO, Uri] =
    EmberServerBuilder.default[IO]
      .withHost(ipv4"127.0.0.1")
      .withPort(port"0")
      .withHttpApp(app)
      .build
      .map(s => Uri.unsafeFromString(s"http://127.0.0.1:${s.address.getPort}"))

  private def writeExecutable(dir: Path, name: String, body: String): IO[Path] = IO.blocking {
    val p = dir.resolve(name)
    Files.writeString(p, body, UTF_8)
    Files.setPosixFilePermissions(p, PosixFilePermissions.fromString("rwxr-xr-x"))
    p
  }

  private def writeKubeconfig(dir: Path, serverUrl: String, token: String = "test-bearer-token"): IO[Path] = IO.blocking {
    val kc =
      s"""apiVersion: v1
         |kind: Config
         |current-context: lab
         |clusters:
         |- name: lab-cluster
         |  cluster:
         |    server: $serverUrl
         |contexts:
         |- name: lab
         |  context:
         |    cluster: lab-cluster
         |    user: lab-user
         |    namespace: work
         |users:
         |- name: lab-user
         |  user:
         |    token: $token
         |""".stripMargin
    val p = dir.resolve("kubeconfig.yaml")
    Files.writeString(p, kc, UTF_8)
    p
  }

  private def j(raw: String): Json = parse(raw).fold(throw _, identity)

  private def jsonResp(status: Status, body: String): Response[IO] =
    Response[IO](status = status, headers = Headers(Header.Raw(CIString("Content-Type"), "application/json")))
      .withEntity(j(body).noSpaces)

  test("KubeConfig Validator and HOCON loader enforce policy, timeouts and bounds") {
    val valid = KubeConfig(
      kappBinary = "kapp",
      kappNamespace = "default",
      controlPolicy = "readonly",
      timeout = "20s",
      kappTimeout = "3m",
      portForwardStartupTimeout = "10s",
      maxResponseBytes = 2 * 1024 * 1024,
      maxPortForwards = 16
    )
    assert(Validator[KubeConfig].validate(valid).isRight)
    assert(Validator[KubeConfig].validate(KubeConfig(controlPolicy = "invalid")).isLeft)
    assert(Validator[KubeConfig].validate(KubeConfig(timeout = "0s")).isLeft)
    assert(Validator[KubeConfig].validate(KubeConfig(maxPortForwards = 0)).isLeft)

    val hocon =
      """kube {
        |  kappNamespace = "gitops"
        |  controlPolicy = "readonly"
        |  timeout = 45s
        |  maxResponseBytes = 8MiB
        |  maxPortForwards = 12
        |}
        |""".stripMargin
    val loaded = ConfigLoader.parseHocon[ApplicationConfig](hocon, ApplicationConfig()).fold(e => fail(e), identity)
    assertEquals(loaded.kube.kappNamespace, "gitops")
    assertEquals(loaded.kube.controlPolicy, "readonly")
    assertEquals(loaded.kube.timeout, "45s")
    assertEquals(loaded.kube.maxResponseBytes, 8 * 1024 * 1024)
    assertEquals(loaded.kube.maxPortForwards, 12)
  }

  test("KubeConfigParser parses YAML, merges configs and decodes PKCS#8 private keys") {
    val kpg = KeyPairGenerator.getInstance("RSA")
    kpg.initialize(2048)
    val pkcs8Der = kpg.generateKeyPair().getPrivate.getEncoded
    val pem = "-----BEGIN PRIVATE KEY-----\n" + Base64.getMimeEncoder(64, Array('\n')).encodeToString(pkcs8Der) + "\n-----END PRIVATE KEY-----\n"
    val parsedKey = KubeConfigParser.parsePrivateKey(pem.getBytes(UTF_8))
    assertEquals(parsedKey.getAlgorithm, "RSA")

    val yaml1 =
      """apiVersion: v1
        |current-context: ctx-a
        |clusters:
        |- cluster:
        |    server: https://10.0.0.104:16443
        |    insecure-skip-tls-verify: true
        |  name: cluster-a
        |contexts:
        |- context:
        |    cluster: cluster-a
        |    user: user-a
        |    namespace: ns-a
        |  name: ctx-a
        |users:
        |- name: user-a
        |  user:
        |    token: tok-a
        |""".stripMargin
    val yaml2 =
      """apiVersion: v1
        |current-context: ctx-b
        |clusters:
        |- cluster:
        |    server: https://10.0.0.200:6443
        |  name: cluster-b
        |contexts:
        |- context:
        |    cluster: cluster-b
        |    user: user-b
        |  name: ctx-b
        |users:
        |- name: user-b
        |  user:
        |    token: tok-b
        |""".stripMargin
    val merged = KubeConfigParser.merge(Vector(KubeConfigParser.parse(yaml1), KubeConfigParser.parse(yaml2)))
    assertEquals(merged.currentContext, Some("ctx-a"))
    assertEquals(merged.contextSummaries.map(_.name), Vector("ctx-a", "ctx-b"))
    val resolvedB = merged.resolve(Some("ctx-b"), "")
    assertEquals(resolvedB.cluster.server, "https://10.0.0.200:6443")
    assertEquals(resolvedB.user.token, Some("tok-b"))
  }

  test("normalizeManifests supports single object, array and List while rejecting invalid payloads") {
    val cm = j("""{"apiVersion":"v1","kind":"ConfigMap","metadata":{"name":"demo"}}""")
    val svc = j("""{"apiVersion":"v1","kind":"Service","metadata":{"name":"demo"}}""")
    assertEquals(KubeService.normalizeManifests(cm).size, 1)
    assertEquals(KubeService.normalizeManifests(Json.arr(cm, svc)).size, 2)
    val listObj = j("""{"apiVersion":"v1","kind":"List","items":[{"apiVersion":"v1","kind":"ConfigMap","metadata":{"name":"a"}}]}""")
    assertEquals(KubeService.normalizeManifests(listObj).size, 1)

    intercept[KubeFailure](KubeService.normalizeManifests(Json.arr()))
    intercept[KubeFailure](KubeService.normalizeManifests(j("""{"metadata":{"name":"missing-kind"}}""")))
  }

  test("kube.rest executes authenticated GET/POST/PATCH against K8s API and enforces readonly controlPolicy") {
    val seenRef = Ref.unsafe[IO, Vector[(String, String, Option[String], Option[String])]](Vector.empty)
    val mockApi = HttpApp[IO] { req =>
      val auth = req.headers.get(CIString("Authorization")).map(_.head.value)
      val ct = req.headers.get(CIString("Content-Type")).map(_.head.value)
      req.bodyText.compile.string.flatMap { body =>
        seenRef.update(_ :+ (req.method.name, req.uri.renderString, auth, ct)) *> {
          (req.method, req.uri.path.renderString) match
            case (Method.GET, "/api/v1/namespaces/kube-system/pods") =>
              IO.pure(jsonResp(Status.Ok, """{"kind":"PodList","items":[{"metadata":{"name":"cilium"}}]}"""))
            case (Method.PATCH, "/api/v1/namespaces/default/configmaps/demo") =>
              IO.pure(jsonResp(Status.Ok, s"""{"patched":true,"received":$body}"""))
            case _ =>
              IO.pure(jsonResp(Status.NotFound, """{"kind":"Status","status":"Failure","code":404}"""))
        }
      }
    }

    (for
      dir <- temporary
      uri <- serve(mockApi)
      kc <- Resource.eval(writeKubeconfig(dir, uri.renderString, token = "k8s-secret-tok"))
      cfgRef <- Resource.eval(Ref.of[IO, KubeConfig](KubeConfig(kubeconfig = kc.toString)))
      svc <- KubeService.resource(cfgRef.get)
    yield (svc, cfgRef)).use { case (svc, cfgRef) =>
      for
        ctxs <- svc.contexts
        _ = assertEquals(ctxs.map(_.name), Vector("lab"))
        getRes <- svc.rest(KubeRestRequest(
          path = "/api/v1/namespaces/kube-system/pods",
          query = Map("labelSelector" -> "k8s-app=cilium")
        ))
        _ = assertEquals(getRes.status, 200)
        _ = assertEquals(getRes.body.hcursor.get[String]("kind").toOption, Some("PodList"))
        patchRes <- svc.rest(KubeRestRequest(
          path = "/api/v1/namespaces/default/configmaps/demo",
          method = "PATCH",
          body = Some(j("""{"data":{"k":"v"}}"""))
        ))
        _ = assertEquals(patchRes.status, 200)
        seen <- seenRef.get
        _ = assertEquals(seen(0)._3, Some("Bearer k8s-secret-tok"))
        _ = assertEquals(seen(1)._4, Some("application/strategic-merge-patch+json"))
        _ <- cfgRef.update(_.copy(controlPolicy = "readonly"))
        err <- svc.rest(KubeRestRequest(path = "/api/v1/namespaces/default/configmaps/demo", method = "DELETE")).attempt
        _ = assert(err.left.exists { case KubeFailure("kube_forbidden", _) => true; case _ => false })
      yield ()
    }
  }

  test("kube.diff, kube.sync, kube.status and kube.delete invoke kapp with stdin manifests and enforce controlPolicy") {
    temporary.use { dir =>
      val fakeKappScript =
        s"""#!/bin/sh
           |set -eu
           |sub="$$1"
           |echo "$$*" > "${dir}/last-args.txt"
           |if [ "$$sub" = "deploy" ]; then
           |  cat > "${dir}/last-stdin.yaml"
           |  case "$$*" in
           |    *--diff-run*)
           |      echo "Changes: 1 create, 0 delete, 0 update"
           |      exit 3
           |      ;;
           |    *)
           |      echo "Succeeded"
           |      exit 0
           |      ;;
           |  esac
           |elif [ "$$sub" = "inspect" ]; then
           |  echo '{"Tables":[{"Rows":[{"kind":"Deployment","name":"radicale","namespace":"cal"}]}]}'
           |  exit 0
           |elif [ "$$sub" = "ls" ]; then
           |  echo '{"Tables":[{"Rows":[{"name":"radicale","namespaces":"cal"}]}]}'
           |  exit 0
           |elif [ "$$sub" = "delete" ]; then
           |  echo "Deleted app"
           |  exit 0
           |fi
           |exit 1
           |""".stripMargin

      for
        kappBin <- writeExecutable(dir, "fake-kapp", fakeKappScript)
        kc <- writeKubeconfig(dir, "http://127.0.0.1:16443")
        cfgRef <- Ref.of[IO, KubeConfig](KubeConfig(kubeconfig = kc.toString, kappBinary = kappBin.toString))
        _ <- KubeService.resource(cfgRef.get).use { svc =>
          val manifest = j("""[{"apiVersion":"v1","kind":"Namespace","metadata":{"name":"cal"}},{"apiVersion":"v1","kind":"ConfigMap","metadata":{"name":"cfg","namespace":"cal"}}]""")
          for
            diffRes <- svc.diff(KubeManifestRequest(app = "radicale", resources = manifest))
            _ = assertEquals(diffRes.dryRun, true)
            _ = assertEquals(diffRes.changed, true)
            _ = assertEquals(diffRes.resourceCount, 2)
            stdinText <- IO.blocking(Files.readString(dir.resolve("last-stdin.yaml"), UTF_8))
            _ = assert(stdinText.contains("\n---\n"))
            syncRes <- svc.sync(KubeManifestRequest(app = "radicale", resources = manifest))
            _ = assertEquals(syncRes.dryRun, false)
            _ = assertEquals(syncRes.exitCode, 0)
            stAll <- svc.appList(context = None, namespace = None)
            _ = assertEquals(stAll.items.size, 1)
            stOne <- svc.status(app = "radicale", context = None, namespace = None)
            _ = assertEquals(stOne.items.size, 1)
            delRes <- svc.delete(app = "radicale", context = None, namespace = None, waitReady = true)
            _ = assertEquals(delRes.deleted, true)
            _ <- cfgRef.update(_.copy(controlPolicy = "readonly"))
            syncBlocked <- svc.sync(KubeManifestRequest(app = "radicale", resources = manifest)).attempt
            _ = assert(syncBlocked.left.exists { case KubeFailure("kube_forbidden", _) => true; case _ => false })
            delBlocked <- svc.delete(app = "radicale", context = None, namespace = None, waitReady = true).attempt
            _ = assert(delBlocked.left.exists { case KubeFailure("kube_forbidden", _) => true; case _ => false })
          yield ()
        }
      yield ()
    }
  }

  test("kube.portForward start/list/stop manages tunnel lifecycle and cleans up on shutdown") {
    temporary.use { dir =>
      val fakeKubectlScript =
        """#!/bin/sh
          |echo "Forwarding from 127.0.0.1:45678 -> 5232"
          |sleep 60
          |""".stripMargin

      for
        kubectlBin <- writeExecutable(dir, "fake-kubectl", fakeKubectlScript)
        kc <- writeKubeconfig(dir, "http://127.0.0.1:16443")
        cfg = KubeConfig(kubeconfig = kc.toString, kubectlBinary = kubectlBin.toString)
        _ <- KubeService.resource(IO.pure(cfg)).use { svc =>
          for
            started <- svc.portForwardStart(PortForwardStartRequest(
              target = "svc/radicale",
              remotePort = 5232,
              namespace = "cal",
              name = Some("radicale-local")
            ))
            _ = assertEquals(started.localPort, 45678)
            _ = assertEquals(started.remotePort, 5232)
            _ = assertEquals(started.alive, true)
            _ = assertEquals(started.name, Some("radicale-local"))
            listed <- svc.portForwardList()
            _ = assertEquals(listed.map(_.id), Vector(started.id))
            stopped <- svc.portForwardStop(Some(started.id), all = false)
            _ = assertEquals(stopped.stopped, Vector(started.id))
            listedAfter <- svc.portForwardList()
            _ = assertEquals(listedAfter, Vector.empty)
          yield ()
        }
      yield ()
    }
  }

  test("KubeRoutes registers valid OpenAPI spec and exposes kube commands to GraalJS") {
    val mockApi = HttpApp[IO] { _ =>
      IO.pure(jsonResp(Status.Ok, """{"version":"v1.32.13"}"""))
    }
    (for
      dir <- temporary
      uri <- serve(mockApi)
      kc <- Resource.eval(writeKubeconfig(dir, uri.renderString))
      fakeKapp <- Resource.eval(writeExecutable(
        dir,
        "fake-kapp",
        """#!/bin/sh
          |cat >/dev/null || true
          |echo "Changes: 0 create, 0 delete, 0 update"
          |exit 2
          |""".stripMargin
      ))
      cfg = KubeConfig(kubeconfig = kc.toString, kappBinary = fakeKapp.toString)
      svc <- KubeService.resource(IO.pure(cfg))
      sdkDeferred <- Resource.eval(Deferred[IO, GraalCommandSdk])
      graal <- GraalManager.resource(dir.resolve("graal"), sdkDeferred.get, fs2.concurrent.Signal.constant(groot.graaljs.GraalJsConfig()))
    yield (svc, sdkDeferred, graal)).use { case (svc, sdkDeferred, graal) =>
      val app = httpApp {
        openapi {
          endpoint("/openapi.json")
          info {
            title("Groot")
            version("1.0.0")
          }
        }
        KubeRoutes.register(svc)
        GraalJsRoutes.register(graal)
      }
      val parsed = new OpenAPIV3Parser().readContents(app.openApiJson)
      assert(parsed.getOpenAPI != null, s"OpenAPI parse failed: ${parsed.getMessages}")
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/contexts"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/rest"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/app/list"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/app/diff"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/app/sync"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/app/status"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/app/delete"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/portForward/start"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/portForward/list"))
      assert(parsed.getOpenAPI.getPaths.containsKey("/kube/portForward/stop"))

      val script =
        """const rest = (await tools.kube.rest({ path: "/version" })).body;
          |const diff = (await tools.kube.app.diff({
          |  app: "demo",
          |  resources: { apiVersion: "v1", kind: "ConfigMap", metadata: { name: "cm" } }
          |})).body;
          |return { status: rest.status, version: rest.body.version, changed: diff.changed, count: diff.resourceCount };
          |""".stripMargin

      for
        _ <- sdkDeferred.complete(GraalCommandSdk(app))
        sub <- graal.submit(JavaScript.source(script), "15s", "25s")
        done <- graal.result(sub.id)
        _ = assertEquals(done.state, "succeeded", done.error.toString)
        c = done.result.get.hcursor
        _ = assertEquals(c.get[Int]("status"), Right(200))
        _ = assertEquals(c.get[String]("version"), Right("v1.32.13"))
        _ = assertEquals(c.get[Boolean]("changed"), Right(false))
        _ = assertEquals(c.get[Int]("count"), Right(1))
      yield ()
    }
  }
