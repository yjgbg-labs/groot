package groot.kube

import cats.effect.{Deferred, IO, Ref, Resource}
import com.comcast.ip4s.*
import framework.rpcDsl.*
import framework.validation.Validator
import groot.config.{ApplicationConfig, ConfigLoader}
import groot.graaljs.{GraalCommandSdk, GraalJsRoutes, GraalManager, JavaScript}
import io.circe.{Json, JsonObject}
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

  private def jsonResp(status: Status, body: Json): Response[IO] =
    Response[IO](status = status, headers = Headers(Header.Raw(CIString("Content-Type"), "application/json")))
      .withEntity(body.noSpaces)

  private def jsonRespStr(status: Status, body: String): Response[IO] =
    jsonResp(status, j(body))

  /** Stateful in-memory Kubernetes API server mock supporting discovery, GET, SSA PATCH (with dryRun) and DELETE. */
  private def mockK8sApi(storeRef: Ref[IO, Map[String, Json]], applyOrderRef: Ref[IO, Vector[String]]): HttpApp[IO] =
    HttpApp[IO] { req =>
      val path = req.uri.path.renderString
      val dryRun = req.uri.params.get("dryRun").contains("All")
      (req.method, path) match
        case (Method.GET, "/version") =>
          IO.pure(jsonRespStr(Status.Ok, """{"version":"v1.32.13"}"""))
        case (Method.GET, "/api/v1") =>
          IO.pure(jsonRespStr(
            Status.Ok,
            """{"resources":[
              |{"name":"namespaces","kind":"Namespace","namespaced":false},
              |{"name":"configmaps","kind":"ConfigMap","namespaced":true},
              |{"name":"secrets","kind":"Secret","namespaced":true},
              |{"name":"services","kind":"Service","namespaced":true},
              |{"name":"pods","kind":"Pod","namespaced":true}
              |]}""".stripMargin
          ))
        case (Method.GET, "/apis") =>
          IO.pure(jsonRespStr(Status.Ok, """{"groups":[{"name":"apps","versions":[{"groupVersion":"apps/v1"}]}]}"""))
        case (Method.GET, "/apis/apps/v1") =>
          IO.pure(jsonRespStr(
            Status.Ok,
            """{"resources":[{"name":"deployments","kind":"Deployment","namespaced":true}]}"""
          ))
        case (Method.GET, p) if p.endsWith("/configmaps") =>
          val labelSel = req.uri.params.get("labelSelector")
          storeRef.get.map { store =>
            val prefix = p + "/"
            val items = store.collect {
              case (k, v) if k.startsWith(prefix) =>
                val matches = labelSel match
                  case Some("groot.app/inventory=true") =>
                    v.hcursor.downField("metadata").downField("labels").get[String]("groot.app/inventory").contains("true")
                  case _ => true
                if matches then Some(v) else None
            }.flatten.toVector
            jsonResp(Status.Ok, Json.obj("kind" -> Json.fromString("ConfigMapList"), "items" -> Json.fromValues(items)))
          }
        case (Method.GET, p) =>
          storeRef.get.map { store =>
            store.get(p) match
              case Some(doc) => jsonResp(Status.Ok, doc)
              case None      => jsonRespStr(Status.NotFound, """{"kind":"Status","status":"Failure","code":404,"message":"not found"}""")
          }
        case (Method.PATCH, p) =>
          req.bodyText.compile.string.flatMap { raw =>
            val doc = j(raw)
            // Attach ready status for Deployments to simulate live K8s controller
            val withStatus =
              if doc.hcursor.get[String]("kind").contains("Deployment") then
                val replicas = doc.hcursor.downField("spec").get[Int]("replicas").getOrElse(1)
                Json.fromJsonObject(
                  doc.asObject.getOrElse(JsonObject.empty).add(
                    "status",
                    Json.obj("readyReplicas" -> Json.fromInt(replicas), "updatedReplicas" -> Json.fromInt(replicas))
                  )
                )
              else doc
            if dryRun then IO.pure(jsonResp(Status.Ok, withStatus))
            else
              applyOrderRef.update(_ :+ p) *>
                storeRef.update(_.updated(p, withStatus)) *>
                IO.pure(jsonResp(Status.Ok, withStatus))
          }
        case (Method.DELETE, p) =>
          storeRef.modify { store =>
            if store.contains(p) then (store - p, jsonRespStr(Status.Ok, """{"kind":"Status","status":"Success"}"""))
            else (store, jsonRespStr(Status.NotFound, """{"kind":"Status","status":"Failure","code":404}"""))
          }
        case _ =>
          IO.pure(jsonRespStr(Status.NotFound, """{"kind":"Status","status":"Failure","code":404}"""))
    }

  test("KubeConfig Validator and HOCON loader enforce policy, timeouts and bounds") {
    val valid = KubeConfig(
      appNamespace = "default",
      fieldManager = "groot-kube",
      controlPolicy = "readonly",
      timeout = "20s",
      syncTimeout = "3m",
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
        |  appNamespace = "gitops"
        |  fieldManager = "custom-mgr"
        |  controlPolicy = "readonly"
        |  timeout = 45s
        |  maxResponseBytes = 8MiB
        |  maxPortForwards = 12
        |}
        |""".stripMargin
    val loaded = ConfigLoader.parseHocon[ApplicationConfig](hocon, ApplicationConfig()).fold(e => fail(e), identity)
    assertEquals(loaded.kube.appNamespace, "gitops")
    assertEquals(loaded.kube.fieldManager, "custom-mgr")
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

  test("kube.rest executes authenticated GET/PATCH against K8s API and enforces readonly controlPolicy") {
    val seenRef = Ref.unsafe[IO, Vector[(String, String, Option[String], Option[String])]](Vector.empty)
    val mockApi = HttpApp[IO] { req =>
      val auth = req.headers.get(CIString("Authorization")).map(_.head.value)
      val ct = req.headers.get(CIString("Content-Type")).map(_.head.value)
      req.bodyText.compile.string.flatMap { body =>
        seenRef.update(_ :+ (req.method.name, req.uri.renderString, auth, ct)) *> {
          (req.method, req.uri.path.renderString) match
            case (Method.GET, "/api/v1/namespaces/kube-system/pods") =>
              IO.pure(jsonRespStr(Status.Ok, """{"kind":"PodList","items":[{"metadata":{"name":"cilium"}}]}"""))
            case (Method.PATCH, "/api/v1/namespaces/default/configmaps/demo") =>
              IO.pure(jsonRespStr(Status.Ok, s"""{"patched":true,"received":$body}"""))
            case _ =>
              IO.pure(jsonRespStr(Status.NotFound, """{"kind":"Status","status":"Failure","code":404}"""))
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

  test("kube.app.{diff, sync, list, status, delete} runs in-process via SSA with ordering, pruning and readonly guard") {
    (for
      dir <- temporary
      storeRef <- Resource.eval(Ref.of[IO, Map[String, Json]](Map.empty))
      orderRef <- Resource.eval(Ref.of[IO, Vector[String]](Vector.empty))
      uri <- serve(mockK8sApi(storeRef, orderRef))
      kc <- Resource.eval(writeKubeconfig(dir, uri.renderString))
      cfgRef <- Resource.eval(Ref.of[IO, KubeConfig](KubeConfig(kubeconfig = kc.toString)))
      svc <- KubeService.resource(cfgRef.get)
    yield (svc, cfgRef, storeRef, orderRef)).use { case (svc, cfgRef, storeRef, orderRef) =>
      // Deliberately provide Deployment BEFORE Namespace & ConfigMap to verify dependency layering
      val v1Manifest = j(
        """[
          |{"apiVersion":"apps/v1","kind":"Deployment","metadata":{"name":"radicale","namespace":"cal"},"spec":{"replicas":1}},
          |{"apiVersion":"v1","kind":"ConfigMap","metadata":{"name":"cfg","namespace":"cal"},"data":{"mode":"v1"}},
          |{"apiVersion":"v1","kind":"Namespace","metadata":{"name":"cal"}}
          |]""".stripMargin
      )
      val v2Manifest = j(
        """[
          |{"apiVersion":"v1","kind":"Namespace","metadata":{"name":"cal"}},
          |{"apiVersion":"v1","kind":"ConfigMap","metadata":{"name":"cfg","namespace":"cal"},"data":{"mode":"v2"}}
          |]""".stripMargin
      )

      for
        // 1. Diff before sync should report 3 creates without mutating store
        d1 <- svc.diff(KubeManifestRequest(app = "radicale", resources = v1Manifest))
        _ = assertEquals(d1.dryRun, true)
        _ = assertEquals(d1.changed, true)
        _ = assertEquals(d1.summary, KubeAppChangeSummary(create = 3))
        storeAfterDiff <- storeRef.get
        _ = assertEquals(storeAfterDiff.size, 0)

        // 2. Sync applies in dependency order: Namespace -> ConfigMap -> Deployment -> inventory ConfigMap
        s1 <- svc.sync(KubeManifestRequest(app = "radicale", resources = v1Manifest))
        _ = assertEquals(s1.dryRun, false)
        _ = assertEquals(s1.ready, true)
        _ = assertEquals(s1.summary, KubeAppChangeSummary(create = 3))
        order <- orderRef.get
        _ = assertEquals(
          order.take(3),
          Vector(
            "/api/v1/namespaces/cal",
            "/api/v1/namespaces/cal/configmaps/cfg",
            "/apis/apps/v1/namespaces/cal/deployments/radicale"
          )
        )

        // 3. List & status read live inventory and readiness
        apps <- svc.appList(context = None, namespace = None)
        _ = assertEquals(apps.map(_.app), Vector("radicale"))
        _ = assertEquals(apps.head.resourceCount, 3)
        st <- svc.status(app = "radicale", context = None, namespace = None)
        _ = assertEquals(st.ready, true)
        _ = assertEquals(st.resources.size, 3)

        // 4. Diff v2 shows 1 unchanged (Namespace), 1 update (ConfigMap data.mode), 1 delete (Deployment)
        d2 <- svc.diff(KubeManifestRequest(app = "radicale", resources = v2Manifest))
        _ = assertEquals(d2.summary, KubeAppChangeSummary(update = 1, delete = 1, unchanged = 1))
        cmChange = d2.changes.find(_.kind == "ConfigMap").get
        _ = assert(cmChange.changedPaths.contains("data.mode"), s"unexpected paths: ${cmChange.changedPaths}")

        // 5. Sync v2 updates ConfigMap and prunes Deployment
        s2 <- svc.sync(KubeManifestRequest(app = "radicale", resources = v2Manifest))
        _ = assertEquals(s2.summary, KubeAppChangeSummary(update = 1, delete = 1, unchanged = 1))
        storeAfterV2 <- storeRef.get
        _ = assert(!storeAfterV2.contains("/apis/apps/v1/namespaces/cal/deployments/radicale"))

        // 6. Readonly mode still allows diff, but blocks sync and delete
        _ <- cfgRef.update(_.copy(controlPolicy = "readonly"))
        dReadonly <- svc.diff(KubeManifestRequest(app = "radicale", resources = v2Manifest))
        _ = assertEquals(dReadonly.changed, false)
        syncBlocked <- svc.sync(KubeManifestRequest(app = "radicale", resources = v2Manifest)).attempt
        _ = assert(syncBlocked.left.exists { case KubeFailure("kube_forbidden", _) => true; case _ => false })
        delBlocked <- svc.delete(app = "radicale", context = None, namespace = None).attempt
        _ = assert(delBlocked.left.exists { case KubeFailure("kube_forbidden", _) => true; case _ => false })

        // 7. Re-enable allow and delete app cleanly
        _ <- cfgRef.update(_.copy(controlPolicy = "allow"))
        delRes <- svc.delete(app = "radicale", context = None, namespace = None)
        _ = assertEquals(delRes.deleted.size, 2)
        appsAfterDel <- svc.appList(context = None, namespace = None)
        _ = assertEquals(appsAfterDel, Vector.empty)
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
    (for
      dir <- temporary
      storeRef <- Resource.eval(Ref.of[IO, Map[String, Json]](Map.empty))
      orderRef <- Resource.eval(Ref.of[IO, Vector[String]](Vector.empty))
      uri <- serve(mockK8sApi(storeRef, orderRef))
      kc <- Resource.eval(writeKubeconfig(dir, uri.renderString))
      cfg = KubeConfig(kubeconfig = kc.toString)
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
          |const cm = { apiVersion: "v1", kind: "ConfigMap", metadata: { name: "cm", namespace: "default" }, data: { a: "1" } };
          |const diff = (await tools.kube.app.diff({ app: "demo", resources: cm })).body;
          |const sync = (await tools.kube.app.sync({ app: "demo", resources: cm })).body;
          |const apps = (await tools.kube.app.list()).body;
          |return {
          |  status: rest.status,
          |  version: rest.body.version,
          |  diffCreate: diff.summary.create,
          |  syncCreate: sync.summary.create,
          |  appsCount: apps.length
          |};
          |""".stripMargin

      for
        _ <- sdkDeferred.complete(GraalCommandSdk(app))
        sub <- graal.submit(JavaScript.source(script), "15s", "25s")
        done <- graal.result(sub.id)
        _ = assertEquals(done.state, "succeeded", done.error.toString)
        c = done.result.get.hcursor
        _ = assertEquals(c.get[Int]("status"), Right(200))
        _ = assertEquals(c.get[String]("version"), Right("v1.32.13"))
        _ = assertEquals(c.get[Int]("diffCreate"), Right(1))
        _ = assertEquals(c.get[Int]("syncCreate"), Right(1))
        _ = assertEquals(c.get[Int]("appsCount"), Right(1))
      yield ()
    }
  }
