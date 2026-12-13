package groot.kube

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object KubeModule extends GrootModule[KubeService, KubeConfig]("kube", KubeConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, KubeConfig]): Resource[IO, KubeService] =
    KubeService.resource(config = cfg.get)

  override def routes(service: KubeService): CommandsScope ?=> Unit = commands("kube") {
    description("Manage Kubernetes clusters via native REST API, in-process Server-Side Apply app lifecycle (kube.app) and managed port-forwards")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Kubernetes parameter, manifest or kubeconfig") }
    val unauth = response.json[ErrorBody](401) { description("Kubernetes API authentication failed") }
    val forbidden = response.json[ErrorBody](403) { description("Kubernetes permission denied or blocked by kube.controlPolicy") }
    val missing = response.json[ErrorBody](404) { description("Kubernetes context, tracked app, resource or port-forward not found") }
    val conflict = response.json[ErrorBody](409) { description("Kubernetes resource or Server-Side Apply field conflict") }
    val large = response.json[ErrorBody](413) { description("Kubernetes response or active port-forward count exceeded configured limit") }
    val upstream = response.json[ErrorBody](502) { description("Kubernetes API or port-forward upstream error") }
    val timedOut = response.json[ErrorBody](504) { description("Kubernetes API, readiness wait or port-forward operation timed out") }

    recover { case e: KubeFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_kube"         => invalid(b)
        case "kube_unauthenticated" => unauth(b)
        case "kube_forbidden"       => forbidden(b)
        case "kube_not_found"       => missing(b)
        case "kube_conflict"        => conflict(b)
        case "kube_limit"           => large(b)
        case "kube_timeout"         => timedOut(b)
        case _                      => upstream(b)
    }

    command[Vector[KubeContextSummary]]("contexts") {
      description("List available Kubernetes contexts discovered from KUBECONFIG, ~/.kube/config or microk8s")
      handle { service.contexts }
    }

    command[KubeRestResponse]("rest") {
      description("Send a direct authenticated HTTP REST request to the Kubernetes API server (supports mTLS, Bearer token and Basic auth)")
      val input = body[KubeRestRequest]("API path (starting with '/'), HTTP method, optional context, query, headers, JSON/raw body and contentType") { logSkip() }
      handle { service.rest(input.value) }
    }

    commands("app") {
      description("Manage declarative Kubernetes applications in-process via Server-Side Apply and ConfigMap inventory tracking")

      command[Vector[KubeAppSummary]]("list") {
        description("List all Groot-tracked Kubernetes applications in the target app metadata namespace")
        val context = param[Option[String]]("context", "Optional kubeconfig context override")
        val namespace = param[Option[String]]("namespace", "Optional app inventory namespace (defaults to kube.appNamespace)")
        handle { service.appList(context.value, namespace.value) }
      }

      command[KubeAppSyncResult]("diff") {
        description("Preview Kubernetes manifest changes via Server-Side Apply dry-run without mutating cluster state")
        val input = body[KubeManifestRequest]("Target app name, Kubernetes resource JSON object/array, optional context/namespace, diffMask and prune flags") { logSkip() }
        handle { service.diff(input.value) }
      }

      command[KubeAppSyncResult]("sync") {
        description("Apply and prune Kubernetes manifests in-process via Server-Side Apply with dependency ordering and readiness wait (subject to kube.controlPolicy)")
        val input = body[KubeManifestRequest]("Target app name, Kubernetes resource JSON object/array, optional context/namespace, diffMask, prune and wait options") { logSkip() }
        handle { service.sync(input.value) }
      }

      command[KubeAppStatusResult]("status") {
        description("Inspect a Groot-tracked Kubernetes application's owned resources and readiness status")
        val app = param[String]("app", "Tracked app name to inspect") { minLength(1) }
        val context = param[Option[String]]("context", "Optional kubeconfig context override")
        val namespace = param[Option[String]]("namespace", "Optional app inventory namespace (defaults to kube.appNamespace)")
        handle { service.status(app.value, context.value, namespace.value) }
      }

      command[KubeAppDeleteResult]("delete") {
        description("Delete a Groot-tracked Kubernetes application and all its owned resources in reverse dependency order (subject to kube.controlPolicy)")
        val app = param[String]("app", "Tracked app name to delete") { minLength(1) }
        val context = param[Option[String]]("context", "Optional kubeconfig context override")
        val namespace = param[Option[String]]("namespace", "Optional app inventory namespace (defaults to kube.appNamespace)")
        handle { service.delete(app.value, context.value, namespace.value) }
      }
    }

    commands("portForward") {
      description("Start, list and stop managed Kubernetes port-forward tunnels")

      command[PortForwardInfo]("start") {
        description("Start a managed Kubernetes port-forward to a pod, service or deployment and return the bound localPort")
        val target = param[String]("target", "Target resource (e.g. svc/radicale, pod/redis-0, deploy/web)") { minLength(1) }
        val remotePort = param[Int]("remotePort", "Target remote port (1..65535)") { minimum(1); maximum(65535) }
        val namespace = param[String]("namespace", "Kubernetes namespace") { default("default"); minLength(1) }
        val localPort = param[Option[Int]]("localPort", "Optional local port to bind (0 or omitted picks a free port)")
        val address = param[String]("address", "Local bind address") { default("127.0.0.1"); minLength(1) }
        val context = param[Option[String]]("context", "Optional kubeconfig context override")
        val name = param[Option[String]]("name", "Optional friendly tunnel name")
        handle {
          service.portForwardStart(
            PortForwardStartRequest(target.value, remotePort.value, namespace.value, localPort.value, address.value, context.value, name.value)
          )
        }
      }

      command[Vector[PortForwardInfo]]("list") {
        description("List managed Kubernetes port-forward tunnels")
        val includeStopped = param[Boolean]("includeStopped", "Include stopped or exited port-forward entries") { default(false) }
        handle { service.portForwardList(includeStopped.value) }
      }

      command[PortForwardStopResult]("stop") {
        description("Stop one managed port-forward tunnel by id, or stop all active tunnels")
        val id = param[Option[String]]("id", "Port-forward ID from kube.portForward.list")
        val all = param[Boolean]("all", "Stop all managed port-forward tunnels") { default(false) }
        handle { service.portForwardStop(id.value, all.value) }
      }
    }
  }
