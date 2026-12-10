package groot.kube

import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*

object KubeRoutes:
  def register(service: KubeService)(using CommandsScope): Unit = commands("kube") {
    description("Manage Kubernetes clusters via kapp diff/sync/status/delete, direct Kubernetes REST API calls and managed port-forwards")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Kubernetes parameter, manifest or kubeconfig") }
    val unauth = response.json[ErrorBody](401) { description("Kubernetes API authentication failed") }
    val forbidden = response.json[ErrorBody](403) { description("Kubernetes permission denied or blocked by kube.controlPolicy") }
    val missing = response.json[ErrorBody](404) { description("Kubernetes context, kapp app, resource or port-forward not found") }
    val conflict = response.json[ErrorBody](409) { description("Kubernetes resource or kapp ownership conflict") }
    val large = response.json[ErrorBody](413) { description("Kubernetes response or active port-forward count exceeded configured limit") }
    val upstream = response.json[ErrorBody](502) { description("Kubernetes API, kapp or kubectl subprocess error") }
    val timedOut = response.json[ErrorBody](504) { description("Kubernetes API, kapp or port-forward operation timed out") }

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
      description("Manage tracked kapp applications (list, diff, sync, status and delete)")

      command[KubeStatusResult]("list") {
        description("List all tracked kapp applications in the target kapp metadata namespace")
        val context = param[Option[String]]("context", "Optional kubeconfig context override")
        val namespace = param[Option[String]]("namespace", "Optional kapp metadata namespace (defaults to kube.kappNamespace)")
        handle { service.appList(context.value, namespace.value) }
      }

      command[KubeKappResult]("diff") {
        description("Preview Kubernetes manifest changes against the cluster via kapp deploy --diff-run without mutating state")
        val input = body[KubeManifestRequest]("Target kapp app name, Kubernetes resource JSON object/array, optional context/namespace and diffMask flag") { logSkip() }
        handle { service.diff(input.value) }
      }

      command[KubeKappResult]("sync") {
        description("Apply and prune Kubernetes manifests as a tracked kapp app via stdin (subject to kube.controlPolicy)")
        val input = body[KubeManifestRequest]("Target kapp app name, Kubernetes resource JSON object/array, optional context/namespace, diffMask and wait options") { logSkip() }
        handle { service.sync(input.value) }
      }

      command[KubeStatusResult]("status") {
        description("Inspect a tracked kapp application's owned resources and reconciliation status")
        val app = param[String]("app", "kapp app name to inspect") { minLength(1) }
        val context = param[Option[String]]("context", "Optional kubeconfig context override")
        val namespace = param[Option[String]]("namespace", "Optional kapp metadata namespace (defaults to kube.kappNamespace)")
        handle { service.status(app.value, context.value, namespace.value) }
      }

      command[KubeDeleteResult]("delete") {
        description("Delete a tracked kapp app and all its owned Kubernetes resources (subject to kube.controlPolicy)")
        val app = param[String]("app", "kapp app name to delete") { minLength(1) }
        val context = param[Option[String]]("context", "Optional kubeconfig context override")
        val namespace = param[Option[String]]("namespace", "Optional kapp metadata namespace (defaults to kube.kappNamespace)")
        val waitReady = param[Boolean]("waitReady", "Wait for all owned resources to finish deleting") { default(true) }
        handle { service.delete(app.value, context.value, namespace.value, waitReady.value) }
      }
    }

    commands("portForward") {
      description("Start, list and stop managed Kubernetes port-forward tunnels")

      command[PortForwardInfo]("start") {
        description("Start a managed Kubernetes port-forward to a pod, service or deployment and return the bound localPort")
        val input = body[PortForwardStartRequest]("Target resource (e.g. svc/radicale, pod/redis-0), remotePort, optional namespace, localPort, address, context and name")
        handle { service.portForwardStart(input.value) }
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
