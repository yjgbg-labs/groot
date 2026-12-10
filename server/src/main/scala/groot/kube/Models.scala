package groot.kube

import framework.model.JsonModel
import framework.validation.*
import io.circe.{Codec, Json}
import java.util.Locale

final case class KubeConfig(
    kubeconfig: String = sys.env.getOrElse("KUBECONFIG", "").trim,
    defaultContext: String = sys.env.getOrElse("KUBE_DEFAULT_CONTEXT", "").trim,
    @nonBlank appNamespace: String =
      sys.env.get("KUBE_APP_NAMESPACE").map(_.trim).filter(_.nonEmpty).getOrElse("default"),
    @nonBlank fieldManager: String =
      sys.env.get("KUBE_FIELD_MANAGER").map(_.trim).filter(_.nonEmpty).getOrElse("groot-kube"),
    kubectlBinary: String = sys.env.getOrElse("KUBE_KUBECTL_BINARY", "").trim,
    @nonBlank microk8sBinary: String =
      sys.env.get("KUBE_MICROK8S_BINARY").map(_.trim).filter(_.nonEmpty).getOrElse("microk8s"),
    @contract[String](
      s => s != null && Set("allow", "readonly").contains(s.trim.toLowerCase(Locale.ROOT)),
      "must be 'allow' or 'readonly'"
    )
    controlPolicy: String =
      sys.env.get("KUBE_CONTROL_POLICY").map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).getOrElse("allow"),
    @duration timeout: String = "30s",
    @duration syncTimeout: String = "5m",
    @duration portForwardStartupTimeout: String = "15s",
    @range(1024L, 67108864L) maxResponseBytes: Int = 4 * 1024 * 1024,
    @range(1L, 256L) maxPortForwards: Int = 32
) derives JsonModel, Validator

final case class KubeFailure(code: String, message: String) extends RuntimeException(message)

final case class KubeContextSummary(
    name: String,
    cluster: String,
    user: String,
    namespace: Option[String] = None,
    server: Option[String] = None,
    current: Boolean = false
) derives Codec.AsObject, JsonModel

final case class AppResourceRef(
    apiVersion: String,
    kind: String,
    namespace: Option[String] = None,
    name: String
) derives Codec.AsObject, JsonModel

final case class KubeManifestRequest(
    app: String,
    resources: Json,
    context: Option[String] = None,
    namespace: Option[String] = None,
    diffMask: Boolean = true,
    prune: Boolean = true,
    waitReady: Boolean = true,
    waitTimeout: Option[String] = None
) derives JsonModel

final case class KubeAppChangeSummary(
    create: Int = 0,
    update: Int = 0,
    delete: Int = 0,
    unchanged: Int = 0
) derives Codec.AsObject, JsonModel

final case class KubeResourceChange(
    apiVersion: String,
    kind: String,
    namespace: Option[String] = None,
    name: String,
    action: String,
    changedPaths: Vector[String] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class KubeAppSyncResult(
    app: String,
    namespace: String,
    context: Option[String] = None,
    dryRun: Boolean = false,
    changed: Boolean = false,
    resourceCount: Int = 0,
    summary: KubeAppChangeSummary = KubeAppChangeSummary(),
    changes: Vector[KubeResourceChange] = Vector.empty,
    ready: Boolean = true
) derives Codec.AsObject, JsonModel

final case class KubeAppSummary(
    app: String,
    namespace: String,
    context: Option[String] = None,
    resourceCount: Int = 0,
    updatedAt: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class KubeResourceStatus(
    apiVersion: String,
    kind: String,
    namespace: Option[String] = None,
    name: String,
    exists: Boolean = true,
    ready: Boolean = true,
    message: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class KubeAppStatusResult(
    app: String,
    namespace: String,
    context: Option[String] = None,
    updatedAt: Option[String] = None,
    ready: Boolean = true,
    resources: Vector[KubeResourceStatus] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class KubeAppDeleteResult(
    app: String,
    namespace: String,
    context: Option[String] = None,
    deleted: Vector[AppResourceRef] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class KubeRestRequest(
    path: String,
    method: String = "GET",
    context: Option[String] = None,
    query: Map[String, String] = Map.empty,
    headers: Map[String, String] = Map.empty,
    body: Option[Json] = None,
    rawBody: Option[String] = None,
    contentType: Option[String] = None
) derives JsonModel

final case class KubeRestResponse(
    status: Int,
    headers: Map[String, String] = Map.empty,
    body: Json,
    context: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class PortForwardStartRequest(
    target: String,
    remotePort: Int,
    namespace: String = "default",
    localPort: Option[Int] = None,
    address: String = "127.0.0.1",
    context: Option[String] = None,
    name: Option[String] = None
) derives JsonModel

final case class PortForwardInfo(
    id: String,
    name: Option[String] = None,
    context: Option[String] = None,
    namespace: String,
    target: String,
    address: String,
    localPort: Int,
    remotePort: Int,
    pid: Long,
    startedAt: String,
    alive: Boolean,
    exitCode: Option[Int] = None,
    lastError: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class PortForwardStopResult(
    stopped: Vector[String] = Vector.empty
) derives Codec.AsObject, JsonModel
