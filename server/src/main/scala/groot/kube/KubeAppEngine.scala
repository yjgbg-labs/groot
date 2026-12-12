package groot.kube

import cats.effect.IO
import cats.syntax.all.*
import framework.validation.Contracts
import io.circe.{Json, JsonObject}
import io.circe.parser.parse as parseJson
import io.circe.syntax.*
import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.concurrent.ConcurrentHashMap
import scala.concurrent.duration.*

final case class ApiResourceMeta(
    apiVersion: String,
    kind: String,
    plural: String,
    namespaced: Boolean
)

/** Pure in-process Kubernetes app lifecycle engine using Server-Side Apply (SSA) and ConfigMap inventory tracking. */
final class KubeAppEngine(client: KubeClient):
  import KubeAppEngine.*

  private val discoveryCache = new ConcurrentHashMap[String, Map[(String, String), ApiResourceMeta]]()

  def listApps(resolved: ResolvedKubeContext, appNamespace: String, cfg: KubeConfig): IO[Vector[KubeAppSummary]] =
    val req = KubeRestRequest(
      path = s"/api/v1/namespaces/${encodeSegment(appNamespace)}/configmaps",
      method = "GET",
      query = Map("labelSelector" -> s"$InventoryLabelKey=true")
    )
    client.rest(resolved, req, cfg).flatMap { resp =>
      if resp.status == 404 then IO.pure(Vector.empty)
      else if resp.status < 200 || resp.status >= 300 then
        IO.raiseError(apiError("list apps", resp))
      else
        IO {
          val items = resp.body.hcursor.downField("items").as[Vector[Json]].getOrElse(Vector.empty)
          items.flatMap { cm =>
            val c = cm.hcursor
            val appName = c.downField("metadata").downField("labels").get[String](AppNameLabelKey).toOption
              .orElse(c.downField("metadata").get[String]("name").toOption.map(_.stripPrefix(InventoryPrefix)))
            val updatedAt = c.downField("data").get[String]("updatedAt").toOption
            val refs = c.downField("data").get[String]("inventory.json").toOption
              .flatMap(raw => parseJson(raw).toOption)
              .flatMap(_.as[Vector[AppResourceRef]].toOption)
              .getOrElse(Vector.empty)
            appName.map { n =>
              KubeAppSummary(
                app = n,
                namespace = appNamespace,
                context = Some(resolved.name),
                resourceCount = refs.size,
                updatedAt = updatedAt
              )
            }
          }.sortBy(_.app)
        }
    }

  def status(resolved: ResolvedKubeContext, app: String, appNamespace: String, cfg: KubeConfig): IO[KubeAppStatusResult] =
    for
      inv <- readInventory(resolved, app, appNamespace, cfg).flatMap {
        case Some(found) => IO.pure(found)
        case None =>
          IO.raiseError(KubeFailure("kube_not_found", s"Kubernetes app '$app' not found in namespace '$appNamespace'"))
      }
      statuses <- inv.refs.parTraverse { ref =>
        for
          meta <- resolveMeta(resolved, ref.apiVersion, ref.kind, cfg)
          url = resourcePath(meta, ref.namespace, ref.name)
          resp <- client.rest(resolved, KubeRestRequest(path = url, method = "GET"), cfg)
        yield
          if resp.status == 404 then
            KubeResourceStatus(ref.apiVersion, ref.kind, ref.namespace, ref.name, exists = false, ready = false, message = Some("NotFound"))
          else if resp.status >= 200 && resp.status < 300 then
            val (ok, msg) = evaluateReadiness(ref.kind, resp.body)
            KubeResourceStatus(ref.apiVersion, ref.kind, ref.namespace, ref.name, exists = true, ready = ok, message = msg)
          else
            KubeResourceStatus(ref.apiVersion, ref.kind, ref.namespace, ref.name, exists = false, ready = false, message = Some(s"HTTP ${resp.status}"))
      }
    yield KubeAppStatusResult(
      app = app,
      namespace = appNamespace,
      context = Some(resolved.name),
      updatedAt = inv.updatedAt,
      ready = statuses.forall(s => s.exists && s.ready),
      resources = statuses
    )

  def diff(
      resolved: ResolvedKubeContext,
      app: String,
      docs: Vector[Json],
      appNamespace: String,
      diffMask: Boolean,
      prune: Boolean,
      cfg: KubeConfig
  ): IO[KubeAppSyncResult] =
    for
      oldRefs <- readInventory(resolved, app, appNamespace, cfg).map(_.map(_.refs).getOrElse(Vector.empty))
      prepared <- prepareResources(resolved, app, docs, appNamespace, cfg)
      // Dry-run SSA for each desired resource in dependency order
      desiredChanges <- prepared.traverse { item =>
        for
          liveResp <- client.rest(resolved, KubeRestRequest(path = item.url, method = "GET"), cfg)
          liveOpt <-
            if liveResp.status == 404 then IO.pure(None)
            else if liveResp.status >= 200 && liveResp.status < 300 then IO.pure(Some(liveResp.body))
            else IO.raiseError(apiError(s"get ${item.ref.kind}/${item.ref.name}", liveResp))
          dryResp <- client.rest(
            resolved,
            KubeRestRequest(
              path = item.url,
              method = "PATCH",
              query = Map("fieldManager" -> cfg.fieldManager, "force" -> "true", "dryRun" -> "All"),
              body = Some(item.labeled),
              contentType = Some(ApplyPatchContentType)
            ),
            cfg
          )
          _ <-
            if dryResp.status < 200 || dryResp.status >= 300 then
              IO.raiseError(apiError(s"dry-run apply ${item.ref.kind}/${item.ref.name}", dryResp))
            else IO.unit
        yield computeChange(item.ref, liveOpt, dryResp.body, diffMask)
      }
      desiredSet = prepared.map(_.ref).toSet
      deleteChanges =
        if prune then
          oldRefs.filterNot(desiredSet.contains).map { r =>
            KubeResourceChange(r.apiVersion, r.kind, r.namespace, r.name, action = "delete")
          }
        else Vector.empty
      allChanges = desiredChanges ++ deleteChanges
      summary = summarize(allChanges)
    yield KubeAppSyncResult(
      app = app,
      namespace = appNamespace,
      context = Some(resolved.name),
      dryRun = true,
      changed = summary.create > 0 || summary.update > 0 || summary.delete > 0,
      resourceCount = prepared.size,
      summary = summary,
      changes = allChanges,
      ready = true
    )

  def sync(
      resolved: ResolvedKubeContext,
      app: String,
      docs: Vector[Json],
      appNamespace: String,
      diffMask: Boolean,
      prune: Boolean,
      waitReady: Boolean,
      waitTimeoutOpt: Option[String],
      cfg: KubeConfig
  ): IO[KubeAppSyncResult] =
    for
      oldRefs <- readInventory(resolved, app, appNamespace, cfg).map(_.map(_.refs).getOrElse(Vector.empty))
      prepared <- prepareResources(resolved, app, docs, appNamespace, cfg)
      byLayer = prepared.groupBy(p => applyLayer(p.ref.kind)).toVector.sortBy(_._1)
      appliedChanges <- byLayer.flatTraverse { case (layer, items) =>
        val step = items.traverse { item =>
          for
            liveResp <- client.rest(resolved, KubeRestRequest(path = item.url, method = "GET"), cfg)
            liveOpt <-
              if liveResp.status == 404 then IO.pure(None)
              else if liveResp.status >= 200 && liveResp.status < 300 then IO.pure(Some(liveResp.body))
              else IO.raiseError(apiError(s"get ${item.ref.kind}/${item.ref.name}", liveResp))
            applyResp <- client.rest(
              resolved,
              KubeRestRequest(
                path = item.url,
                method = "PATCH",
                query = Map("fieldManager" -> cfg.fieldManager, "force" -> "true"),
                body = Some(item.labeled),
                contentType = Some(ApplyPatchContentType)
              ),
              cfg
            )
            _ <-
              if applyResp.status < 200 || applyResp.status >= 300 then
                IO.raiseError(apiError(s"apply ${item.ref.kind}/${item.ref.name}", applyResp))
              else IO.unit
          yield computeChange(item.ref, liveOpt, applyResp.body, diffMask)
        }
        // Invalidate discovery cache if CRDs were applied in layer 0
        val refreshIfCrd =
          if layer == 0 && items.exists(_.ref.kind == "CustomResourceDefinition") then
            IO(discoveryCache.remove(resolved.cacheKey)).void
          else IO.unit
        step <* refreshIfCrd
      }
      desiredSet = prepared.map(_.ref).toSet
      toPrune = if prune then oldRefs.filterNot(desiredSet.contains).sortBy(r => -applyLayer(r.kind)) else Vector.empty
      prunedChanges <- toPrune.traverse { ref =>
        deleteResource(resolved, ref, cfg).as(
          KubeResourceChange(ref.apiVersion, ref.kind, ref.namespace, ref.name, action = "delete")
        )
      }
      _ <- writeInventory(resolved, app, appNamespace, prepared.map(_.ref), cfg)
      ready <-
        if waitReady then
          val timeout = waitTimeoutOpt.map(_.trim).filter(_.nonEmpty).map(Contracts.parseDuration)
            .getOrElse(Contracts.parseDuration(cfg.syncTimeout))
          waitForReady(resolved, prepared.map(_.ref), timeout, cfg)
        else IO.pure(true)
      allChanges = appliedChanges ++ prunedChanges
      summary = summarize(allChanges)
    yield KubeAppSyncResult(
      app = app,
      namespace = appNamespace,
      context = Some(resolved.name),
      dryRun = false,
      changed = summary.create > 0 || summary.update > 0 || summary.delete > 0,
      resourceCount = prepared.size,
      summary = summary,
      changes = allChanges,
      ready = ready
    )

  def deleteApp(resolved: ResolvedKubeContext, app: String, appNamespace: String, cfg: KubeConfig): IO[KubeAppDeleteResult] =
    for
      inv <- readInventory(resolved, app, appNamespace, cfg).flatMap {
        case Some(found) => IO.pure(found)
        case None =>
          IO.raiseError(KubeFailure("kube_not_found", s"Kubernetes app '$app' not found in namespace '$appNamespace'"))
      }
      ordered = inv.refs.sortBy(r => -applyLayer(r.kind))
      _ <- ordered.traverse_(ref => deleteResource(resolved, ref, cfg))
      invUrl = s"/api/v1/namespaces/${encodeSegment(appNamespace)}/configmaps/${encodeSegment(inventoryName(app))}"
      delInv <- client.rest(resolved, KubeRestRequest(path = invUrl, method = "DELETE"), cfg)
      _ <-
        if delInv.status != 404 && (delInv.status < 200 || delInv.status >= 300) then
          IO.raiseError(apiError(s"delete inventory ConfigMap for '$app'", delInv))
        else IO.unit
    yield KubeAppDeleteResult(
      app = app,
      namespace = appNamespace,
      context = Some(resolved.name),
      deleted = ordered
    )

  private def deleteResource(resolved: ResolvedKubeContext, ref: AppResourceRef, cfg: KubeConfig): IO[Unit] =
    for
      meta <- resolveMeta(resolved, ref.apiVersion, ref.kind, cfg)
      url = resourcePath(meta, ref.namespace, ref.name)
      resp <- client.rest(resolved, KubeRestRequest(path = url, method = "DELETE"), cfg)
      _ <-
        if resp.status == 404 || (resp.status >= 200 && resp.status < 300) then IO.unit
        else IO.raiseError(apiError(s"delete ${ref.kind}/${ref.name}", resp))
    yield ()

  private def waitForReady(
      resolved: ResolvedKubeContext,
      refs: Vector[AppResourceRef],
      timeout: FiniteDuration,
      cfg: KubeConfig
  ): IO[Boolean] =
    val watchable = refs.filter(r => WaitableKinds.contains(r.kind))
    if watchable.isEmpty then IO.pure(true)
    else
      val deadline = System.nanoTime() + timeout.toNanos
      def loop: IO[Boolean] =
        watchable.parTraverse { ref =>
          for
            meta <- resolveMeta(resolved, ref.apiVersion, ref.kind, cfg)
            url = resourcePath(meta, ref.namespace, ref.name)
            resp <- client.rest(resolved, KubeRestRequest(path = url, method = "GET"), cfg)
          yield
            if resp.status >= 200 && resp.status < 300 then evaluateReadiness(ref.kind, resp.body)._1
            else false
        }.flatMap { results =>
          if results.forall(identity) then IO.pure(true)
          else if System.nanoTime() >= deadline then
            IO.raiseError(KubeFailure("kube_timeout", s"Timed out after ${timeout.toSeconds}s waiting for resources to become ready"))
          else IO.sleep(1.second) *> loop
        }
      loop

  private def prepareResources(
      resolved: ResolvedKubeContext,
      app: String,
      docs: Vector[Json],
      appNamespace: String,
      cfg: KubeConfig
  ): IO[Vector[PreparedResource]] =
    val defaultNs = resolved.defaultNamespace.getOrElse(appNamespace)
    docs.traverse { doc =>
      for
        metaPair <- IO {
          val c = doc.hcursor
          val apiVersion = c.get[String]("apiVersion").toOption.map(_.trim).filter(_.nonEmpty).getOrElse(
            throw KubeFailure("invalid_kube", "Resource missing 'apiVersion'")
          )
          val kind = c.get[String]("kind").toOption.map(_.trim).filter(_.nonEmpty).getOrElse(
            throw KubeFailure("invalid_kube", "Resource missing 'kind'")
          )
          val name = c.downField("metadata").get[String]("name").toOption.map(_.trim).filter(_.nonEmpty).getOrElse(
            throw KubeFailure("invalid_kube", s"$kind resource must define 'metadata.name'")
          )
          val ns = c.downField("metadata").get[String]("namespace").toOption.map(_.trim).filter(_.nonEmpty)
          (apiVersion, kind, name, ns)
        }
        (apiVersion, kind, name, rawNs) = metaPair
        apiMeta <- resolveMeta(resolved, apiVersion, kind, cfg)
        effectiveNs = if apiMeta.namespaced then Some(rawNs.getOrElse(defaultNs)) else None
        labeled = injectAppLabels(doc, app, effectiveNs)
        ref = AppResourceRef(apiVersion, kind, effectiveNs, name)
        url = resourcePath(apiMeta, effectiveNs, name)
      yield PreparedResource(ref, apiMeta, url, labeled)
    }

  private def resolveMeta(resolved: ResolvedKubeContext, apiVersion: String, kind: String, cfg: KubeConfig): IO[ApiResourceMeta] =
    val key = (apiVersion, kind)
    Option(discoveryCache.get(resolved.cacheKey)).flatMap(_.get(key)) match
      case Some(found) => IO.pure(found)
      case None =>
        discoverResources(resolved, cfg).flatMap { map =>
          map.get(key) match
            case Some(found) => IO.pure(found)
            case None =>
              IO.raiseError(KubeFailure("invalid_kube", s"Unknown Kubernetes resource $apiVersion/$kind (not found in cluster API discovery)"))
        }

  private def discoverResources(resolved: ResolvedKubeContext, cfg: KubeConfig): IO[Map[(String, String), ApiResourceMeta]] =
    for
      coreResp <- client.rest(resolved, KubeRestRequest(path = "/api/v1", method = "GET"), cfg)
      coreMap = parseResourceList("v1", coreResp)
      groupsResp <- client.rest(resolved, KubeRestRequest(path = "/apis", method = "GET"), cfg)
      groupVersions =
        if groupsResp.status >= 200 && groupsResp.status < 300 then
          groupsResp.body.hcursor.downField("groups").as[Vector[Json]].getOrElse(Vector.empty).flatMap { g =>
            g.hcursor.downField("versions").as[Vector[Json]].getOrElse(Vector.empty).flatMap { v =>
              v.hcursor.get[String]("groupVersion").toOption
            }
          }
        else Vector.empty
      groupMaps <- groupVersions.parTraverse { gv =>
        client.rest(resolved, KubeRestRequest(path = s"/apis/$gv", method = "GET"), cfg).attempt.map {
          case Right(r) => parseResourceList(gv, r)
          case Left(_)  => Map.empty[(String, String), ApiResourceMeta]
        }
      }
      merged = groupMaps.foldLeft(coreMap)(_ ++ _)
      _ <- IO(discoveryCache.put(resolved.cacheKey, merged))
    yield merged

  private def parseResourceList(apiVersion: String, resp: KubeRestResponse): Map[(String, String), ApiResourceMeta] =
    if resp.status < 200 || resp.status >= 300 then Map.empty
    else
      resp.body.hcursor.downField("resources").as[Vector[Json]].getOrElse(Vector.empty).flatMap { r =>
        val c = r.hcursor
        val plural = c.get[String]("name").toOption.getOrElse("")
        val kind = c.get[String]("kind").toOption.getOrElse("")
        val namespaced = c.get[Boolean]("namespaced").getOrElse(true)
        if plural.nonEmpty && !plural.contains("/") && kind.nonEmpty then
          Some((apiVersion, kind) -> ApiResourceMeta(apiVersion, kind, plural, namespaced))
        else None
      }.toMap

  private def readInventory(
      resolved: ResolvedKubeContext,
      app: String,
      appNamespace: String,
      cfg: KubeConfig
  ): IO[Option[StoredInventory]] =
    val url = s"/api/v1/namespaces/${encodeSegment(appNamespace)}/configmaps/${encodeSegment(inventoryName(app))}"
    client.rest(resolved, KubeRestRequest(path = url, method = "GET"), cfg).flatMap { resp =>
      if resp.status == 404 then IO.pure(None)
      else if resp.status < 200 || resp.status >= 300 then IO.raiseError(apiError(s"read inventory for '$app'", resp))
      else
        IO {
          val data = resp.body.hcursor.downField("data")
          val updatedAt = data.get[String]("updatedAt").toOption
          val refs = data.get[String]("inventory.json").toOption
            .flatMap(raw => parseJson(raw).toOption)
            .flatMap(_.as[Vector[AppResourceRef]].toOption)
            .getOrElse(Vector.empty)
          Some(StoredInventory(refs, updatedAt))
        }
    }

  private def writeInventory(
      resolved: ResolvedKubeContext,
      app: String,
      appNamespace: String,
      refs: Vector[AppResourceRef],
      cfg: KubeConfig
  ): IO[Unit] =
    val cmName = inventoryName(app)
    val url = s"/api/v1/namespaces/${encodeSegment(appNamespace)}/configmaps/${encodeSegment(cmName)}"
    val body = Json.obj(
      "apiVersion" -> Json.fromString("v1"),
      "kind" -> Json.fromString("ConfigMap"),
      "metadata" -> Json.obj(
        "name" -> Json.fromString(cmName),
        "namespace" -> Json.fromString(appNamespace),
        "labels" -> Json.obj(
          "app.kubernetes.io/managed-by" -> Json.fromString("groot"),
          InventoryLabelKey -> Json.fromString("true"),
          AppNameLabelKey -> Json.fromString(app)
        )
      ),
      "data" -> Json.obj(
        "inventory.json" -> Json.fromString(refs.asJson.noSpaces),
        "updatedAt" -> Json.fromString(Instant.now().toString)
      )
    )
    client.rest(
      resolved,
      KubeRestRequest(
        path = url,
        method = "PATCH",
        query = Map("fieldManager" -> cfg.fieldManager, "force" -> "true"),
        body = Some(body),
        contentType = Some(ApplyPatchContentType)
      ),
      cfg
    ).flatMap { resp =>
      if resp.status >= 200 && resp.status < 300 then IO.unit
      else IO.raiseError(apiError(s"write inventory ConfigMap for '$app'", resp))
    }

object KubeAppEngine:
  private val ApplyPatchContentType = "application/apply-patch+yaml"
  private val InventoryPrefix = "groot-app-"
  private val InventoryLabelKey = "groot.app/inventory"
  private val AppNameLabelKey = "groot.app/name"
  private val WaitableKinds = Set("Deployment", "StatefulSet", "DaemonSet", "Pod")

  final private case class PreparedResource(
      ref: AppResourceRef,
      meta: ApiResourceMeta,
      url: String,
      labeled: Json
  )

  final private case class StoredInventory(
      refs: Vector[AppResourceRef],
      updatedAt: Option[String]
  )

  private def inventoryName(app: String): String = s"$InventoryPrefix$app"

  private def encodeSegment(s: String): String =
    URLEncoder.encode(s, UTF_8).replace("+", "%20")

  private[kube] def resourcePath(meta: ApiResourceMeta, namespace: Option[String], name: String): String =
    val base =
      if meta.apiVersion == "v1" then "/api/v1"
      else s"/apis/${meta.apiVersion}"
    if meta.namespaced then
      val ns = namespace.getOrElse("default")
      s"$base/namespaces/${encodeSegment(ns)}/${encodeSegment(meta.plural)}/${encodeSegment(name)}"
    else
      s"$base/${encodeSegment(meta.plural)}/${encodeSegment(name)}"

  private[kube] def applyLayer(kind: String): Int = kind match
    case "Namespace" | "CustomResourceDefinition" => 0
    case "ServiceAccount" | "Role" | "ClusterRole" | "RoleBinding" | "ClusterRoleBinding" |
        "ConfigMap" | "Secret" | "PersistentVolume" | "PersistentVolumeClaim" | "ResourceQuota" | "LimitRange" => 1
    case "Service" | "Endpoints" | "EndpointSlice" | "NetworkPolicy" => 2
    case "Deployment" | "StatefulSet" | "DaemonSet" | "Job" | "CronJob" | "Pod" => 3
    case _ => 4

  private def injectAppLabels(doc: Json, app: String, effectiveNs: Option[String]): Json =
    val obj = doc.asObject.getOrElse(JsonObject.empty)
    val metaObj = obj("metadata").flatMap(_.asObject).getOrElse(JsonObject.empty)
    val labelsObj = metaObj("labels").flatMap(_.asObject).getOrElse(JsonObject.empty)
      .add("app.kubernetes.io/managed-by", Json.fromString("groot"))
      .add(AppNameLabelKey, Json.fromString(app))
    val updatedMeta = effectiveNs match
      case Some(ns) => metaObj.add("namespace", Json.fromString(ns)).add("labels", Json.fromJsonObject(labelsObj))
      case None     => metaObj.add("labels", Json.fromJsonObject(labelsObj))
    Json.fromJsonObject(obj.add("metadata", Json.fromJsonObject(updatedMeta)))

  private[kube] def computeChange(
      ref: AppResourceRef,
      liveOpt: Option[Json],
      target: Json,
      diffMask: Boolean
  ): KubeResourceChange =
    liveOpt match
      case None =>
        KubeResourceChange(ref.apiVersion, ref.kind, ref.namespace, ref.name, action = "create")
      case Some(live) =>
        val normLive = normalizeForDiff(live, ref.kind, diffMask)
        val normTarget = normalizeForDiff(target, ref.kind, diffMask)
        val paths = diffJsonPaths("", normLive, normTarget)
        if paths.isEmpty then
          KubeResourceChange(ref.apiVersion, ref.kind, ref.namespace, ref.name, action = "unchanged")
        else
          KubeResourceChange(ref.apiVersion, ref.kind, ref.namespace, ref.name, action = "update", changedPaths = paths)

  private def normalizeForDiff(doc: Json, kind: String, diffMask: Boolean): Json =
    doc.asObject match
      case None => doc
      case Some(obj) =>
        val withoutStatus = obj.remove("status")
        val cleanedMeta = withoutStatus("metadata").flatMap(_.asObject).map { m =>
          val stripped = m
            .remove("resourceVersion")
            .remove("uid")
            .remove("generation")
            .remove("managedFields")
            .remove("creationTimestamp")
            .remove("selfLink")
          Json.fromJsonObject(stripped)
        }
        val withMeta = cleanedMeta.map(m => withoutStatus.add("metadata", m)).getOrElse(withoutStatus)
        val finalObj =
          if diffMask && kind == "Secret" then
            // Keep key names and hash of values so we still detect Secret data changes without leaking plaintext
            val maskedData = withMeta("data").flatMap(_.asObject).map(maskSecretMap)
            val maskedStr = withMeta("stringData").flatMap(_.asObject).map(maskSecretMap)
            val step1 = maskedData.map(d => withMeta.add("data", Json.fromJsonObject(d))).getOrElse(withMeta)
            maskedStr.map(s => step1.add("stringData", Json.fromJsonObject(s))).getOrElse(step1)
          else withMeta
        Json.fromJsonObject(finalObj)

  private def maskSecretMap(m: JsonObject): JsonObject =
    JsonObject.fromIterable(m.toVector.map { case (k, v) =>
      val digest = java.security.MessageDigest.getInstance("SHA-256").digest(v.noSpaces.getBytes(UTF_8))
      val hex = digest.take(6).map(b => f"${b & 0xff}%02x").mkString
      k -> Json.fromString(s"<masked:$hex>")
    })

  private def diffJsonPaths(prefix: String, a: Json, b: Json): Vector[String] =
    if a == b then Vector.empty
    else
      (a.asObject, b.asObject) match
        case (Some(ao), Some(bo)) =>
          val keys = (ao.keys.toVector ++ bo.keys.toVector).distinct.sorted
          keys.flatMap { k =>
            val p = if prefix.isEmpty then k else s"$prefix.$k"
            (ao(k), bo(k)) match
              case (Some(av), Some(bv)) => diffJsonPaths(p, av, bv)
              case _                    => Vector(p)
          }
        case _ =>
          Vector(if prefix.isEmpty then "$" else prefix)

  private def summarize(changes: Vector[KubeResourceChange]): KubeAppChangeSummary =
    KubeAppChangeSummary(
      create = changes.count(_.action == "create"),
      update = changes.count(_.action == "update"),
      delete = changes.count(_.action == "delete"),
      unchanged = changes.count(_.action == "unchanged")
    )

  private[kube] def evaluateReadiness(kind: String, body: Json): (Boolean, Option[String]) =
    val st = body.hcursor.downField("status")
    kind match
      case "Deployment" =>
        val desired = body.hcursor.downField("spec").get[Int]("replicas").getOrElse(1)
        val ready = st.get[Int]("readyReplicas").getOrElse(0)
        val updated = st.get[Int]("updatedReplicas").getOrElse(0)
        val ok = ready >= desired && updated >= desired
        (ok, Some(s"ready=$ready/$desired, updated=$updated/$desired"))
      case "StatefulSet" =>
        val desired = body.hcursor.downField("spec").get[Int]("replicas").getOrElse(1)
        val ready = st.get[Int]("readyReplicas").getOrElse(0)
        (ready >= desired, Some(s"ready=$ready/$desired"))
      case "DaemonSet" =>
        val desired = st.get[Int]("desiredNumberScheduled").getOrElse(0)
        val ready = st.get[Int]("numberReady").getOrElse(0)
        (ready >= desired, Some(s"ready=$ready/$desired"))
      case "Pod" =>
        val phase = st.get[String]("phase").getOrElse("Unknown")
        val condReady = st.downField("conditions").as[Vector[Json]].getOrElse(Vector.empty).exists { c =>
          c.hcursor.get[String]("type").contains("Ready") && c.hcursor.get[String]("status").contains("True")
        }
        (phase == "Running" && condReady || phase == "Succeeded", Some(s"phase=$phase"))
      case _ =>
        (true, None)

  private def apiError(op: String, resp: KubeRestResponse): KubeFailure =
    val msg = resp.body.hcursor.get[String]("message").toOption
      .getOrElse(resp.body.noSpaces.take(300))
    val code = resp.status match
      case 401 => "kube_unauthenticated"
      case 403 => "kube_forbidden"
      case 404 => "kube_not_found"
      case 409 => "kube_conflict"
      case 422 => "invalid_kube"
      case _   => "kube_upstream"
    KubeFailure(code, s"Kubernetes $op failed (HTTP ${resp.status}): $msg")
