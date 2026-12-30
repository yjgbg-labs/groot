package groot.singbox

import framework.model.JsonModel
import framework.validation.*
import io.circe.Json

final case class SingboxConfig(
    @nonBlank shellEnv: String = "r6s",
    @nonBlank configDir: String = "/etc/sing-box",
    @nonBlank configPath: String = "/etc/sing-box/config.json",
    @nonBlank dataDir: String = "/var/lib/sing-box",
    @nonBlank binaryPath: String = "/usr/bin/sing-box",
    @nonBlank serviceUnit: String = "sing-box.service",
    @contract[String](s => s.trim.isEmpty || Contracts.isHttpUrl(s), "must be empty or an absolute http(s) URL")
    apiUrl: String = "",
    @positive maxBackups: Int = 20,
    @nonNegativeDuration defaultRefreshInterval: String = "1h"
) derives JsonModel, Validator

final case class SubscriptionSpec(
    @nonBlank name: String,
    @httpUrl url: String,
    @nonBlank userAgent: String = "ClashMeta/1.19.25",
    exclude: Option[String] = None,
    enabled: Boolean = true,
    @duration timeout: String = "20s"
) derives JsonModel, Validator

final case class CachedSubscription(
    name: String,
    nodes: Vector[Json],
    updatedAt: String,
    format: String,
    lastError: Option[String] = None
) derives JsonModel

final case class SubscriptionStatus(
    name: String,
    maskedUrl: String,
    userAgent: String,
    enabled: Boolean,
    cachedNodeCount: Int,
    protocols: Map[String, Int],
    updatedAt: Option[String],
    lastError: Option[String]
) derives JsonModel

final case class SingboxStatus(
    activeState: String,
    subState: String,
    unitFileState: String,
    mainPid: Int,
    since: Option[String],
    memoryBytes: Option[Long],
    version: Option[String]
) derives JsonModel

final case class ConfigValidateResult(
    valid: Boolean,
    output: String
) derives JsonModel

final case class ConfigWriteResult(
    changed: Boolean,
    reloaded: Boolean,
    restarted: Boolean,
    backupPath: Option[String]
) derives JsonModel

final case class ConfigRollbackResult(
    restoredFrom: String,
    reloaded: Boolean,
    restarted: Boolean
) derives JsonModel

final case class SingboxSyncResult(
    changed: Boolean,
    reloaded: Boolean,
    restarted: Boolean,
    backupPath: Option[String],
    totalNodes: Int,
    groupCounts: Map[String, Int],
    usedCacheFallback: Vector[String]
) derives JsonModel

final case class SingboxSourceWriteResult(
    saved: Boolean,
    synced: Option[SingboxSyncResult]
) derives JsonModel

final case class SingboxDnsHost(
    host: String,
    addresses: Vector[String]
) derives JsonModel

final case class SingboxDnsDeleteResult(
    deleted: Boolean,
    reloaded: Boolean,
    restarted: Boolean,
    backupPath: Option[String]
) derives JsonModel

final case class ProxyGroup(
    name: String,
    kind: String,
    now: String,
    nodeCount: Int
) derives JsonModel

final case class ProxyNode(
    name: String,
    kind: String,
    alive: Boolean,
    current: Boolean,
    lastDelayMs: Option[Int]
) derives JsonModel

final case class ProxyGroupDetail(
    name: String,
    kind: String,
    now: String,
    nodes: Vector[ProxyNode]
) derives JsonModel

final case class ProxySwitchResult(
    group: String,
    previous: String,
    now: String
) derives JsonModel

final case class ProxyDelayItem(
    group: Option[String],
    node: String,
    delayMs: Option[Int],
    error: Option[String]
) derives JsonModel

final case class ProxyConnection(
    id: String,
    host: String,
    network: String,
    sourceIp: String,
    destinationIp: String,
    destinationPort: String,
    downloadBytes: Long,
    uploadBytes: Long,
    chains: Vector[String],
    rule: String,
    start: String
) derives JsonModel

final case class ProxyConnectionsSnapshot(
    totalConnections: Int,
    downloadTotalBytes: Long,
    uploadTotalBytes: Long,
    connections: Vector[ProxyConnection]
) derives JsonModel

private[singbox] final case class ApiEndpoint(baseUrl: String, secret: String)

final case class SingboxFailure(code: String, message: String) extends RuntimeException(message)
