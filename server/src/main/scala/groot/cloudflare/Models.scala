package groot.cloudflare

import framework.model.JsonModel
import framework.validation.*
import io.circe.{Codec, Json}

final case class CloudflareConfig(
    @httpUrl apiBase: String = "https://api.cloudflare.com/client/v4",
    @duration timeout: String = "30s",
    @range(1024L, 67108864L) maxJsonBytes: Int = 4 * 1024 * 1024,
    @range(1024L, 67108864L) maxUploadBytes: Int = 32 * 1024 * 1024,
    @range(0L, 120000L) maxRateLimitWaitMs: Int = 30000
) derives JsonModel, Validator

final case class CloudflareFailure(code: String, message: String) extends RuntimeException(message)

final case class AccountSummary(
    id: String,
    name: String,
    accountType: Option[String] = None,
    createdOn: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class ZoneSummary(
    id: String,
    name: String,
    status: String,
    paused: Boolean = false,
    zoneType: Option[String] = None,
    planName: Option[String] = None,
    accountId: Option[String] = None,
    nameServers: Vector[String] = Vector.empty
) derives Codec.AsObject, JsonModel

final case class StoredCloudflareState(
    apiToken: Option[String] = None,
    tokenId: Option[String] = None,
    tokenType: Option[String] = None,
    userEmail: Option[String] = None,
    defaultAccountId: Option[String] = None,
    defaultZoneId: Option[String] = None,
    accounts: Vector[AccountSummary] = Vector.empty,
    zones: Vector[ZoneSummary] = Vector.empty,
    updatedAt: Option[String] = None
) derives Codec.AsObject, JsonModel

final case class WhoamiResult(
    status: String,
    tokenType: String,
    tokenId: Option[String] = None,
    userEmail: Option[String] = None,
    expiresOn: Option[String] = None,
    apiBase: String,
    defaultAccountId: Option[String] = None,
    defaultZoneId: Option[String] = None,
    defaultZoneName: Option[String] = None,
    accounts: Vector[AccountSummary] = Vector.empty,
    zonesCount: Int = 0
) derives JsonModel

final case class LogoutResult(
    loggedOut: Boolean,
    userEmail: Option[String] = None,
    defaultAccountId: Option[String] = None
) derives JsonModel

final case class DefaultAccountResult(
    defaultAccountId: String,
    account: AccountSummary
) derives JsonModel

final case class ApiRequest(
    path: String,
    method: String = "GET",
    query: Map[String, String] = Map.empty,
    headers: Map[String, String] = Map.empty,
    body: Option[Json] = None,
    rawBody: Option[String] = None,
    accountId: Option[String] = None,
    zone: Option[String] = None,
    unwrapResult: Boolean = true,
    paginate: Boolean = false,
    maxPages: Int = 10
) derives JsonModel

final case class ApiResponse(
    status: Int,
    headers: Map[String, String] = Map.empty,
    body: Json,
    resultInfo: Option[Json] = None
) derives JsonModel

final case class GraphqlRequest(
    query: String,
    variables: Map[String, Json] = Map.empty
) derives JsonModel

final case class ZoneDetail(
    id: String,
    name: String,
    status: String,
    paused: Boolean,
    zoneType: Option[String] = None,
    developmentMode: Int = 0,
    nameServers: Vector[String] = Vector.empty,
    originalNameServers: Vector[String] = Vector.empty,
    originalRegistrar: Option[String] = None,
    planName: Option[String] = None,
    accountId: Option[String] = None,
    accountName: Option[String] = None,
    createdOn: Option[String] = None,
    activatedOn: Option[String] = None
) derives JsonModel

final case class PurgeCacheRequest(
    zone: Option[String] = None,
    purgeEverything: Boolean = false,
    files: Vector[String] = Vector.empty,
    hosts: Vector[String] = Vector.empty,
    prefixes: Vector[String] = Vector.empty,
    tags: Vector[String] = Vector.empty
) derives JsonModel

final case class CloudflareActionAck(
    ok: Boolean,
    id: Option[String] = None,
    message: String
) derives JsonModel

final case class DnsRecord(
    id: String,
    zoneId: String,
    name: String,
    recordType: String,
    content: String,
    proxied: Boolean,
    proxiable: Boolean = true,
    ttl: Int = 1,
    priority: Option[Int] = None,
    comment: Option[String] = None,
    createdOn: Option[String] = None,
    modifiedOn: Option[String] = None
) derives JsonModel

final case class DnsMutationRequest(
    name: String,
    recordType: String,
    content: String,
    zone: Option[String] = None,
    proxied: Boolean = false,
    ttl: Int = 1,
    priority: Option[Int] = None,
    comment: Option[String] = None
) derives JsonModel

final case class DnsUpdateRequest(
    recordId: String,
    name: String,
    recordType: String,
    content: String,
    zone: Option[String] = None,
    proxied: Boolean = false,
    ttl: Int = 1,
    priority: Option[Int] = None,
    comment: Option[String] = None
) derives JsonModel

final case class DnsUpsertResult(
    action: String,
    record: DnsRecord
) derives JsonModel

final case class WorkerBindingSpec(
    bindingType: String,
    name: String,
    text: Option[String] = None,
    namespaceId: Option[String] = None,
    databaseId: Option[String] = None,
    bucketName: Option[String] = None,
    service: Option[String] = None,
    environment: Option[String] = None,
    className: Option[String] = None,
    queueName: Option[String] = None
) derives JsonModel

final case class WorkerCustomDomain(
    id: String,
    hostname: String,
    zoneId: String,
    zoneName: String,
    service: String,
    environment: String = "production"
) derives JsonModel

final case class WorkerRouteItem(
    id: String,
    zoneId: Option[String] = None,
    pattern: String,
    script: Option[String] = None
) derives JsonModel

final case class WorkerSummary(
    name: String,
    compatibilityDate: Option[String] = None,
    usageModel: Option[String] = None,
    hasModules: Boolean = true,
    observabilityEnabled: Boolean = false,
    customDomains: Vector[String] = Vector.empty,
    routes: Vector[String] = Vector.empty,
    modifiedOn: Option[String] = None
) derives JsonModel

final case class WorkerDetail(
    name: String,
    compatibilityDate: Option[String] = None,
    compatibilityFlags: Vector[String] = Vector.empty,
    usageModel: Option[String] = None,
    observabilityEnabled: Boolean = false,
    bindings: Vector[Json] = Vector.empty,
    customDomains: Vector[WorkerCustomDomain] = Vector.empty,
    routes: Vector[WorkerRouteItem] = Vector.empty,
    createdOn: Option[String] = None,
    modifiedOn: Option[String] = None
) derives JsonModel

final case class WorkerDeployRequest(
    name: String,
    code: Option[String] = None,
    scriptPath: Option[String] = None,
    mainModule: String = "worker.js",
    compatibilityDate: String = "2026-04-01",
    compatibilityFlags: Vector[String] = Vector.empty,
    bindings: Vector[WorkerBindingSpec] = Vector.empty,
    keepBindings: Boolean = false,
    observability: Boolean = true,
    customDomains: Vector[String] = Vector.empty,
    accountId: Option[String] = None
) derives JsonModel

final case class WorkerDeployResult(
    name: String,
    id: Option[String] = None,
    etag: Option[String] = None,
    compatibilityDate: String,
    customDomains: Vector[WorkerCustomDomain] = Vector.empty
) derives JsonModel

final case class WorkerSecretPutRequest(
    @nonBlank workerName: String,
    @nonBlank secretName: String,
    @nonBlank secretValue: String,
    accountId: Option[String] = None
) derives JsonModel, Validator

final case class D1DatabaseSummary(
    uuid: String,
    name: String,
    version: Option[String] = None,
    fileSize: Option[Long] = None,
    numTables: Option[Int] = None,
    createdAt: Option[String] = None
) derives JsonModel

final case class D1QueryRequest(
    @nonBlank database: String,
    @nonBlank sql: String,
    params: Vector[Json] = Vector.empty,
    accountId: Option[String] = None
) derives JsonModel, Validator

final case class D1StatementResult(
    results: Vector[Json] = Vector.empty,
    success: Boolean = true,
    meta: Option[Json] = None
) derives JsonModel

final case class PagesDomainInfo(
    id: Option[String] = None,
    name: String,
    status: Option[String] = None
) derives JsonModel

final case class PagesDeploymentSummary(
    id: String,
    url: Option[String] = None,
    environment: Option[String] = None,
    stage: Option[String] = None,
    createdOn: Option[String] = None
) derives JsonModel

final case class PagesProjectSummary(
    name: String,
    subdomain: String,
    productionBranch: Option[String] = None,
    domains: Vector[String] = Vector.empty,
    latestDeploymentUrl: Option[String] = None,
    latestDeploymentStage: Option[String] = None,
    createdOn: Option[String] = None
) derives JsonModel

final case class PagesProjectDetail(
    name: String,
    subdomain: String,
    productionBranch: Option[String] = None,
    domains: Vector[PagesDomainInfo] = Vector.empty,
    latestDeployments: Vector[PagesDeploymentSummary] = Vector.empty,
    createdOn: Option[String] = None
) derives JsonModel

final case class PagesDeployRequest(
    @nonBlank project: String,
    @nonBlank directory: String,
    branch: Option[String] = None,
    commitMessage: Option[String] = None,
    customDomains: Vector[String] = Vector.empty,
    accountId: Option[String] = None
) derives JsonModel, Validator

final case class PagesDeployResult(
    project: String,
    subdomain: String,
    deploymentId: String,
    url: Option[String] = None,
    environment: Option[String] = None,
    filesTotal: Int,
    filesUploaded: Int,
    customDomains: Vector[PagesDomainInfo] = Vector.empty
) derives JsonModel
