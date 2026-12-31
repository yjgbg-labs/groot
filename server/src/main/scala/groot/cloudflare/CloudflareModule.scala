package groot.cloudflare

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.kv.KvService
import io.circe.Json
import java.net.http.HttpClient

object CloudflareModule extends GrootModule[(KvService, HttpClient), CloudflareService], Configured["cloudflare", CloudflareConfig]:
  override def service(in: (KvService, HttpClient)): ConfigRegistry ?=> Resource[IO, CloudflareService] =
    val (kv, http) = in
    CloudflareService.resource(kv, config = currentConfig, httpClient = Some(http))

  override def routes(service: CloudflareService): CommandsScope ?=> Unit = commands("cloudflare") {
    description("Manage Cloudflare accounts, zones, DNS records, Workers, Pages, D1 databases and raw REST/GraphQL APIs")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid Cloudflare parameter or missing account/zone context") }
    val unauth = response.json[ErrorBody](401) { description("Not logged in to Cloudflare or API token invalid/expired") }
    val forbidden = response.json[ErrorBody](403) { description("Cloudflare API token lacks required permission") }
    val missing = response.json[ErrorBody](404) { description("Cloudflare zone, DNS record, Worker or D1 database not found") }
    val conflict = response.json[ErrorBody](409) { description("Cloudflare resource conflict (e.g. duplicate DNS record)") }
    val large = response.json[ErrorBody](413) { description("Worker bundle or Cloudflare response exceeds configured byte limit") }
    val rateLimited = response.json[ErrorBody](429) { description("Cloudflare API rate limit exceeded") }
    val upstream = response.json[ErrorBody](502) { description("Cloudflare API or GraphQL upstream error") }
    val timedOut = response.json[ErrorBody](504) { description("Cloudflare API request timed out") }

    recover { case e: CloudflareFailure =>
      val b = ErrorBody(e.code, e.getMessage)
      e.code match
        case "invalid_cloudflare"         => invalid(b)
        case "cloudflare_unauthenticated" => unauth(b)
        case "cloudflare_forbidden"       => forbidden(b)
        case "cloudflare_not_found"       => missing(b)
        case "cloudflare_conflict"        => conflict(b)
        case "cloudflare_limit"           => large(b)
        case "cloudflare_rate_limited"    => rateLimited(b)
        case "cloudflare_timeout"         => timedOut(b)
        case _                            => upstream(b)
    }

    command[WhoamiResult]("login") {
      exposeOn(cli)
      description("Verify a Cloudflare User or Account API Token, discover accounts/zones and persist to KV (cloudflare:state)")
      val token = param[String]("token", "Cloudflare API Token") { minLength(10); logSkip() }
      val accountId = param[Option[String]]("accountId", "Optional default Cloudflare account ID override")
      val defaultZone = param[Option[String]]("defaultZone", "Optional default zone domain name or zone ID")
      handle { service.login(token.value, accountId.value, defaultZone.value) }
    }

    command[LogoutResult]("logout") {
      exposeOn(cli)
      description("Clear the persisted Cloudflare API Token and cached context from KV (cloudflare:state)")
      handle { service.logout }
    }

    command[WhoamiResult]("whoami") {
      description("Inspect the active Cloudflare API Token status, discovered accounts, default account ID and default zone")
      handle { service.whoami }
    }

    command[ApiResponse]("api") {
      description("Send an authenticated Cloudflare v4 REST API request; supports {account_id}/{zone_id} path placeholders and pagination")
      val input = body[ApiRequest]("HTTP method, v4 path, query, headers, JSON/raw body, unwrapResult flag and optional accountId/zone overrides") { logSkip() }
      handle { service.api(input.value) }
    }

    command[Json]("graphql") {
      description("Execute an authenticated Cloudflare Analytics GraphQL query and return its data object")
      val input = body[GraphqlRequest]("GraphQL query string and variables map") { logSkip() }
      handle { service.graphql(input.value) }
    }

    commands("account") {
      description("List accessible Cloudflare accounts and switch the default account")
      command[Vector[AccountSummary]]("list") {
        description("List Cloudflare accounts accessible by the active API Token")
        handle { service.accountList }
      }
      command[DefaultAccountResult]("use") {
        description("Verify and persist the default Cloudflare accountId in KV (cloudflare:state)")
        val accountId = param[String]("accountId", "Cloudflare 32-hex account ID") { minLength(1) }
        handle { service.accountUse(accountId.value) }
      }
    }

    commands("zone") {
      description("List Cloudflare zones, inspect zone metadata and purge edge cache")
      command[Vector[ZoneSummary]]("list") {
        description("List zones with status, plan and nameservers")
        val status = param[Option[String]]("status", "Optional zone status filter (e.g. active, pending)")
        val name = param[Option[String]]("name", "Optional exact domain name filter")
        handle { service.zoneList(status.value, name.value) }
      }
      command[ZoneDetail]("get") {
        description("Read zone details by domain name or zoneId (defaults to active default zone)")
        val zone = param[Option[String]]("zone", "Domain name (e.g. example.com) or 32-hex zoneId")
        handle { service.zoneGet(zone.value) }
      }
      command[CloudflareActionAck]("purgeCache") {
        description("Purge Cloudflare edge cache (purgeEverything or selective files/hosts/prefixes/tags)")
        val zone = param[Option[String]]("zone", "Domain name or zoneId; defaults to active default zone")
        val purgeEverything = param[Boolean]("purgeEverything", "Purge all cached assets in the zone") { default(false) }
        val files = param[Vector[String]]("files", "Exact URLs to purge")
        val hosts = param[Vector[String]]("hosts", "Hostnames to purge")
        val prefixes = param[Vector[String]]("prefixes", "URL prefixes to purge")
        val tags = param[Vector[String]]("tags", "Cache-Tag values to purge")
        handle {
          service.zonePurgeCache(
            PurgeCacheRequest(zone.value, purgeEverything.value, files.value, hosts.value, prefixes.value, tags.value)
          )
        }
      }
    }

    commands("dns") {
      description("List, create, update, idempotently upsert and delete Cloudflare DNS records")
      command[Vector[DnsRecord]]("list") {
        description("List DNS records in a zone with optional type, name and content filters")
        val zone = param[Option[String]]("zone", "Domain name or zoneId; inferred from name suffix or default zone when omitted")
        val recordType = param[Option[String]]("recordType", "Optional DNS record type filter (e.g. A, AAAA, CNAME, TXT, MX)")
        val name = param[Option[String]]("name", "Optional full hostname filter")
        val content = param[Option[String]]("content", "Optional record content filter")
        handle { service.dnsList(zone.value, recordType.value, name.value, content.value) }
      }
      command[DnsUpsertResult]("upsert") {
        description("Idempotently create or update a single DNS record matching (name, recordType)")
        val name = param[String]("name", "Record name ('@', relative subdomain or FQDN)") { minLength(1) }
        val recordType = param[String]("recordType", "DNS record type (e.g. A, AAAA, CNAME, TXT, MX)") { minLength(1) }
        val content = param[String]("content", "DNS record target/content") { minLength(1) }
        val zone = param[Option[String]]("zone", "Optional domain name or zoneId")
        val proxied = param[Boolean]("proxied", "Proxy traffic through Cloudflare") { default(false) }
        val ttl = param[Int]("ttl", "TTL in seconds (1 = automatic)") { default(1); minimum(1) }
        val priority = param[Option[Int]]("priority", "Optional priority for MX/SRV records")
        val comment = param[Option[String]]("comment", "Optional record comment")
        handle {
          service.dnsUpsert(
            DnsMutationRequest(name.value, recordType.value, content.value, zone.value, proxied.value, ttl.value, priority.value, comment.value)
          )
        }
      }
      command[DnsRecord]("create") {
        description("Create a new DNS record (allows multiple records sharing the same name and type)")
        val name = param[String]("name", "Record name ('@', relative subdomain or FQDN)") { minLength(1) }
        val recordType = param[String]("recordType", "DNS record type (e.g. A, AAAA, CNAME, TXT, MX)") { minLength(1) }
        val content = param[String]("content", "DNS record target/content") { minLength(1) }
        val zone = param[Option[String]]("zone", "Optional domain name or zoneId")
        val proxied = param[Boolean]("proxied", "Proxy traffic through Cloudflare") { default(false) }
        val ttl = param[Int]("ttl", "TTL in seconds (1 = automatic)") { default(1); minimum(1) }
        val priority = param[Option[Int]]("priority", "Optional priority for MX/SRV records")
        val comment = param[Option[String]]("comment", "Optional record comment")
        handle {
          service.dnsCreate(
            DnsMutationRequest(name.value, recordType.value, content.value, zone.value, proxied.value, ttl.value, priority.value, comment.value)
          )
        }
      }
      command[DnsRecord]("update") {
        description("Update an existing DNS record by recordId")
        val recordId = param[String]("recordId", "Target DNS record ID") { minLength(1) }
        val name = param[String]("name", "Record name ('@', relative subdomain or FQDN)") { minLength(1) }
        val recordType = param[String]("recordType", "DNS record type (e.g. A, AAAA, CNAME, TXT, MX)") { minLength(1) }
        val content = param[String]("content", "DNS record target/content") { minLength(1) }
        val zone = param[Option[String]]("zone", "Optional domain name or zoneId")
        val proxied = param[Boolean]("proxied", "Proxy traffic through Cloudflare") { default(false) }
        val ttl = param[Int]("ttl", "TTL in seconds (1 = automatic)") { default(1); minimum(1) }
        val priority = param[Option[Int]]("priority", "Optional priority for MX/SRV records")
        val comment = param[Option[String]]("comment", "Optional record comment")
        handle {
          service.dnsUpdate(
            DnsUpdateRequest(recordId.value, name.value, recordType.value, content.value, zone.value, proxied.value, ttl.value, priority.value, comment.value)
          )
        }
      }
      command[CloudflareActionAck]("delete") {
        description("Delete a DNS record by recordId or unique (name, recordType)")
        val recordId = param[Option[String]]("recordId", "DNS record ID")
        val name = param[Option[String]]("name", "Record name when recordId is omitted")
        val recordType = param[Option[String]]("recordType", "Record type when recordId is omitted")
        val zone = param[Option[String]]("zone", "Optional domain name or zoneId")
        handle { service.dnsDelete(recordId.value, name.value, recordType.value, zone.value) }
      }
    }

    commands("worker") {
      description("List, inspect, deploy ES module Workers, manage secrets and delete Workers with route cleanup")
      command[Vector[WorkerSummary]]("list") {
        description("List Workers in the account with attached custom domains and routes")
        val accountId = param[Option[String]]("accountId", "Optional Cloudflare accountId override")
        handle { service.workerList(accountId.value) }
      }
      command[WorkerDetail]("get") {
        description("Read Worker compatibility settings, bindings, observability, custom domains and routes")
        val name = param[String]("name", "Worker script name") { minLength(1) }
        val accountId = param[Option[String]]("accountId", "Optional Cloudflare accountId override")
        handle { service.workerGet(name.value, accountId.value) }
      }
      command[WorkerDeployResult]("deploy") {
        description("Deploy an ES Module Worker from inline code or local scriptPath with bindings and optional customDomains")
        val input = body[WorkerDeployRequest]("Worker name, inline code or scriptPath, compatibility settings, bindings, observability and customDomains") { logSkip() }
        handle { service.workerDeploy(input.value) }
      }
      command[CloudflareActionAck]("delete") {
        description("Delete a Worker script and optionally clean up attached custom domains, routes and 100:: placeholder DNS records")
        val name = param[String]("name", "Worker script name") { minLength(1) }
        val cleanRoutesAndDomains = param[Boolean]("cleanRoutesAndDomains", "Remove attached custom domains, routes and 100:: placeholder records first") { default(true) }
        val force = param[Boolean]("force", "Force deletion even when referenced by service bindings") { default(false) }
        val accountId = param[Option[String]]("accountId", "Optional Cloudflare accountId override")
        handle { service.workerDelete(name.value, cleanRoutesAndDomains.value, force.value, accountId.value) }
      }
      command[CloudflareActionAck]("secretPut") {
        description("Create or update an encrypted secret_text binding on a Worker")
        val input = body[WorkerSecretPutRequest]("Target workerName, secretName and plaintext secretValue") { logSkip() }
        handle { service.workerSecretPut(input.value) }
      }
      command[CloudflareActionAck]("secretDelete") {
        description("Delete a secret binding from a Worker")
        val workerName = param[String]("workerName", "Worker script name") { minLength(1) }
        val secretName = param[String]("secretName", "Secret variable name") { minLength(1) }
        val accountId = param[Option[String]]("accountId", "Optional Cloudflare accountId override")
        handle { service.workerSecretDelete(workerName.value, secretName.value, accountId.value) }
      }
    }

    commands("d1") {
      description("List D1 SQLite databases and execute parameterized SQL queries")
      command[Vector[D1DatabaseSummary]]("list") {
        description("List D1 databases in the account with UUID and file size")
        val accountId = param[Option[String]]("accountId", "Optional Cloudflare accountId override")
        handle { service.d1List(accountId.value) }
      }
      command[Vector[D1StatementResult]]("query") {
        description("Execute a parameterized SQL query against a D1 database (by name or UUID)")
        val input = body[D1QueryRequest]("Target D1 database name or UUID, SQL query string and optional positional params") { logSkip() }
        handle { service.d1Query(input.value) }
      }
    }

    commands("pages") {
      description("List, inspect, deploy static directories via Direct Upload (with optional customDomains) and delete Cloudflare Pages projects")
      command[Vector[PagesProjectSummary]]("list") {
        description("List Cloudflare Pages projects in the account with domains and latest deployment status")
        val accountId = param[Option[String]]("accountId", "Optional Cloudflare accountId override")
        handle { service.pagesList(accountId.value) }
      }
      command[PagesProjectDetail]("get") {
        description("Inspect a Cloudflare Pages project, custom domains and recent deployments")
        val name = param[String]("name", "Pages project name") { minLength(1) }
        val accountId = param[Option[String]]("accountId", "Optional Cloudflare accountId override")
        handle { service.pagesGet(name.value, accountId.value) }
      }
      command[PagesDeployResult]("deploy") {
        description("Deploy a local static directory to Cloudflare Pages via incremental Direct Upload; auto-creates the project and optionally attaches customDomains with proxied CNAMEs")
        val input = body[PagesDeployRequest]("Pages project name, local static directory path, optional branch, commitMessage and customDomains") { logSkip() }
        handle { service.pagesDeploy(input.value) }
      }
      command[CloudflareActionAck]("delete") {
        description("Delete a Cloudflare Pages project and optionally clean up attached custom domains and CNAME records")
        val name = param[String]("name", "Pages project name") { minLength(1) }
        val cleanDomains = param[Boolean]("cleanDomains", "Remove attached custom domains and CNAME records first") { default(true) }
        val accountId = param[Option[String]]("accountId", "Optional Cloudflare accountId override")
        handle { service.pagesDelete(name.value, cleanDomains.value, accountId.value) }
      }
    }
  }
