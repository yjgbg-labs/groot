package groot.cloudflare

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import framework.validation.Contracts
import groot.core.kv.KvService
import io.circe.Json
import io.circe.syntax.*
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Locale
import scala.jdk.CollectionConverters.*

final class CloudflareService private (
    kv: KvService,
    stateRef: Ref[IO, StoredCloudflareState],
    mutex: Mutex[IO],
    client: CloudflareClient,
    config: IO[CloudflareConfig]
):
  import CloudflareService.*

  private def requireToken: IO[(CloudflareConfig, String, StoredCloudflareState)] =
    for
      cfg <- config
      st <- stateRef.get
      raw = st.apiToken.map(_.trim).getOrElse("")
      token <- IO(CloudflareClient.sanitizeToken(raw))
    yield (cfg, token, st)

  private def modifyState(f: StoredCloudflareState => StoredCloudflareState): IO[StoredCloudflareState] =
    mutex.lock.surround {
      for
        cur <- stateRef.get
        next = f(cur)
        _ <- kv.putJson(StateKey, next) *> stateRef.set(next)
      yield next
    }

  def login(
      rawToken: String,
      defaultAccountId: Option[String] = None,
      defaultZone: Option[String] = None
  ): IO[WhoamiResult] =
    for
      cfg <- config
      cleanToken <- IO(CloudflareClient.sanitizeToken(rawToken))
      accounts <- fetchAccounts(cleanToken)
      explicitAcc = defaultAccountId.map(_.trim).filter(_.nonEmpty)
      _ <- explicitAcc.traverse_ { accId =>
        if accounts.nonEmpty && !accounts.exists(_.id == accId) then
          IO.raiseError(CloudflareFailure("invalid_cloudflare", s"Account '$accId' not accessible by this token"))
        else IO.unit
      }
      candidateAcc = explicitAcc.orElse(accounts.headOption.map(_.id))
      (tokType, tokId, status, expiresOn, userEmail) <- verifyToken(cleanToken, candidateAcc)
      _ <- IO.raiseUnless(status.equalsIgnoreCase("active"))(
        CloudflareFailure("cloudflare_unauthenticated", s"Cloudflare API token status is '$status' (expected 'active')")
      )
      zones <- fetchZonesGracefully(cleanToken)
      resolvedZoneId <- defaultZone.map(_.trim).filter(_.nonEmpty) match
        case None => IO.pure(None)
        case Some(z) =>
          resolveZoneFromInput(cleanToken, z, zones).map(Some(_))
      now <- IO.realTimeInstant
      updated <- modifyState { prev =>
        val chosenAcc = explicitAcc
          .orElse(prev.defaultAccountId.filter(id => accounts.exists(_.id == id)))
          .orElse(Option.when(accounts.size == 1)(accounts.head.id))
        val chosenZone = resolvedZoneId
          .orElse(prev.defaultZoneId.filter(id => zones.exists(_.id == id)))
          .orElse(Option.when(zones.size == 1)(zones.head.id))
        StoredCloudflareState(
          apiToken = Some(cleanToken),
          tokenId = tokId,
          tokenType = Some(tokType),
          userEmail = userEmail,
          defaultAccountId = chosenAcc,
          defaultZoneId = chosenZone,
          accounts = accounts,
          zones = zones,
          updatedAt = Some(now.toString)
        )
      }
    yield buildWhoami(cfg, status, tokType, tokId, expiresOn, updated)

  def logout: IO[LogoutResult] =
    mutex.lock.surround {
      for
        prev <- stateRef.get
        now <- IO.realTimeInstant
        cleared = StoredCloudflareState(updatedAt = Some(now.toString))
        _ <- kv.putJson(StateKey, cleared) *> stateRef.set(cleared)
      yield LogoutResult(
        loggedOut = prev.apiToken.exists(_.nonEmpty),
        userEmail = prev.userEmail,
        defaultAccountId = prev.defaultAccountId
      )
    }

  def whoami: IO[WhoamiResult] =
    for
      (cfg, token, st) <- requireToken
      accounts <- fetchAccounts(token)
      candidateAcc = st.defaultAccountId.orElse(accounts.headOption.map(_.id))
      (tokType, tokId, status, expiresOn, emailOpt) <- verifyToken(token, candidateAcc)
      zones <- fetchZonesGracefully(token)
      now <- IO.realTimeInstant
      updated <- modifyState { cur =>
        val chosenAcc = cur.defaultAccountId.filter(id => accounts.exists(_.id == id))
          .orElse(Option.when(accounts.size == 1)(accounts.head.id))
        val chosenZone = cur.defaultZoneId.filter(id => zones.exists(_.id == id))
          .orElse(Option.when(zones.size == 1)(zones.head.id))
        cur.copy(
          tokenId = tokId.orElse(cur.tokenId),
          tokenType = Some(tokType),
          userEmail = emailOpt.orElse(cur.userEmail),
          defaultAccountId = chosenAcc,
          defaultZoneId = chosenZone,
          accounts = accounts,
          zones = if zones.nonEmpty then zones else cur.zones,
          updatedAt = Some(now.toString)
        )
      }
    yield buildWhoami(cfg, status, tokType, tokId, expiresOn, updated)

  def accountList: IO[Vector[AccountSummary]] =
    for
      (_, token, _) <- requireToken
      accounts <- fetchAccounts(token)
      now <- IO.realTimeInstant
      _ <- modifyState { cur =>
        val chosenAcc = cur.defaultAccountId.filter(id => accounts.exists(_.id == id))
          .orElse(Option.when(accounts.size == 1)(accounts.head.id))
        cur.copy(defaultAccountId = chosenAcc, accounts = accounts, updatedAt = Some(now.toString))
      }
    yield accounts

  def accountUse(accountId: String): IO[DefaultAccountResult] =
    val clean = Option(accountId).map(_.trim).getOrElse("")
    if clean.isEmpty then IO.raiseError(CloudflareFailure("invalid_cloudflare", "accountId must not be blank"))
    else
      for
        (_, token, _) <- requireToken
        json <- client.getJson(token, s"/accounts/$clean")
        summary = parseAccountSummary(json)
        now <- IO.realTimeInstant
        _ <- modifyState { cur =>
          val merged = (cur.accounts.filterNot(_.id == summary.id) :+ summary).sortBy(_.name)
          cur.copy(defaultAccountId = Some(summary.id), accounts = merged, updatedAt = Some(now.toString))
        }
      yield DefaultAccountResult(defaultAccountId = summary.id, account = summary)

  def zoneList(status: Option[String] = None, name: Option[String] = None): IO[Vector[ZoneSummary]] =
    for
      (_, token, _) <- requireToken
      q = List(
        Some("per_page" -> "50"),
        status.map(_.trim).filter(_.nonEmpty).map("status" -> _),
        name.map(_.trim).filter(_.nonEmpty).map("name" -> _)
      ).flatten.toMap
      env <- client.paginate(token, "/zones", query = q, maxPages = 5)
      zones = env.result.asArray.getOrElse(Vector.empty).map(parseZoneSummary)
      now <- IO.realTimeInstant
      _ <- if status.isEmpty && name.isEmpty then
        modifyState { cur =>
          val chosenZone = cur.defaultZoneId.filter(id => zones.exists(_.id == id))
            .orElse(Option.when(zones.size == 1)(zones.head.id))
          cur.copy(defaultZoneId = chosenZone, zones = zones, updatedAt = Some(now.toString))
        }.void
      else IO.unit
    yield zones

  def zoneGet(zone: Option[String] = None): IO[ZoneDetail] =
    for
      (_, token, _) <- requireToken
      zoneId <- resolveZoneId(token, zone, hostnameHint = None)
      json <- client.getJson(token, s"/zones/$zoneId")
    yield parseZoneDetail(json)

  def zonePurgeCache(req: PurgeCacheRequest): IO[CloudflareActionAck] =
    val hasTargets = req.files.nonEmpty || req.hosts.nonEmpty || req.prefixes.nonEmpty || req.tags.nonEmpty
    if !req.purgeEverything && !hasTargets then
      IO.raiseError(
        CloudflareFailure("invalid_cloudflare", "Specify purgeEverything=true or at least one of files, hosts, prefixes, tags")
      )
    else if req.purgeEverything && hasTargets then
      IO.raiseError(
        CloudflareFailure("invalid_cloudflare", "purgeEverything=true cannot be combined with selective files/hosts/prefixes/tags")
      )
    else
      for
        (_, token, _) <- requireToken
        zoneId <- resolveZoneId(token, req.zone, hostnameHint = req.hosts.headOption)
        payload =
          if req.purgeEverything then Json.obj("purge_everything" -> Json.True)
          else
            val fields = List(
              Option.when(req.files.nonEmpty)("files" -> req.files.asJson),
              Option.when(req.hosts.nonEmpty)("hosts" -> req.hosts.asJson),
              Option.when(req.prefixes.nonEmpty)("prefixes" -> req.prefixes.asJson),
              Option.when(req.tags.nonEmpty)("tags" -> req.tags.asJson)
            ).flatten
            Json.obj(fields*)
        env <- client.request(token, "POST", s"/zones/$zoneId/purge_cache", jsonBody = Some(payload))
        purgeId = env.result.hcursor.get[String]("id").toOption
      yield CloudflareActionAck(ok = true, id = purgeId, message = s"Purged cache for zone $zoneId")

  def dnsList(
      zone: Option[String] = None,
      recordType: Option[String] = None,
      name: Option[String] = None,
      content: Option[String] = None
  ): IO[Vector[DnsRecord]] =
    for
      (_, token, _) <- requireToken
      cleanName = name.map(_.trim.stripSuffix(".")).filter(_.nonEmpty)
      zoneId <- resolveZoneId(token, zone, hostnameHint = cleanName)
      q = List(
        Some("per_page" -> "100"),
        recordType.map(_.trim.toUpperCase(Locale.ROOT)).filter(_.nonEmpty).map("type" -> _),
        cleanName.map("name" -> _),
        content.map(_.trim).filter(_.nonEmpty).map("content" -> _)
      ).flatten.toMap
      env <- client.paginate(token, s"/zones/$zoneId/dns_records", query = q, maxPages = 10)
    yield env.result.asArray.getOrElse(Vector.empty).map(j => parseDnsRecord(j, zoneId))

  def dnsCreate(req: DnsMutationRequest): IO[DnsRecord] =
    validateDnsMutation(req.name, req.recordType, req.content, req.ttl) *> (for
      (_, token, _) <- requireToken
      zoneId <- resolveZoneId(token, req.zone, hostnameHint = Some(req.name.trim))
      zoneName <- lookupZoneName(token, zoneId)
      fqdn = qualifyRecordName(req.name, zoneName)
      payload = buildDnsPayload(fqdn, req.recordType, req.content, req.proxied, req.ttl, req.priority, req.comment)
      env <- client.request(token, "POST", s"/zones/$zoneId/dns_records", jsonBody = Some(payload))
    yield parseDnsRecord(env.result, zoneId))

  def dnsUpdate(req: DnsUpdateRequest): IO[DnsRecord] =
    val rid = Option(req.recordId).map(_.trim).getOrElse("")
    if rid.isEmpty then IO.raiseError(CloudflareFailure("invalid_cloudflare", "recordId must not be blank"))
    else
      validateDnsMutation(req.name, req.recordType, req.content, req.ttl) *> (for
        (_, token, _) <- requireToken
        zoneId <- resolveZoneId(token, req.zone, hostnameHint = Some(req.name.trim))
        zoneName <- lookupZoneName(token, zoneId)
        fqdn = qualifyRecordName(req.name, zoneName)
        payload = buildDnsPayload(fqdn, req.recordType, req.content, req.proxied, req.ttl, req.priority, req.comment)
        env <- client.request(token, "PUT", s"/zones/$zoneId/dns_records/$rid", jsonBody = Some(payload))
      yield parseDnsRecord(env.result, zoneId))

  def dnsUpsert(req: DnsMutationRequest): IO[DnsUpsertResult] =
    validateDnsMutation(req.name, req.recordType, req.content, req.ttl) *> (for
      (_, token, _) <- requireToken
      zoneId <- resolveZoneId(token, req.zone, hostnameHint = Some(req.name.trim))
      zoneName <- lookupZoneName(token, zoneId)
      fqdn = qualifyRecordName(req.name, zoneName)
      upperType = req.recordType.trim.toUpperCase(Locale.ROOT)
      existingEnv <- client.request(
        token,
        "GET",
        s"/zones/$zoneId/dns_records",
        query = Map("name" -> fqdn, "type" -> upperType, "per_page" -> "10")
      )
      matches = existingEnv.result.asArray.getOrElse(Vector.empty).map(j => parseDnsRecord(j, zoneId))
      _ <- IO.raiseWhen(matches.size > 1)(
        CloudflareFailure(
          "cloudflare_conflict",
          s"Multiple ($upperType) DNS records exist for '$fqdn'; use dns.update with explicit recordId"
        )
      )
      payload = buildDnsPayload(fqdn, upperType, req.content, req.proxied, req.ttl, req.priority, req.comment)
      result <- matches.headOption match
        case Some(cur) =>
          client.request(token, "PUT", s"/zones/$zoneId/dns_records/${cur.id}", jsonBody = Some(payload))
            .map(env => DnsUpsertResult("updated", parseDnsRecord(env.result, zoneId)))
        case None =>
          client.request(token, "POST", s"/zones/$zoneId/dns_records", jsonBody = Some(payload))
            .map(env => DnsUpsertResult("created", parseDnsRecord(env.result, zoneId)))
    yield result)

  def dnsDelete(
      recordId: Option[String] = None,
      name: Option[String] = None,
      recordType: Option[String] = None,
      zone: Option[String] = None
  ): IO[CloudflareActionAck] =
    for
      (_, token, _) <- requireToken
      cleanId = recordId.map(_.trim).filter(_.nonEmpty)
      cleanName = name.map(_.trim.stripSuffix(".")).filter(_.nonEmpty)
      cleanType = recordType.map(_.trim.toUpperCase(Locale.ROOT)).filter(_.nonEmpty)
      zoneId <- resolveZoneId(token, zone, hostnameHint = cleanName)
      targetId <- cleanId match
        case Some(id) => IO.pure(id)
        case None =>
          (cleanName, cleanType) match
            case (Some(n), Some(t)) =>
              for
                zoneName <- lookupZoneName(token, zoneId)
                fqdn = qualifyRecordName(n, zoneName)
                env <- client.request(
                  token,
                  "GET",
                  s"/zones/$zoneId/dns_records",
                  query = Map("name" -> fqdn, "type" -> t, "per_page" -> "10")
                )
                items = env.result.asArray.getOrElse(Vector.empty).map(j => parseDnsRecord(j, zoneId))
                id <- items match
                  case Vector(single) => IO.pure(single.id)
                  case Vector() =>
                    IO.raiseError(CloudflareFailure("cloudflare_not_found", s"No $t DNS record found for '$fqdn'"))
                  case many =>
                    IO.raiseError(
                      CloudflareFailure(
                        "cloudflare_conflict",
                        s"Found ${many.size} $t records for '$fqdn'; pass explicit recordId"
                      )
                    )
              yield id
            case _ =>
              IO.raiseError(CloudflareFailure("invalid_cloudflare", "Provide recordId or both name and recordType"))
      _ <- client.request(token, "DELETE", s"/zones/$zoneId/dns_records/$targetId")
    yield CloudflareActionAck(ok = true, id = Some(targetId), message = s"Deleted DNS record $targetId in zone $zoneId")

  def workerList(accountId: Option[String] = None): IO[Vector[WorkerSummary]] =
    for
      (_, token, _) <- requireToken
      accId <- resolveAccountId(token, accountId)
      scriptsJson <- client.getJson(token, s"/accounts/$accId/workers/scripts")
      domainsJson <- client.getJson(token, s"/accounts/$accId/workers/domains").handleError(_ => Json.arr())
      domainsByService = domainsJson.asArray.getOrElse(Vector.empty).map(parseWorkerDomain).groupBy(_.service)
    yield scriptsJson.asArray.getOrElse(Vector.empty).map { item =>
      val c = item.hcursor
      val name = c.get[String]("id").getOrElse("")
      val inlineRoutes = c.downField("routes").focus.flatMap(_.asArray).getOrElse(Vector.empty)
        .flatMap(_.hcursor.get[String]("pattern").toOption)
      val customDoms = domainsByService.getOrElse(name, Vector.empty).map(_.hostname)
      val obsEnabled = c.downField("observability").get[Boolean]("enabled").getOrElse(false)
      WorkerSummary(
        name = name,
        compatibilityDate = c.get[String]("compatibility_date").toOption,
        usageModel = c.get[String]("usage_model").toOption,
        hasModules = c.get[Boolean]("has_modules").getOrElse(true),
        observabilityEnabled = obsEnabled,
        customDomains = customDoms,
        routes = inlineRoutes,
        modifiedOn = c.get[String]("modified_on").toOption
      )
    }

  def workerGet(name: String, accountId: Option[String] = None): IO[WorkerDetail] =
    val clean = validateWorkerName(name)
    for
      (_, token, _) <- requireToken
      accId <- resolveAccountId(token, accountId)
      scriptsJson <- client.getJson(token, s"/accounts/$accId/workers/scripts")
      scriptMetaOpt = scriptsJson.asArray.getOrElse(Vector.empty).find(_.hcursor.get[String]("id").contains(clean))
      settingsJson <- client.getJson(token, s"/accounts/$accId/workers/scripts/$clean/settings")
      domainsJson <- client.getJson(token, s"/accounts/$accId/workers/domains", Map("service" -> clean)).handleError(_ => Json.arr())
      domains = domainsJson.asArray.getOrElse(Vector.empty).map(parseWorkerDomain).filter(_.service == clean)
      inlineRoutes = scriptMetaOpt.toVector
        .flatMap(_.hcursor.downField("routes").focus.flatMap(_.asArray).getOrElse(Vector.empty))
        .map(r => WorkerRouteItem(
          id = r.hcursor.get[String]("id").getOrElse(""),
          pattern = r.hcursor.get[String]("pattern").getOrElse(""),
          script = r.hcursor.get[String]("script").toOption
        ))
      sc = settingsJson.hcursor
      mc = scriptMetaOpt.map(_.hcursor)
      obs = sc.downField("observability").get[Boolean]("enabled").toOption
        .orElse(mc.flatMap(_.downField("observability").get[Boolean]("enabled").toOption))
        .getOrElse(false)
    yield WorkerDetail(
      name = clean,
      compatibilityDate = sc.get[String]("compatibility_date").toOption.orElse(mc.flatMap(_.get[String]("compatibility_date").toOption)),
      compatibilityFlags = sc.get[Vector[String]]("compatibility_flags").getOrElse(Vector.empty),
      usageModel = sc.get[String]("usage_model").toOption.orElse(mc.flatMap(_.get[String]("usage_model").toOption)),
      observabilityEnabled = obs,
      bindings = sc.downField("bindings").focus.flatMap(_.asArray).getOrElse(Vector.empty),
      customDomains = domains,
      routes = inlineRoutes,
      createdOn = mc.flatMap(_.get[String]("created_on").toOption),
      modifiedOn = mc.flatMap(_.get[String]("modified_on").toOption)
    )

  def workerDeploy(req: WorkerDeployRequest): IO[WorkerDeployResult] =
    val cleanName = validateWorkerName(req.name)
    val mainMod = Option(req.mainModule).map(_.trim).filter(_.nonEmpty).getOrElse("worker.js")
    for
      (cfg, token, _) <- requireToken
      codeBytes <- resolveWorkerSource(req.code, req.scriptPath, cfg.maxUploadBytes)
      accId <- resolveAccountId(token, req.accountId)
      existingBindings <- if req.keepBindings then
        client.getJson(token, s"/accounts/$accId/workers/scripts/$cleanName/settings")
          .map(_.hcursor.downField("bindings").focus.flatMap(_.asArray).getOrElse(Vector.empty))
          .handleError(_ => Vector.empty)
      else IO.pure(Vector.empty)
      newBindings = req.bindings.map(encodeBindingSpec)
      newNames = req.bindings.map(_.name).toSet
      mergedBindings = existingBindings.filterNot(b => b.hcursor.get[String]("name").toOption.exists(newNames.contains)) ++ newBindings
      metadata = Json.obj(
        "main_module" -> Json.fromString(mainMod),
        "compatibility_date" -> Json.fromString(req.compatibilityDate.trim),
        "compatibility_flags" -> req.compatibilityFlags.asJson,
        "bindings" -> Json.fromValues(mergedBindings),
        "observability" -> Json.obj("enabled" -> Json.fromBoolean(req.observability))
      )
      parts = Vector(
        MultipartPart("metadata", None, "application/json", metadata.noSpaces.getBytes(UTF_8)),
        MultipartPart(mainMod, Some(mainMod), "application/javascript+module", codeBytes)
      )
      env <- client.requestMultipart(token, "PUT", s"/accounts/$accId/workers/scripts/$cleanName", parts)
      attached <- req.customDomains.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty).distinct.traverse { host =>
        for
          zid <- resolveZoneId(token, None, hostnameHint = Some(host))
          domEnv <- client.request(
            token,
            "PUT",
            s"/accounts/$accId/workers/domains",
            jsonBody = Some(
              Json.obj(
                "zone_id" -> Json.fromString(zid),
                "hostname" -> Json.fromString(host),
                "service" -> Json.fromString(cleanName),
                "environment" -> Json.fromString("production")
              )
            )
          )
        yield parseWorkerDomain(domEnv.result)
      }
      rc = env.result.hcursor
    yield WorkerDeployResult(
      name = cleanName,
      id = rc.get[String]("id").toOption,
      etag = rc.get[String]("etag").toOption,
      compatibilityDate = req.compatibilityDate.trim,
      customDomains = attached
    )

  def workerDelete(
      name: String,
      cleanRoutesAndDomains: Boolean = true,
      force: Boolean = false,
      accountId: Option[String] = None
  ): IO[CloudflareActionAck] =
    val cleanName = validateWorkerName(name)
    for
      (_, token, _) <- requireToken
      accId <- resolveAccountId(token, accountId)
      _ <- if cleanRoutesAndDomains then cleanupWorkerAttachments(token, accId, cleanName) else IO.unit
      q = if force then Map("force" -> "true") else Map.empty[String, String]
      _ <- client.request(token, "DELETE", s"/accounts/$accId/workers/scripts/$cleanName", query = q)
    yield CloudflareActionAck(ok = true, id = Some(cleanName), message = s"Deleted Worker '$cleanName'")

  def workerSecretPut(req: WorkerSecretPutRequest): IO[CloudflareActionAck] =
    val wName = validateWorkerName(req.workerName)
    val sName = Option(req.secretName).map(_.trim).getOrElse("")
    if sName.isEmpty then IO.raiseError(CloudflareFailure("invalid_cloudflare", "secretName must not be blank"))
    else
      for
        (_, token, _) <- requireToken
        accId <- resolveAccountId(token, req.accountId)
        payload = Json.obj(
          "name" -> Json.fromString(sName),
          "text" -> Json.fromString(Option(req.secretValue).getOrElse("")),
          "type" -> Json.fromString("secret_text")
        )
        _ <- client.request(token, "PUT", s"/accounts/$accId/workers/scripts/$wName/secrets", jsonBody = Some(payload))
      yield CloudflareActionAck(ok = true, id = Some(sName), message = s"Updated secret '$sName' on Worker '$wName'")

  def workerSecretDelete(
      workerName: String,
      secretName: String,
      accountId: Option[String] = None
  ): IO[CloudflareActionAck] =
    val wName = validateWorkerName(workerName)
    val sName = Option(secretName).map(_.trim).getOrElse("")
    if sName.isEmpty then IO.raiseError(CloudflareFailure("invalid_cloudflare", "secretName must not be blank"))
    else
      for
        (_, token, _) <- requireToken
        accId <- resolveAccountId(token, accountId)
        _ <- client.request(token, "DELETE", s"/accounts/$accId/workers/scripts/$wName/secrets/$sName")
      yield CloudflareActionAck(ok = true, id = Some(sName), message = s"Deleted secret '$sName' from Worker '$wName'")

  def d1List(accountId: Option[String] = None): IO[Vector[D1DatabaseSummary]] =
    for
      (_, token, _) <- requireToken
      accId <- resolveAccountId(token, accountId)
      env <- client.paginate(token, s"/accounts/$accId/d1/database", maxPages = 5)
    yield env.result.asArray.getOrElse(Vector.empty).map(parseD1Summary)

  def d1Query(req: D1QueryRequest): IO[Vector[D1StatementResult]] =
    val sql = Option(req.sql).map(_.trim).getOrElse("")
    if sql.isEmpty then IO.raiseError(CloudflareFailure("invalid_cloudflare", "SQL query must not be blank"))
    else
      for
        (_, token, _) <- requireToken
        accId <- resolveAccountId(token, req.accountId)
        dbId <- resolveD1Id(token, accId, req.database)
        payload = Json.obj(
          "sql" -> Json.fromString(sql),
          "params" -> req.params.asJson
        )
        env <- client.request(token, "POST", s"/accounts/$accId/d1/database/$dbId/query", jsonBody = Some(payload))
      yield env.result.asArray.getOrElse(Vector(env.result)).map { item =>
        val c = item.hcursor
        D1StatementResult(
          results = c.downField("results").focus.flatMap(_.asArray).getOrElse(Vector.empty),
          success = c.get[Boolean]("success").getOrElse(true),
          meta = c.downField("meta").focus.filterNot(_.isNull)
        )
      }

  def pagesList(accountId: Option[String] = None): IO[Vector[PagesProjectSummary]] =
    for
      (_, token, _) <- requireToken
      accId <- resolveAccountId(token, accountId)
      env <- client.paginate(token, s"/accounts/$accId/pages/projects", maxPages = 5)
    yield env.result.asArray.getOrElse(Vector.empty).map(parsePagesProjectSummary)

  def pagesGet(name: String, accountId: Option[String] = None): IO[PagesProjectDetail] =
    for
      cleanName <- IO(validatePagesProjectName(name))
      (_, token, _) <- requireToken
      accId <- resolveAccountId(token, accountId)
      projJson <- client.getJson(token, s"/accounts/$accId/pages/projects/$cleanName")
      domainsJson <- client.getJson(token, s"/accounts/$accId/pages/projects/$cleanName/domains").handleError(_ => Json.arr())
      depsJson <- client.getJson(token, s"/accounts/$accId/pages/projects/$cleanName/deployments", Map("per_page" -> "5")).handleError(_ => Json.arr())
      c = projJson.hcursor
    yield PagesProjectDetail(
      name = c.get[String]("name").getOrElse(cleanName),
      subdomain = c.get[String]("subdomain").getOrElse(s"$cleanName.pages.dev"),
      productionBranch = c.get[String]("production_branch").toOption,
      domains = domainsJson.asArray.getOrElse(Vector.empty).map(parsePagesDomain),
      latestDeployments = depsJson.asArray.getOrElse(Vector.empty).map(parsePagesDeployment),
      createdOn = c.get[String]("created_on").toOption
    )

  def pagesDeploy(req: PagesDeployRequest): IO[PagesDeployResult] =
    for
      cleanProject <- IO(validatePagesProjectName(req.project))
      (_, token, _) <- requireToken
      accId <- resolveAccountId(token, req.accountId)
      scanned <- scanPagesDirectory(req.directory)
      (assets, specialFiles) = scanned
      _ <- IO.raiseWhen(assets.isEmpty)(
        CloudflareFailure("invalid_cloudflare", s"Directory '${req.directory}' contains no deployable static files")
      )
      prodBranch = req.branch.map(_.trim).filter(_.nonEmpty).getOrElse("main")
      projJson <- ensurePagesProject(token, accId, cleanProject, prodBranch)
      subdomain = projJson.hcursor.get[String]("subdomain").getOrElse(s"$cleanProject.pages.dev")
      // 1. GET upload-token (short-lived JWT)
      tokenJson <- client.getJson(token, s"/accounts/$accId/pages/projects/$cleanProject/upload-token")
      jwt <- IO.fromOption(tokenJson.hcursor.get[String]("jwt").toOption.filter(_.nonEmpty))(
        CloudflareFailure("cloudflare_upstream", "Pages upload-token response missing jwt")
      )
      // 2. POST /pages/assets/check-missing (JWT auth)
      allHashes = assets.map(_.hash).distinct
      missingEnv <- client.request(
        jwt,
        "POST",
        "/pages/assets/check-missing",
        jsonBody = Some(Json.obj("hashes" -> allHashes.asJson))
      )
      missingSet = missingEnv.result.asArray.getOrElse(Vector.empty).flatMap(_.asString).toSet
      toUpload = assets.filter(a => missingSet.contains(a.hash)).distinctBy(_.hash)
      // 3. POST /pages/assets/upload in batches (JWT auth)
      _ <- uploadPagesAssets(jwt, toUpload)
      // 4. POST /pages/assets/upsert-hashes (JWT auth, full hash set)
      _ <- client.request(
        jwt,
        "POST",
        "/pages/assets/upsert-hashes",
        jsonBody = Some(Json.obj("hashes" -> allHashes.asJson))
      ).void.handleError(_ => ())
      // 5. POST /accounts/{acc}/pages/projects/{project}/deployments (API token multipart)
      manifestJson = Json.obj(assets.map(a => a.route -> Json.fromString(a.hash))*).noSpaces
      baseParts = Vector(
        MultipartPart("manifest", None, "application/json", manifestJson.getBytes(UTF_8))
      ) ++
        req.branch.map(_.trim).filter(_.nonEmpty).map(b => MultipartPart("branch", None, "text/plain", b.getBytes(UTF_8))) ++
        req.commitMessage.map(_.trim).filter(_.nonEmpty).map(m => MultipartPart("commit_message", None, "text/plain", m.take(250).getBytes(UTF_8))) ++
        specialFiles.map { case (fname, bytes) => MultipartPart(fname, Some(fname), "text/plain; charset=utf-8", bytes) }
      depEnv <- client.requestMultipart(token, "POST", s"/accounts/$accId/pages/projects/$cleanProject/deployments", baseParts)
      dep = parsePagesDeployment(depEnv.result)
      // 6. Optional customDomains: bind to Pages project + upsert proxied CNAME -> <subdomain>
      attachedDomains <- req.customDomains.map(_.trim.toLowerCase(Locale.ROOT).stripSuffix(".")).filter(_.nonEmpty).distinct.traverse { host =>
        attachPagesDomain(token, accId, cleanProject, subdomain, host)
      }
    yield PagesDeployResult(
      project = cleanProject,
      subdomain = subdomain,
      deploymentId = dep.id,
      url = dep.url,
      environment = dep.environment,
      filesTotal = assets.size,
      filesUploaded = toUpload.size,
      customDomains = attachedDomains
    )

  def pagesDelete(name: String, cleanDomains: Boolean = true, accountId: Option[String] = None): IO[CloudflareActionAck] =
    for
      cleanName <- IO(validatePagesProjectName(name))
      (_, token, _) <- requireToken
      accId <- resolveAccountId(token, accountId)
      _ <- IO.whenA(cleanDomains) {
        for
          projJson <- client.getJson(token, s"/accounts/$accId/pages/projects/$cleanName").handleError(_ => Json.obj())
          subdomain = projJson.hcursor.get[String]("subdomain").getOrElse(s"$cleanName.pages.dev")
          domainsJson <- client.getJson(token, s"/accounts/$accId/pages/projects/$cleanName/domains").handleError(_ => Json.arr())
          domains = domainsJson.asArray.getOrElse(Vector.empty).map(parsePagesDomain)
          _ <- domains.traverse_ { dom =>
            val host = dom.name.trim.toLowerCase(Locale.ROOT)
            val detach = client.request(token, "DELETE", s"/accounts/$accId/pages/projects/$cleanName/domains/$host").void.handleError(_ => ())
            val delDns = dnsDelete(recordId = None, name = Some(host), recordType = Some("CNAME"), zone = None).void.handleError(_ => ())
            if host.endsWith(".pages.dev") then IO.unit else detach *> delDns
          }
        yield ()
      }
      _ <- client.request(token, "DELETE", s"/accounts/$accId/pages/projects/$cleanName")
    yield CloudflareActionAck(ok = true, id = Some(cleanName), message = s"Deleted Pages project '$cleanName'")

  private final case class PagesAssetFile(route: String, path: Path, hash: String, contentType: String, sizeBytes: Long)

  private def ensurePagesProject(token: String, accId: String, name: String, prodBranch: String): IO[Json] =
    client.getJson(token, s"/accounts/$accId/pages/projects/$name").handleErrorWith {
      case e: CloudflareFailure if e.code == "cloudflare_not_found" =>
        client.request(
          token,
          "POST",
          s"/accounts/$accId/pages/projects",
          jsonBody = Some(Json.obj("name" -> Json.fromString(name), "production_branch" -> Json.fromString(prodBranch)))
        ).map(_.result)
      case other => IO.raiseError(other)
    }

  private def attachPagesDomain(
      token: String,
      accId: String,
      project: String,
      subdomain: String,
      host: String
  ): IO[PagesDomainInfo] =
    for
      domJson <- client.request(
        token,
        "POST",
        s"/accounts/$accId/pages/projects/$project/domains",
        jsonBody = Some(Json.obj("name" -> Json.fromString(host)))
      ).map(_.result).handleErrorWith {
        case e: CloudflareFailure if e.code == "cloudflare_conflict" || e.getMessage.toLowerCase(Locale.ROOT).contains("already") =>
          client.getJson(token, s"/accounts/$accId/pages/projects/$project/domains/$host").handleError(_ => Json.obj("name" -> Json.fromString(host)))
        case other => IO.raiseError(other)
      }
      _ <- dnsUpsert(DnsMutationRequest(
        name = host,
        recordType = "CNAME",
        content = subdomain,
        proxied = true,
        comment = Some(s"Managed by groot cloudflare.pages.deploy ($project)")
      ))
    yield parsePagesDomain(domJson)

  private def uploadPagesAssets(jwt: String, files: Vector[PagesAssetFile]): IO[Unit] =
    if files.isEmpty then IO.unit
    else
      val maxBatchFiles = 1000
      val maxBatchBytes = 35L * 1024L * 1024L
      def loop(remaining: List[PagesAssetFile], cur: Vector[Json], curBytes: Long): IO[Unit] =
        remaining match
          case Nil =>
            if cur.isEmpty then IO.unit
            else client.request(jwt, "POST", "/pages/assets/upload", jsonBody = Some(Json.fromValues(cur))).void
          case head :: tail =>
            IO.blocking(Files.readAllBytes(head.path)).flatMap { bytes =>
              val b64 = java.util.Base64.getEncoder.encodeToString(bytes)
              val item = Json.obj(
                "key" -> Json.fromString(head.hash),
                "value" -> Json.fromString(b64),
                "metadata" -> Json.obj("contentType" -> Json.fromString(head.contentType)),
                "base64" -> Json.True
              )
              val itemBytes = b64.length.toLong + 128L
              if cur.nonEmpty && (cur.size >= maxBatchFiles || curBytes + itemBytes > maxBatchBytes) then
                client.request(jwt, "POST", "/pages/assets/upload", jsonBody = Some(Json.fromValues(cur))).void *>
                  loop(tail, Vector(item), itemBytes)
              else
                loop(tail, cur :+ item, curBytes + itemBytes)
            }
      loop(files.toList, Vector.empty, 0L)

  private def scanPagesDirectory(dirStr: String): IO[(Vector[PagesAssetFile], Vector[(String, Array[Byte])])] =
    IO.blocking {
      val root = Path.of(dirStr.trim).toAbsolutePath.normalize()
      if !Files.isDirectory(root) then
        throw CloudflareFailure("cloudflare_not_found", s"Pages directory not found: $root")
      val maxSingleFileBytes = 25L * 1024L * 1024L
      val specialNames = Set("_headers", "_redirects", "_routes.json")
      val assets = Vector.newBuilder[PagesAssetFile]
      val specials = Vector.newBuilder[(String, Array[Byte])]
      scala.util.Using.resource(Files.walk(root)) { stream =>
        val paths = stream.iterator().asScala.filter(p => Files.isRegularFile(p)).toVector.sortBy(_.toString)
        paths.foreach { file =>
          val rel = root.relativize(file).toString.replace('\\', '/')
          val segments = rel.split('/')
          val skip = segments.exists(s => s == ".git" || s == ".DS_Store" || s == "Thumbs.db") || rel == "_worker.js"
          if !skip then
            val size = Files.size(file)
            if size > maxSingleFileBytes then
              throw CloudflareFailure("cloudflare_limit", s"File '$rel' (${Contracts.formatBytes(size)}) exceeds Cloudflare Pages 25 MiB per-file limit")
            val bytes = Files.readAllBytes(file)
            if specialNames.contains(rel) then
              specials += (rel -> bytes)
            else
              val fileName = file.getFileName.toString
              val dotIdx = fileName.lastIndexOf('.')
              val ext = if dotIdx > 0 && dotIdx < fileName.length - 1 then fileName.substring(dotIdx + 1) else ""
              val hash = Blake3.pagesAssetHash(bytes, ext)
              assets += PagesAssetFile(s"/$rel", file, hash, guessContentType(ext), size)
        }
      }
      (assets.result(), specials.result())
    }

  private def guessContentType(ext: String): String =
    ext.toLowerCase(Locale.ROOT) match
      case "html" | "htm" => "text/html; charset=utf-8"
      case "css"          => "text/css; charset=utf-8"
      case "js" | "mjs"   => "application/javascript; charset=utf-8"
      case "json"         => "application/json; charset=utf-8"
      case "svg"          => "image/svg+xml"
      case "png"          => "image/png"
      case "jpg" | "jpeg" => "image/jpeg"
      case "webp"         => "image/webp"
      case "gif"          => "image/gif"
      case "ico"          => "image/x-icon"
      case "woff"         => "font/woff"
      case "woff2"        => "font/woff2"
      case "ttf"          => "font/ttf"
      case "txt"          => "text/plain; charset=utf-8"
      case "xml"          => "application/xml; charset=utf-8"
      case "pdf"          => "application/pdf"
      case "wasm"         => "application/wasm"
      case "map"          => "application/json"
      case _              => "application/octet-stream"

  private def validatePagesProjectName(raw: String): String =
    val clean = Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("")
    if !clean.matches("^[a-z0-9](?:[a-z0-9-]{0,56}[a-z0-9])?$") then
      throw CloudflareFailure("invalid_cloudflare", s"Invalid Pages project name '$raw' (lowercase letters, digits and '-')")
    clean

  private def parsePagesDomain(j: Json): PagesDomainInfo =
    val c = j.hcursor
    PagesDomainInfo(
      id = c.get[String]("id").toOption,
      name = c.get[String]("name").getOrElse(""),
      status = c.get[String]("status").toOption
    )

  private def parsePagesDeployment(j: Json): PagesDeploymentSummary =
    val c = j.hcursor
    PagesDeploymentSummary(
      id = c.get[String]("id").getOrElse(""),
      url = c.get[String]("url").toOption,
      environment = c.get[String]("environment").toOption,
      stage = c.downField("latest_stage").get[String]("status").toOption.orElse(c.downField("latest_stage").get[String]("name").toOption),
      createdOn = c.get[String]("created_on").toOption
    )

  private def parsePagesProjectSummary(j: Json): PagesProjectSummary =
    val c = j.hcursor
    val name = c.get[String]("name").getOrElse("")
    val latest = c.downField("latest_deployment")
    PagesProjectSummary(
      name = name,
      subdomain = c.get[String]("subdomain").getOrElse(s"$name.pages.dev"),
      productionBranch = c.get[String]("production_branch").toOption,
      domains = c.downField("domains").focus.flatMap(_.asArray).getOrElse(Vector.empty).flatMap(_.asString),
      latestDeploymentUrl = latest.get[String]("url").toOption,
      latestDeploymentStage = latest.downField("latest_stage").get[String]("status").toOption,
      createdOn = c.get[String]("created_on").toOption
    )

  def api(req: ApiRequest): IO[ApiResponse] =
    for
      (_, token, _) <- requireToken
      rawPath = Option(req.path).map(_.trim).getOrElse("")
      accReplaced <- if rawPath.contains("{account_id}") then
        resolveAccountId(token, req.accountId).map(acc => rawPath.replace("{account_id}", acc))
      else IO.pure(rawPath)
      finalPath <- if accReplaced.contains("{zone_id}") then
        resolveZoneId(token, req.zone, hostnameHint = None).map(zid => accReplaced.replace("{zone_id}", zid))
      else IO.pure(accReplaced)
      env <- if req.paginate && req.method.trim.equalsIgnoreCase("GET") then
        client.paginate(token, finalPath, query = req.query, headers = req.headers, maxPages = req.maxPages)
      else
        client.request(
          token,
          req.method,
          finalPath,
          query = req.query,
          headers = req.headers,
          jsonBody = req.body,
          rawBody = req.rawBody.map(_.getBytes(UTF_8))
        )
      outBody = if req.unwrapResult then env.result else env.envelope
    yield ApiResponse(status = env.status, headers = env.headers, body = outBody, resultInfo = env.resultInfo)

  def graphql(req: GraphqlRequest): IO[Json] =
    for
      (_, token, _) <- requireToken
      data <- client.graphql(token, req.query, req.variables)
    yield data

  private def verifyToken(
      token: String,
      candidateAccountId: Option[String]
  ): IO[(String, Option[String], String, Option[String], Option[String])] =
    client.getJson(token, "/user/tokens/verify").attempt.flatMap {
      case Right(json) =>
        val c = json.hcursor
        val status = c.get[String]("status").getOrElse("active")
        val id = c.get[String]("id").toOption
        val expires = c.get[String]("expires_on").toOption
        val emailIo = client.getJson(token, "/user")
          .map(_.hcursor.get[String]("email").toOption)
          .handleError(_ => None)
        emailIo.map(email => ("user", id, status, expires, email))
      case Left(primaryErr) =>
        candidateAccountId match
          case Some(accId) =>
            client.getJson(token, s"/accounts/$accId/tokens/verify").attempt.flatMap {
              case Right(json) =>
                val c = json.hcursor
                val status = c.get[String]("status").getOrElse("active")
                val id = c.get[String]("id").toOption
                val expires = c.get[String]("expires_on").toOption
                IO.pure(("account", id, status, expires, None))
              case Left(_) => IO.raiseError(primaryErr)
            }
          case None => IO.raiseError(primaryErr)
    }

  private def fetchAccounts(token: String): IO[Vector[AccountSummary]] =
    client.paginate(token, "/accounts", query = Map("per_page" -> "50"), maxPages = 5)
      .map(_.result.asArray.getOrElse(Vector.empty).map(parseAccountSummary))

  private def fetchZonesGracefully(token: String): IO[Vector[ZoneSummary]] =
    client.paginate(token, "/zones", query = Map("per_page" -> "50"), maxPages = 5)
      .map(_.result.asArray.getOrElse(Vector.empty).map(parseZoneSummary))
      .recover { case CloudflareFailure("cloudflare_forbidden", _) => Vector.empty }

  private def resolveAccountId(token: String, explicit: Option[String]): IO[String] =
    explicit.map(_.trim).filter(_.nonEmpty) match
      case Some(id) => IO.pure(id)
      case None =>
        stateRef.get.flatMap { st =>
          st.defaultAccountId.filter(_.nonEmpty) match
            case Some(id) => IO.pure(id)
            case None =>
              fetchAccounts(token).flatMap {
                case Vector(only) =>
                  IO.realTimeInstant.flatMap(now =>
                    modifyState(_.copy(defaultAccountId = Some(only.id), accounts = Vector(only), updatedAt = Some(now.toString)))
                  ).as(only.id)
                case Vector() =>
                  IO.raiseError(CloudflareFailure("invalid_cloudflare", "No Cloudflare accounts accessible by this token"))
                case many =>
                  val names = many.map(a => s"${a.name} (${a.id})").mkString(", ")
                  IO.raiseError(
                    CloudflareFailure(
                      "invalid_cloudflare",
                      s"Multiple accounts found ($names); pass accountId or call cloudflare.account.use"
                    )
                  )
              }
        }

  private def resolveZoneId(
      token: String,
      explicitZone: Option[String],
      hostnameHint: Option[String]
  ): IO[String] =
    explicitZone.map(_.trim.stripSuffix(".")).filter(_.nonEmpty) match
      case Some(z) if hex32Pattern.matches(z) => IO.pure(z.toLowerCase(Locale.ROOT))
      case Some(domain) =>
        stateRef.get.flatMap { st =>
          resolveZoneFromInput(token, domain, st.zones)
        }
      case None =>
        stateRef.get.flatMap { st =>
          val ensureZones = if st.zones.nonEmpty then IO.pure(st.zones) else fetchZonesGracefully(token)
          ensureZones.flatMap { zones =>
            val byHint = hostnameHint.map(_.trim.stripSuffix(".").toLowerCase(Locale.ROOT)).filter(_.nonEmpty).flatMap { host =>
              zones
                .filter(z => host == z.name.toLowerCase(Locale.ROOT) || host.endsWith("." + z.name.toLowerCase(Locale.ROOT)))
                .sortBy(z => -z.name.length)
                .headOption
                .map(_.id)
            }
            byHint.orElse(st.defaultZoneId.filter(_.nonEmpty)) match
              case Some(zid) => IO.pure(zid)
              case None if zones.size == 1 =>
                IO.realTimeInstant.flatMap(now =>
                  modifyState(_.copy(defaultZoneId = Some(zones.head.id), zones = zones, updatedAt = Some(now.toString)))
                ).as(zones.head.id)
              case _ =>
                IO.raiseError(
                  CloudflareFailure("invalid_cloudflare", "Unable to infer target zone; pass zone (domain name or zoneId)")
                )
          }
        }

  private def resolveZoneFromInput(token: String, zoneInput: String, cached: Vector[ZoneSummary]): IO[String] =
    val clean = zoneInput.trim.stripSuffix(".").toLowerCase(Locale.ROOT)
    if hex32Pattern.matches(clean) then IO.pure(clean)
    else
      cached.find(_.name.equalsIgnoreCase(clean)) match
        case Some(found) => IO.pure(found.id)
        case None =>
          client.request(token, "GET", "/zones", query = Map("name" -> clean, "per_page" -> "5")).flatMap { env =>
            env.result.asArray.getOrElse(Vector.empty).map(parseZoneSummary).find(_.name.equalsIgnoreCase(clean)) match
              case Some(found) => IO.pure(found.id)
              case None =>
                IO.raiseError(CloudflareFailure("cloudflare_not_found", s"Cloudflare zone '$clean' not found"))
          }

  private def lookupZoneName(token: String, zoneId: String): IO[String] =
    stateRef.get.flatMap { st =>
      st.zones.find(_.id == zoneId) match
        case Some(z) => IO.pure(z.name)
        case None =>
          client.getJson(token, s"/zones/$zoneId").map(j => parseZoneSummary(j).name)
    }

  private def resolveD1Id(token: String, accountId: String, dbInput: String): IO[String] =
    val clean = Option(dbInput).map(_.trim).getOrElse("")
    if clean.isEmpty then IO.raiseError(CloudflareFailure("invalid_cloudflare", "database name or UUID must not be blank"))
    else if uuidPattern.matches(clean) then IO.pure(clean.toLowerCase(Locale.ROOT))
    else
      d1List(Some(accountId)).flatMap { dbs =>
        dbs.find(_.name == clean) match
          case Some(found) => IO.pure(found.uuid)
          case None => IO.raiseError(CloudflareFailure("cloudflare_not_found", s"D1 database '$clean' not found"))
      }

  private def cleanupWorkerAttachments(token: String, accountId: String, workerName: String): IO[Unit] =
    for
      domainsJson <- client.getJson(token, s"/accounts/$accountId/workers/domains", Map("service" -> workerName)).handleError(_ => Json.arr())
      domains = domainsJson.asArray.getOrElse(Vector.empty).map(parseWorkerDomain).filter(_.service == workerName)
      _ <- domains.traverse_ { dom =>
        client.request(token, "DELETE", s"/accounts/$accountId/workers/domains/${dom.id}").void.handleError(_ => ())
      }
      st <- stateRef.get
      zones <- if st.zones.nonEmpty then IO.pure(st.zones) else fetchZonesGracefully(token)
      _ <- zones.traverse_ { z =>
        client.getJson(token, s"/zones/${z.id}/workers/routes").attempt.flatMap {
          case Left(_) => IO.unit
          case Right(routesJson) =>
            val matched = routesJson.asArray.getOrElse(Vector.empty).filter(_.hcursor.get[String]("script").contains(workerName))
            matched.traverse_ { r =>
              val rid = r.hcursor.get[String]("id").getOrElse("")
              val pattern = r.hcursor.get[String]("pattern").getOrElse("")
              val delRoute = if rid.nonEmpty then
                client.request(token, "DELETE", s"/zones/${z.id}/workers/routes/$rid").void.handleError(_ => ())
              else IO.unit
              val hostCandidate = pattern.takeWhile(ch => ch != '/' && ch != '*').stripSuffix(".")
              val delPlaceholderDns =
                if hostCandidate.nonEmpty && !hostCandidate.contains('*') then
                  client.request(
                    token,
                    "GET",
                    s"/zones/${z.id}/dns_records",
                    query = Map("name" -> hostCandidate, "type" -> "AAAA", "content" -> "100::")
                  ).attempt.flatMap {
                    case Right(dnsEnv) =>
                      dnsEnv.result.asArray.getOrElse(Vector.empty).traverse_ { rec =>
                        val readOnly = rec.hcursor.downField("meta").get[Boolean]("read_only").getOrElse(false)
                        val recId = rec.hcursor.get[String]("id").getOrElse("")
                        if !readOnly && recId.nonEmpty then
                          client.request(token, "DELETE", s"/zones/${z.id}/dns_records/$recId").void.handleError(_ => ())
                        else IO.unit
                      }
                    case Left(_) => IO.unit
                  }
                else IO.unit
              delRoute *> delPlaceholderDns
            }
        }
      }
    yield ()

object CloudflareService:
  val StateKey = "cloudflare:state"
  private val hex32Pattern = "^[0-9a-fA-F]{32}$".r
  private val uuidPattern = "^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$".r
  private val workerNamePattern = "^[a-z0-9_][a-z0-9-_]{0,63}$".r

  def resource(
      kv: KvService,
      config: IO[CloudflareConfig] = IO.pure(CloudflareConfig()),
      httpClient: Option[java.net.http.HttpClient] = None
  ): Resource[IO, CloudflareService] =
    CloudflareClient.resource(config, httpClient).evalMap { client =>
      for
        init <- kv.getJsonOr[StoredCloudflareState](StateKey, StoredCloudflareState())
        ref <- Ref.of[IO, StoredCloudflareState](init)
        mutex <- Mutex[IO]
      yield new CloudflareService(kv, ref, mutex, client, config)
    }

  private def buildWhoami(
      cfg: CloudflareConfig,
      status: String,
      tokenType: String,
      tokenId: Option[String],
      expiresOn: Option[String],
      st: StoredCloudflareState
  ): WhoamiResult =
    WhoamiResult(
      status = status,
      tokenType = tokenType,
      tokenId = tokenId,
      userEmail = st.userEmail,
      expiresOn = expiresOn,
      apiBase = cfg.apiBase.trim,
      defaultAccountId = st.defaultAccountId,
      defaultZoneId = st.defaultZoneId,
      defaultZoneName = st.defaultZoneId.flatMap(id => st.zones.find(_.id == id).map(_.name)),
      accounts = st.accounts,
      zonesCount = st.zones.size
    )

  private def validateWorkerName(raw: String): String =
    val clean = Option(raw).map(_.trim).getOrElse("")
    if !workerNamePattern.matches(clean) then
      throw CloudflareFailure(
        "invalid_cloudflare",
        s"Invalid Worker name '$raw' (must match lowercase letters, digits, '-' or '_')"
      )
    clean

  private def resolveWorkerSource(
      code: Option[String],
      scriptPath: Option[String],
      maxUploadBytes: Int
  ): IO[Array[Byte]] =
    (code.filter(_.nonEmpty), scriptPath.map(_.trim).filter(_.nonEmpty)) match
      case (Some(_), Some(_)) =>
        IO.raiseError(CloudflareFailure("invalid_cloudflare", "Specify either inline code or scriptPath, not both"))
      case (None, None) =>
        IO.raiseError(CloudflareFailure("invalid_cloudflare", "Worker deploy requires inline code or scriptPath"))
      case (Some(src), None) =>
        val bytes = src.getBytes(UTF_8)
        if bytes.length > maxUploadBytes then
          IO.raiseError(
            CloudflareFailure("cloudflare_limit", s"Worker code (${Contracts.formatBytes(bytes.length.toLong)}) exceeds maxUploadBytes")
          )
        else IO.pure(bytes)
      case (None, Some(pathStr)) =>
        for
          normalized <- IO.blocking(Path.of(pathStr).toAbsolutePath.normalize())
          exists <- IO.blocking(Files.isRegularFile(normalized))
          _ <- IO.raiseUnless(exists)(CloudflareFailure("cloudflare_not_found", s"Worker script file not found: $normalized"))
          size <- IO.blocking(Files.size(normalized))
          _ <- IO.raiseWhen(size > maxUploadBytes.toLong)(
            CloudflareFailure("cloudflare_limit", s"Worker script $normalized (${Contracts.formatBytes(size)}) exceeds maxUploadBytes")
          )
          bytes <- IO.blocking(Files.readAllBytes(normalized))
        yield bytes

  private def validateDnsMutation(name: String, recordType: String, content: String, ttl: Int): IO[Unit] =
    if Option(name).forall(_.trim.isEmpty) then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", "DNS record name must not be blank"))
    else if Option(recordType).forall(_.trim.isEmpty) then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", "DNS recordType must not be blank"))
    else if Option(content).forall(_.trim.isEmpty) then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", "DNS content must not be blank"))
    else if ttl != 1 && (ttl < 60 || ttl > 86400) then
      IO.raiseError(CloudflareFailure("invalid_cloudflare", "DNS ttl must be 1 (automatic) or between 60 and 86400 seconds"))
    else IO.unit

  private def qualifyRecordName(rawName: String, zoneName: String): String =
    val clean = rawName.trim.stripSuffix(".")
    if clean == "@" || clean.equalsIgnoreCase(zoneName) then zoneName
    else if clean.toLowerCase(Locale.ROOT).endsWith("." + zoneName.toLowerCase(Locale.ROOT)) then clean
    else s"$clean.$zoneName"

  private def buildDnsPayload(
      fqdn: String,
      recordType: String,
      content: String,
      proxied: Boolean,
      ttl: Int,
      priority: Option[Int],
      comment: Option[String]
  ): Json =
    val fields = List(
      Some("name" -> Json.fromString(fqdn)),
      Some("type" -> Json.fromString(recordType.trim.toUpperCase(Locale.ROOT))),
      Some("content" -> Json.fromString(content.trim)),
      Some("proxied" -> Json.fromBoolean(proxied)),
      Some("ttl" -> Json.fromInt(if proxied then 1 else ttl)),
      priority.map("priority" -> Json.fromInt(_)),
      comment.map(c => "comment" -> Json.fromString(c))
    ).flatten
    Json.obj(fields*)

  private def encodeBindingSpec(b: WorkerBindingSpec): Json =
    val base = List(
      Some("type" -> Json.fromString(b.bindingType.trim)),
      Some("name" -> Json.fromString(b.name.trim)),
      b.text.map("text" -> Json.fromString(_)),
      b.namespaceId.map("namespace_id" -> Json.fromString(_)),
      b.databaseId.map(id => "id" -> Json.fromString(id)),
      b.bucketName.map("bucket_name" -> Json.fromString(_)),
      b.service.map("service" -> Json.fromString(_)),
      b.environment.map("environment" -> Json.fromString(_)),
      b.className.map("class_name" -> Json.fromString(_)),
      b.queueName.map("queue_name" -> Json.fromString(_))
    ).flatten
    Json.obj(base*)

  private def parseAccountSummary(json: Json): AccountSummary =
    val c = json.hcursor
    AccountSummary(
      id = c.get[String]("id").getOrElse(""),
      name = c.get[String]("name").getOrElse(""),
      accountType = c.get[String]("type").toOption,
      createdOn = c.get[String]("created_on").toOption
    )

  private def parseZoneSummary(json: Json): ZoneSummary =
    val c = json.hcursor
    ZoneSummary(
      id = c.get[String]("id").getOrElse(""),
      name = c.get[String]("name").getOrElse(""),
      status = c.get[String]("status").getOrElse("unknown"),
      paused = c.get[Boolean]("paused").getOrElse(false),
      zoneType = c.get[String]("type").toOption,
      planName = c.downField("plan").get[String]("name").toOption,
      accountId = c.downField("account").get[String]("id").toOption,
      nameServers = c.get[Vector[String]]("name_servers").getOrElse(Vector.empty)
    )

  private def parseZoneDetail(json: Json): ZoneDetail =
    val c = json.hcursor
    ZoneDetail(
      id = c.get[String]("id").getOrElse(""),
      name = c.get[String]("name").getOrElse(""),
      status = c.get[String]("status").getOrElse("unknown"),
      paused = c.get[Boolean]("paused").getOrElse(false),
      zoneType = c.get[String]("type").toOption,
      developmentMode = c.get[Int]("development_mode").getOrElse(0),
      nameServers = c.get[Vector[String]]("name_servers").getOrElse(Vector.empty),
      originalNameServers = c.get[Vector[String]]("original_name_servers").getOrElse(Vector.empty),
      originalRegistrar = c.get[String]("original_registrar").toOption,
      planName = c.downField("plan").get[String]("name").toOption,
      accountId = c.downField("account").get[String]("id").toOption,
      accountName = c.downField("account").get[String]("name").toOption,
      createdOn = c.get[String]("created_on").toOption,
      activatedOn = c.get[String]("activated_on").toOption
    )

  private def parseDnsRecord(json: Json, fallbackZoneId: String): DnsRecord =
    val c = json.hcursor
    DnsRecord(
      id = c.get[String]("id").getOrElse(""),
      zoneId = c.get[String]("zone_id").getOrElse(fallbackZoneId),
      name = c.get[String]("name").getOrElse(""),
      recordType = c.get[String]("type").getOrElse(""),
      content = c.get[String]("content").getOrElse(""),
      proxied = c.get[Boolean]("proxied").getOrElse(false),
      proxiable = c.get[Boolean]("proxiable").getOrElse(true),
      ttl = c.get[Int]("ttl").getOrElse(1),
      priority = c.get[Int]("priority").toOption,
      comment = c.get[String]("comment").toOption.filter(_.nonEmpty),
      createdOn = c.get[String]("created_on").toOption,
      modifiedOn = c.get[String]("modified_on").toOption
    )

  private def parseWorkerDomain(json: Json): WorkerCustomDomain =
    val c = json.hcursor
    WorkerCustomDomain(
      id = c.get[String]("id").getOrElse(""),
      hostname = c.get[String]("hostname").getOrElse(""),
      zoneId = c.get[String]("zone_id").getOrElse(""),
      zoneName = c.get[String]("zone_name").getOrElse(""),
      service = c.get[String]("service").getOrElse(""),
      environment = c.get[String]("environment").getOrElse("production")
    )

  private def parseD1Summary(json: Json): D1DatabaseSummary =
    val c = json.hcursor
    D1DatabaseSummary(
      uuid = c.get[String]("uuid").getOrElse(""),
      name = c.get[String]("name").getOrElse(""),
      version = c.get[String]("version").toOption,
      fileSize = c.get[Long]("file_size").toOption,
      numTables = c.get[Int]("num_tables").toOption,
      createdAt = c.get[String]("created_at").toOption
    )
