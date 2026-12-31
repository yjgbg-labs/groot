package groot.singbox

import cats.syntax.all.*
import com.comcast.ip4s.Host
import framework.model.JsonModel
import framework.validation.{Contracts, Validator}
import io.circe.{Json, JsonObject, Printer}
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Locale
import java.util.regex.Pattern
import org.http4s.Uri

/** Parses Groot's extended sing-box source JSON (`subscriptions`, `refreshInterval`, and `use`/`filter`/`exclude`
  * selectors on `selector`/`urltest` entries inside root `outbounds`), renders standard sing-box JSON configurations,
  * edits static `hosts` DNS servers, and extracts Clash API endpoints.
  */
object SingboxRenderer:

  val MaxRenderedBytes: Int = 60 * 1024
  private val GrootMetaKeys = Set("refreshInterval", "subscriptions")
  private val OutboundExtensionKeys = Set("use", "filter", "exclude")
  private val GroupOutboundTypes = Set("selector", "urltest")
  private val HostNamePattern = "^\\*?(\\.[A-Za-z0-9_-]+)+$|^[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?(\\.[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?)*$".r
  private val PrettyPrinter = Printer.spaces2.copy(dropNullValues = true)
  private val CompactPrinter = Printer.noSpaces.copy(dropNullValues = true)

  sealed trait ParsedOutboundEntry:
    def tag: String
    def outboundType: String

  object ParsedOutboundEntry:
    final case class StaticOutbound(
        tag: String,
        outboundType: String,
        raw: Json
    ) extends ParsedOutboundEntry

    final case class GroupOutbound(
        tag: String,
        outboundType: String,
        rawObj: JsonObject,
        staticOutbounds: Vector[String],
        useSubscriptions: Vector[String],
        filter: Option[Pattern],
        exclude: Option[Pattern],
        defaultTag: Option[String]
    ) extends ParsedOutboundEntry:
      def hasSubscriptionSelector: Boolean =
        useSubscriptions.nonEmpty || filter.nonEmpty || exclude.nonEmpty

  final case class ParsedSource(
      refreshInterval: Option[String],
      subscriptions: Vector[SubscriptionSpec],
      outbounds: Vector[ParsedOutboundEntry],
      baseObject: JsonObject,
      rawJson: Json
  )

  final case class RenderedConfig(
      json: Json,
      text: String,
      totalNodes: Int,
      groupCounts: Map[String, Int]
  )

  def defaultSourceJson: Json =
    Json.obj(
      "refreshInterval" -> Json.fromString("1h"),
      "subscriptions" -> Json.arr(),
      "log" -> Json.obj(
        "level" -> Json.fromString("info"),
        "timestamp" -> Json.True
      ),
      "dns" -> Json.obj(
        "servers" -> Json.arr(
          Json.obj(
            "type" -> Json.fromString("hosts"),
            "tag" -> Json.fromString("dns-hosts"),
            "path" -> Json.arr(),
            "predefined" -> Json.obj()
          ),
          Json.obj(
            "type" -> Json.fromString("https"),
            "tag" -> Json.fromString("dns-direct"),
            "server" -> Json.fromString("223.5.5.5"),
            "path" -> Json.fromString("/dns-query")
          )
        ),
        "rules" -> Json.arr(),
        "final" -> Json.fromString("dns-direct")
      ),
      "inbounds" -> Json.arr(
        Json.obj(
          "type" -> Json.fromString("mixed"),
          "tag" -> Json.fromString("mixed-in"),
          "listen" -> Json.fromString("0.0.0.0"),
          "listen_port" -> Json.fromInt(17890)
        )
      ),
      "outbounds" -> Json.arr(
        Json.obj(
          "type" -> Json.fromString("selector"),
          "tag" -> Json.fromString("SELECT"),
          "outbounds" -> Json.arr(Json.fromString("DIRECT")),
          "default" -> Json.fromString("DIRECT")
        ),
        Json.obj(
          "type" -> Json.fromString("direct"),
          "tag" -> Json.fromString("DIRECT")
        )
      ),
      "route" -> Json.obj(
        "default_domain_resolver" -> Json.fromString("dns-direct"),
        "rules" -> Json.arr(
          Json.obj("action" -> Json.fromString("sniff")),
          Json.obj("ip_is_private" -> Json.True, "outbound" -> Json.fromString("DIRECT"))
        ),
        "final" -> Json.fromString("SELECT")
      ),
      "experimental" -> Json.obj(
        "cache_file" -> Json.obj("enabled" -> Json.True),
        "clash_api" -> Json.obj(
          "external_controller" -> Json.fromString("0.0.0.0:19090"),
          "secret" -> Json.fromString("")
        )
      )
    )

  def parseSource(rawText: String): Either[SingboxFailure, ParsedSource] =
    val cleaned = rawText.stripPrefix("\uFEFF").trim
    if cleaned.isEmpty || cleaned.contains('\u0000') then
      Left(SingboxFailure("invalid_singbox", "Sing-box source configuration must be nonblank UTF-8 JSON without NUL bytes"))
    else
      parse(cleaned) match
        case Left(err) =>
          Left(SingboxFailure("invalid_singbox", s"Invalid source JSON: ${err.message}"))
        case Right(json) =>
          parseSourceJson(json)

  def parseSourceJson(json: Json): Either[SingboxFailure, ParsedSource] =
    json.asObject match
      case None =>
        Left(SingboxFailure("invalid_singbox", "Sing-box source configuration root must be a JSON object"))
      case Some(obj) =>
        for
          _ <- Either.cond(
            !obj.contains("groups"),
            (),
            SingboxFailure(
              "invalid_singbox",
              "Top-level 'groups' is not supported; configure selector/urltest entries directly inside root 'outbounds' with 'use', 'filter' or 'exclude'"
            )
          )
          refreshOpt <- decodeRefreshInterval(obj("refreshInterval"))
          subs <- decodeSubscriptions(obj("subscriptions"))
          subNames = subs.map(_.name)
          _ <- Either.cond(
            subNames.distinct.size == subNames.size,
            (),
            SingboxFailure("invalid_singbox", s"Duplicate subscription names: ${subNames.diff(subNames.distinct).distinct.mkString(", ")}")
          )
          outbounds <- decodeOutbounds(obj("outbounds"), subNames.toSet)
          baseObj = JsonObject.fromIterable(obj.toIterable.filterNot((k, _) => GrootMetaKeys.contains(k)))
        yield ParsedSource(refreshOpt, subs, outbounds, baseObj, json)

  private def decodeRefreshInterval(field: Option[Json]): Either[SingboxFailure, Option[String]] =
    field.filterNot(_.isNull) match
      case None => Right(None)
      case Some(v) =>
        v.as[String].left.map(_ => SingboxFailure("invalid_singbox", "'refreshInterval' must be a duration string (e.g. '1h' or '0s')")).flatMap { s =>
          val trimmed = s.trim
          if trimmed.isEmpty then Right(None)
          else if Contracts.isNonNegativeDuration(trimmed) then Right(Some(trimmed))
          else Left(SingboxFailure("invalid_singbox", s"Invalid refreshInterval '$trimmed': expected non-negative duration such as '0s', '30m', '1h'"))
        }

  private def decodeSubscriptions(field: Option[Json]): Either[SingboxFailure, Vector[SubscriptionSpec]] =
    field.filterNot(_.isNull) match
      case None => Right(Vector.empty)
      case Some(v) =>
        JsonModel[Vector[SubscriptionSpec]].decoder.decodeJson(v) match
          case Left(err) =>
            Left(SingboxFailure("invalid_singbox", s"Invalid 'subscriptions': ${err.message}"))
          case Right(specs) =>
            Validator[Vector[SubscriptionSpec]].validateMessage(specs) match
              case Left(issueMsg) => Left(SingboxFailure("invalid_singbox", s"Invalid 'subscriptions': $issueMsg"))
              case Right(valid) =>
                valid.traverse { spec =>
                  SubscriptionParser.compileOptRegex(s"subscriptions[${spec.name}].exclude", spec.exclude).as(spec)
                }

  private def decodeOutbounds(field: Option[Json], knownSubs: Set[String]): Either[SingboxFailure, Vector[ParsedOutboundEntry]] =
    field.filterNot(_.isNull) match
      case None => Right(Vector.empty)
      case Some(v) =>
        v.as[Vector[Json]].left.map(e => SingboxFailure("invalid_singbox", s"'outbounds' must be an array: ${e.message}")).flatMap { arr =>
          for
            parsed <- arr.zipWithIndex.traverse { (item, idx) => decodeOneOutbound(item, idx, knownSubs) }
            tags = parsed.map(_.tag)
            _ <- Either.cond(
              tags.distinct.size == tags.size,
              (),
              SingboxFailure("invalid_singbox", s"Duplicate outbound tags: ${tags.diff(tags.distinct).distinct.mkString(", ")}")
            )
          yield parsed
        }

  private def decodeOneOutbound(item: Json, idx: Int, knownSubs: Set[String]): Either[SingboxFailure, ParsedOutboundEntry] =
    val c = item.hcursor
    val prefix = s"outbounds[$idx]"
    for
      rawObj <- item.asObject.toRight(SingboxFailure("invalid_singbox", s"$prefix must be an object"))
      tag <- c.get[String]("tag").left.map(_ => SingboxFailure("invalid_singbox", s"$prefix.tag is required"))
      cleanTag = tag.trim
      _ <- Either.cond(Contracts.nonBlank(cleanTag), (), SingboxFailure("invalid_singbox", s"$prefix.tag must not be blank"))
      rawType <- c.get[String]("type").left.map(_ => SingboxFailure("invalid_singbox", s"$prefix.type is required"))
      outboundType = rawType.trim.toLowerCase(Locale.ROOT)
      _ <- Either.cond(Contracts.nonBlank(outboundType), (), SingboxFailure("invalid_singbox", s"$prefix.type must not be blank"))
      hasExtFields = OutboundExtensionKeys.exists(k => rawObj(k).exists(!_.isNull))
      entry <-
        if GroupOutboundTypes.contains(outboundType) then
          for
            staticOut <- c.get[Option[Vector[String]]]("outbounds")
              .left.map(_ => SingboxFailure("invalid_singbox", s"$prefix.outbounds must be an array of strings"))
              .map(_.getOrElse(Vector.empty).map(_.trim).filter(_.nonEmpty))
            useSubs <- c.get[Option[Vector[String]]]("use")
              .left.map(_ => SingboxFailure("invalid_singbox", s"$prefix.use must be an array of subscription names"))
              .map(_.getOrElse(Vector.empty).map(_.trim).filter(_.nonEmpty))
            unknownSub = useSubs.find(u => !knownSubs.contains(u))
            _ <- Either.cond(
              unknownSub.isEmpty,
              (),
              SingboxFailure("invalid_singbox", s"$prefix ('$cleanTag').use references unknown subscription '${unknownSub.get}'")
            )
            rawFilter <- c.get[Option[String]]("filter").left.map(_ => SingboxFailure("invalid_singbox", s"$prefix.filter must be a string"))
            filterPat <- SubscriptionParser.compileOptRegex(s"$prefix.filter", rawFilter)
            rawExclude <- c.get[Option[String]]("exclude").left.map(_ => SingboxFailure("invalid_singbox", s"$prefix.exclude must be a string"))
            excludePat <- SubscriptionParser.compileOptRegex(s"$prefix.exclude", rawExclude)
            defaultTag <- c.get[Option[String]]("default").left.map(_ => SingboxFailure("invalid_singbox", s"$prefix.default must be a string"))
            _ <- Either.cond(
              staticOut.nonEmpty || useSubs.nonEmpty || filterPat.nonEmpty || excludePat.nonEmpty,
              (),
              SingboxFailure("invalid_singbox", s"$prefix ('$cleanTag') must specify 'outbounds' or subscription selectors ('use'/'filter'/'exclude')")
            )
          yield ParsedOutboundEntry.GroupOutbound(
            tag = cleanTag,
            outboundType = outboundType,
            rawObj = rawObj,
            staticOutbounds = staticOut,
            useSubscriptions = useSubs,
            filter = filterPat,
            exclude = excludePat,
            defaultTag = defaultTag.map(_.trim).filter(_.nonEmpty)
          )
        else if hasExtFields then
          Left(
            SingboxFailure(
              "invalid_singbox",
              s"$prefix ('$cleanTag', type '$outboundType') cannot use 'use', 'filter' or 'exclude' (only 'selector' and 'urltest' support subscription filtering)"
            )
          )
        else
          val cleanedStatic = Json.fromJsonObject(JsonObject.fromIterable(rawObj.toIterable.filterNot((k, _) => OutboundExtensionKeys.contains(k))))
          Right(ParsedOutboundEntry.StaticOutbound(cleanTag, outboundType, cleanedStatic))
    yield entry

  def render(source: ParsedSource, subscriptionNodes: Map[String, Vector[Json]]): Either[SingboxFailure, RenderedConfig] =
    val reservedTags = source.outbounds.map(_.tag).toSet

    // Deduplicate tags across all active subscriptions in deterministic subscription order
    var runningReserved = reservedTags
    val normalizedBySub = Vector.newBuilder[(String, Vector[Json])]
    source.subscriptions.filter(_.enabled).foreach { sub =>
      val rawNodes = subscriptionNodes.getOrElse(sub.name, Vector.empty)
      val deduped = SubscriptionParser.deduplicateTags(rawNodes, runningReserved)
      runningReserved ++= deduped.map(SubscriptionParser.tagOf)
      normalizedBySub += (sub.name -> deduped)
    }
    val subEntries = normalizedBySub.result()
    val subMap = subEntries.toMap
    val allSubNodes = subEntries.flatMap(_._2)
    val subTagSet = allSubNodes.map(SubscriptionParser.tagOf).toSet
    val referencedSubTags = scala.collection.mutable.HashSet.empty[String]

    val renderedEntriesEither: Either[SingboxFailure, Vector[(Json, Option[(String, Int)])]] =
      source.outbounds.traverse {
        case staticEntry: ParsedOutboundEntry.StaticOutbound =>
          collectReferencedTags(staticEntry.raw, subTagSet, referencedSubTags)
          Right((staticEntry.raw, None))

        case spec: ParsedOutboundEntry.GroupOutbound =>
          if !spec.hasSubscriptionSelector then
            spec.staticOutbounds.filter(subTagSet.contains).foreach(referencedSubTags.+=)
            val cleanObj = JsonObject.fromIterable(spec.rawObj.toIterable.filterNot((k, _) => OutboundExtensionKeys.contains(k)))
            Right((Json.fromJsonObject(cleanObj), Some(spec.tag -> spec.staticOutbounds.size)))
          else
            val candidateNodes: Vector[Json] =
              if spec.useSubscriptions.nonEmpty then
                spec.useSubscriptions.flatMap(name => subMap.getOrElse(name, Vector.empty))
              else
                allSubNodes

            val matchedTags = candidateNodes
              .map(SubscriptionParser.tagOf)
              .filter(_.nonEmpty)
              .filter(tag => spec.filter.forall(_.matcher(tag).find()))
              .filter(tag => spec.exclude.forall(p => !p.matcher(tag).find()))

            val combined = (spec.staticOutbounds ++ matchedTags).distinct
            if combined.isEmpty then
              Left(SingboxFailure("singbox_config_invalid", s"Outbound group '${spec.tag}' matched 0 outbounds after filtering"))
            else
              combined.filter(subTagSet.contains).foreach(referencedSubTags.+=)
              val strippedKeys = OutboundExtensionKeys ++ Set("type", "tag", "outbounds", "default")
              val headFields = Vector.newBuilder[(String, Json)]
              headFields += ("type" -> Json.fromString(spec.outboundType))
              headFields += ("tag" -> Json.fromString(spec.tag))
              headFields += ("outbounds" -> Json.fromValues(combined.map(Json.fromString)))
              if spec.outboundType == "selector" then
                spec.defaultTag.filter(combined.contains).foreach { d =>
                  headFields += ("default" -> Json.fromString(d))
                }
              else
                spec.rawObj("default").foreach { d =>
                  headFields += ("default" -> d)
                }
              val tailFields = spec.rawObj.toVector.filterNot((k, _) => strippedKeys.contains(k))
              val builtGroup = Json.fromFields(headFields.result() ++ tailFields)
              collectReferencedTags(builtGroup, subTagSet, referencedSubTags)
              Right((builtGroup, Some(spec.tag -> combined.size)))
      }

    renderedEntriesEither.flatMap { renderedEntries =>
      // Also preserve any subscription node directly referenced by tag in route/dns/other top-level sections
      collectReferencedTags(Json.fromJsonObject(source.baseObject.remove("outbounds")), subTagSet, referencedSubTags)
      val usedSubNodes = allSubNodes.filter(n => referencedSubTags.contains(SubscriptionParser.tagOf(n)))
      val combinedOutbounds = renderedEntries.map(_._1) ++ usedSubNodes
      val groupCounts = renderedEntries.flatMap(_._2).toMap
      val finalObj = source.baseObject.add("outbounds", Json.fromValues(combinedOutbounds))
      val finalJson = Json.fromJsonObject(finalObj)
      encodeBounded(finalJson).map { encoded =>
        RenderedConfig(
          json = finalJson,
          text = encoded,
          totalNodes = usedSubNodes.size,
          groupCounts = groupCounts
        )
      }
    }

  private def collectReferencedTags(json: Json, candidates: Set[String], acc: scala.collection.mutable.Set[String]): Unit =
    if candidates.nonEmpty then
      json.fold(
        jsonNull = (),
        jsonBoolean = _ => (),
        jsonNumber = _ => (),
        jsonString = s => if candidates.contains(s) then acc += s,
        jsonArray = arr => arr.foreach(collectReferencedTags(_, candidates, acc)),
        jsonObject = obj => obj.values.foreach(collectReferencedTags(_, candidates, acc))
      )

  def encodeBounded(json: Json): Either[SingboxFailure, String] =
    val pretty = PrettyPrinter.print(json) + "\n"
    if pretty.getBytes(UTF_8).length <= MaxRenderedBytes then Right(pretty)
    else
      val compact = CompactPrinter.print(json) + "\n"
      if compact.getBytes(UTF_8).length <= MaxRenderedBytes then Right(compact)
      else Left(SingboxFailure("singbox_limit", s"Rendered sing-box configuration exceeds ${MaxRenderedBytes / 1024} KiB"))

  def maskUrl(rawUrl: String): String =
    Uri.fromString(rawUrl.trim).toOption match
      case Some(uri) =>
        val scheme = uri.scheme.map(_.value).getOrElse("https")
        val host = uri.host.map(_.renderString).getOrElse("***")
        val portSuffix = uri.port.map(p => s":$p").getOrElse("")
        s"$scheme://$host$portSuffix/***"
      case None => "***"

  /** One-time KV upgrade helper: folds legacy top-level `groups` entries into root `outbounds` and removes `groups`.
    * User-facing `parseSource` / `writeSource` continues to reject top-level `groups`.
    */
  private[singbox] def upgradeLegacyGroupsJson(rawText: String): Option[Json] =
    parse(rawText.stripPrefix("\uFEFF").trim).toOption.flatMap(_.asObject).flatMap { obj =>
      obj("groups").flatMap(_.asArray).map { legacyGroups =>
        val groupEntries = legacyGroups.flatMap(_.asObject).map { gObj =>
          val tagOpt = gObj("tag").orElse(gObj("name")).flatMap(_.asString).map(_.trim).filter(_.nonEmpty)
          val typeOpt = gObj("type").orElse(gObj("kind")).flatMap(_.asString).map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
          val outsOpt = gObj("outbounds").orElse(gObj("proxies"))
          val dropKeys = Set("type", "kind", "tag", "name", "outbounds", "proxies", "fallbackTag")
          val head = Vector.newBuilder[(String, Json)]
          head += ("type" -> Json.fromString(typeOpt.getOrElse("selector")))
          tagOpt.foreach(t => head += ("tag" -> Json.fromString(t)))
          outsOpt.filterNot(_.isNull).foreach(o => head += ("outbounds" -> o))
          val tail = gObj.toVector.filterNot((k, _) => dropKeys.contains(k))
          Json.fromFields(head.result() ++ tail)
        }
        val groupTags = groupEntries.map(SubscriptionParser.tagOf).filter(_.nonEmpty).toSet
        val existingOuts = obj("outbounds").flatMap(_.asArray).getOrElse(Vector.empty)
          .filterNot(o => groupTags.contains(SubscriptionParser.tagOf(o)))
        val cleanedRoot = JsonObject.fromIterable(
          obj.toIterable.filterNot((k, _) => k == "groups")
        ).add("outbounds", Json.fromValues(groupEntries ++ existingOuts))
        Json.fromJsonObject(cleanedRoot)
      }
    }

  // --- Clash API Endpoint Discovery from sing-box JSON ---

  def parseApiEndpoint(
      configText: String,
      routerHost: String,
      apiUrlOverride: Option[String]
  ): Option[ApiEndpoint] =
    parse(configText).toOption.flatMap { json =>
      val clashApi = json.hcursor.downField("experimental").downField("clash_api")
      val secret = clashApi.get[String]("secret").toOption.map(_.trim).getOrElse("")
      apiUrlOverride.map(_.trim).filter(_.nonEmpty) match
        case Some(overrideUrl) =>
          Some(ApiEndpoint(overrideUrl.stripSuffix("/"), secret))
        case None =>
          clashApi.get[String]("external_controller").toOption.map(_.trim).filter(_.nonEmpty).flatMap { rawCtrl =>
            val hostPort = rawCtrl.stripPrefix("http://").stripPrefix("https://").takeWhile(_ != '/')
            splitHostPort(hostPort).map { (bindHost, port) =>
              val targetHost =
                if isWildcardOrLoopback(bindHost) && routerHost.nonEmpty then routerHost
                else if isWildcard(bindHost) then "127.0.0.1"
                else bindHost
              val bracketed = if targetHost.contains(':') && !targetHost.startsWith("[") then s"[$targetHost]" else targetHost
              ApiEndpoint(s"http://$bracketed:$port", secret)
            }
          }
    }

  def extractSshHost(target: Option[String]): String =
    target.map(_.trim).filter(_.nonEmpty) match
      case None => "127.0.0.1"
      case Some(dest) =>
        val afterAt = dest.lastIndexOf('@') match
          case -1 => dest
          case idx => dest.substring(idx + 1)
        if afterAt.startsWith("[") && afterAt.contains("]") then
          afterAt.substring(1, afterAt.indexOf(']'))
        else
          afterAt

  private def splitHostPort(raw: String): Option[(String, Int)] =
    if raw.startsWith("[") then
      val close = raw.indexOf(']')
      if close > 1 && close + 2 <= raw.length && raw.charAt(close + 1) == ':' then
        raw.substring(close + 2).toIntOption.filter(p => p >= 1 && p <= 65535).map(p => (raw.substring(1, close), p))
      else None
    else
      val colon = raw.lastIndexOf(':')
      if colon < 0 then None
      else
        val hostPart = raw.substring(0, colon).trim
        raw.substring(colon + 1).trim.toIntOption.filter(p => p >= 1 && p <= 65535).map { port =>
          (if hostPart.isEmpty then "0.0.0.0" else hostPart, port)
        }

  private def isWildcard(host: String): Boolean =
    host == "0.0.0.0" || host == "::" || host == "*" || host.isEmpty

  private def isWildcardOrLoopback(host: String): Boolean =
    isWildcard(host) || host == "127.0.0.1" || host == "::1" || host.equalsIgnoreCase("localhost")

  // --- Static DNS Hosts (`dns.servers` `type == "hosts"` `predefined`) ---

  def listHosts(json: Json): Vector[SingboxDnsHost] =
    val servers = json.hcursor.downField("dns").downField("servers").as[Vector[Json]].getOrElse(Vector.empty)
    val entries = servers.flatMap { srv =>
      val c = srv.hcursor
      val isHosts = c.get[String]("type").toOption.exists(_.equalsIgnoreCase("hosts"))
      if !isHosts then Vector.empty
      else
        c.downField("predefined").focus.flatMap(_.asObject) match
          case None => Vector.empty
          case Some(preObj) =>
            preObj.toVector.flatMap { (host, v) =>
              val addrs =
                v.asString.map(s => Vector(s.trim))
                  .orElse(v.asArray.map(_.flatMap(_.asString.map(_.trim))))
                  .getOrElse(Vector.empty)
                  .filter(_.nonEmpty)
              Option.when(addrs.nonEmpty)(SingboxDnsHost(host, addrs))
            }
    }
    entries.sortBy(_.host)

  def upsertHost(sourceJson: Json, rawHost: String, rawAddresses: Vector[String]): Either[SingboxFailure, Json] =
    for
      host <- validateHostKey(rawHost)
      addrs <- validateHostAddresses(rawAddresses)
      rootObj <- sourceJson.asObject.toRight(SingboxFailure("invalid_singbox", "Source config must be a JSON object"))
    yield
      val addrJson = if addrs.size == 1 then Json.fromString(addrs.head) else Json.fromValues(addrs.map(Json.fromString))
      val dnsObj = rootObj("dns").flatMap(_.asObject).getOrElse(JsonObject.empty)
      val servers = dnsObj("servers").flatMap(_.asArray).getOrElse(Vector.empty)
      val hostsIdx = servers.indexWhere(_.hcursor.get[String]("type").toOption.exists(_.equalsIgnoreCase("hosts")))

      val (updatedServers, hostsTag, allDomains) =
        if hostsIdx >= 0 then
          val targetSrv = servers(hostsIdx)
          val tag = targetSrv.hcursor.get[String]("tag").toOption.filter(_.nonEmpty).getOrElse("dns-hosts")
          val srvObj = targetSrv.asObject.getOrElse(JsonObject.empty)
          val preObj = srvObj("predefined").flatMap(_.asObject).getOrElse(JsonObject.empty).add(host, addrJson)
          val nextSrv = Json.fromJsonObject(
            srvObj
              .add("type", Json.fromString("hosts"))
              .add("tag", Json.fromString(tag))
              .add("predefined", Json.fromJsonObject(preObj))
          )
          (servers.updated(hostsIdx, nextSrv), tag, preObj.keys.toVector.sorted)
        else
          val tag = "dns-hosts"
          val newSrv = Json.obj(
            "type" -> Json.fromString("hosts"),
            "tag" -> Json.fromString(tag),
            "path" -> Json.arr(),
            "predefined" -> Json.obj(host -> addrJson)
          )
          (newSrv +: servers, tag, Vector(host))

      val existingRules = dnsObj("rules").flatMap(_.asArray).getOrElse(Vector.empty)
      val updatedRules = syncHostsDnsRule(existingRules, hostsTag, allDomains)

      val nextDns = dnsObj
        .add("servers", Json.fromValues(updatedServers))
        .add("rules", Json.fromValues(updatedRules))
      val nextRoot = syncRouteResolveRule(rootObj.add("dns", Json.fromJsonObject(nextDns)), hostsTag, allDomains)
      Json.fromJsonObject(nextRoot)

  def deleteHost(sourceJson: Json, rawHost: String): Either[SingboxFailure, (Json, Boolean)] =
    for
      host <- validateHostKey(rawHost)
      rootObj <- sourceJson.asObject.toRight(SingboxFailure("invalid_singbox", "Source config must be a JSON object"))
    yield
      rootObj("dns").flatMap(_.asObject) match
        case None => (sourceJson, false)
        case Some(dnsObj) =>
          val servers = dnsObj("servers").flatMap(_.asArray).getOrElse(Vector.empty)
          var deleted = false
          var targetTag = "dns-hosts"
          var remainingDomains = Vector.empty[String]
          val updatedServers = servers.map { srv =>
            val isHosts = srv.hcursor.get[String]("type").toOption.exists(_.equalsIgnoreCase("hosts"))
            if !isHosts then srv
            else
              val srvObj = srv.asObject.getOrElse(JsonObject.empty)
              targetTag = srv.hcursor.get[String]("tag").toOption.filter(_.nonEmpty).getOrElse("dns-hosts")
              srvObj("predefined").flatMap(_.asObject) match
                case Some(preObj) if preObj.contains(host) =>
                  deleted = true
                  val nextPre = preObj.remove(host)
                  remainingDomains = nextPre.keys.toVector.sorted
                  Json.fromJsonObject(srvObj.add("predefined", Json.fromJsonObject(nextPre)))
                case Some(preObj) =>
                  remainingDomains = preObj.keys.toVector.sorted
                  srv
                case _ => srv
          }
          if !deleted then (sourceJson, false)
          else
            val existingRules = dnsObj("rules").flatMap(_.asArray).getOrElse(Vector.empty)
            val updatedRules = syncHostsDnsRule(existingRules, targetTag, remainingDomains)
            val nextDns = dnsObj
              .add("servers", Json.fromValues(updatedServers))
              .add("rules", Json.fromValues(updatedRules))
            val nextRoot = syncRouteResolveRule(rootObj.add("dns", Json.fromJsonObject(nextDns)), targetTag, remainingDomains)
            (Json.fromJsonObject(nextRoot), true)

  private def syncHostsDnsRule(existingRules: Vector[Json], hostsTag: String, domains: Vector[String]): Vector[Json] =
    val matchEntries = domains.filter(d => !d.contains(':') && !d.startsWith("*.") && !d.startsWith("+."))
    val suffixEntries = domains.collect {
      case d if d.startsWith("*.") => d.stripPrefix("*")
      case d if d.startsWith("+.") => d.stripPrefix("+")
    }
    val withoutHostsRule = existingRules.filterNot(_.hcursor.get[String]("server").toOption.contains(hostsTag))
    if matchEntries.isEmpty && suffixEntries.isEmpty then withoutHostsRule
    else
      val fields = Vector.newBuilder[(String, Json)]
      if matchEntries.nonEmpty then
        fields += ("domain" -> Json.fromValues(matchEntries.map(Json.fromString)))
      if suffixEntries.nonEmpty then
        fields += ("domain_suffix" -> Json.fromValues(suffixEntries.map(Json.fromString)))
      fields += ("server" -> Json.fromString(hostsTag))
      Json.fromFields(fields.result()) +: withoutHostsRule

  private def syncRouteResolveRule(rootObj: JsonObject, hostsTag: String, domains: Vector[String]): JsonObject =
    rootObj("route").flatMap(_.asObject) match
      case None => rootObj
      case Some(routeObj) =>
        val matchEntries = domains.filter(d => !d.contains(':') && !d.startsWith("*.") && !d.startsWith("+."))
        val suffixEntries = domains.collect {
          case d if d.startsWith("*.") => d.stripPrefix("*")
          case d if d.startsWith("+.") => d.stripPrefix("+")
        }
        val existing = routeObj("rules").flatMap(_.asArray).getOrElse(Vector.empty)
        val without = existing.filterNot { r =>
          val c = r.hcursor
          c.get[String]("action").toOption.contains("resolve") && c.get[String]("server").toOption.contains(hostsTag)
        }
        val updated =
          if matchEntries.isEmpty && suffixEntries.isEmpty then without
          else
            val f = Vector.newBuilder[(String, Json)]
            if matchEntries.nonEmpty then f += ("domain" -> Json.fromValues(matchEntries.map(Json.fromString)))
            if suffixEntries.nonEmpty then f += ("domain_suffix" -> Json.fromValues(suffixEntries.map(Json.fromString)))
            f += ("action" -> Json.fromString("resolve"))
            f += ("server" -> Json.fromString(hostsTag))
            val resolveRule = Json.fromFields(f.result())
            val sniffIdx = without.indexWhere(_.hcursor.get[String]("action").toOption.contains("sniff"))
            if sniffIdx >= 0 then
              val (head, tail) = without.splitAt(sniffIdx + 1)
              (head :+ resolveRule) ++ tail
            else resolveRule +: without
        rootObj.add("route", Json.fromJsonObject(routeObj.add("rules", Json.fromValues(updated))))

  private def validateHostKey(rawHost: String): Either[SingboxFailure, String] =
    val h = rawHost.trim
    if h.isEmpty || h.length > 253 || h.contains('\u0000') then
      Left(SingboxFailure("invalid_singbox", "Host must be 1..253 characters without NUL bytes"))
    else if !HostNamePattern.matches(h) && !h.startsWith("+.") && !h.startsWith("domain:") && !h.startsWith("full:") && !h.startsWith("keyword:") && !h.startsWith("regexp:") then
      Left(SingboxFailure("invalid_singbox", s"Invalid host key '$h'"))
    else Right(h)

  private def validateHostAddresses(rawAddresses: Vector[String]): Either[SingboxFailure, Vector[String]] =
    val cleaned = rawAddresses.map(_.trim).filter(_.nonEmpty).distinct
    if cleaned.isEmpty then
      Left(SingboxFailure("invalid_singbox", "At least one target IP address is required"))
    else
      cleaned.find(addr => Host.fromString(addr).isEmpty || (!addr.contains('.') && !addr.contains(':'))) match
        case Some(bad) =>
          Left(SingboxFailure("invalid_singbox", s"Invalid host IP address '$bad': sing-box hosts predefined requires IPv4 or IPv6 literals"))
        case None => Right(cleaned)
