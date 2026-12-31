package groot.singbox

import cats.effect.IO
import cats.effect.syntax.all.*
import cats.syntax.all.*
import fs2.Chunk
import io.circe.{HCursor, Json}
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Locale
import org.http4s.{Header, Headers, Method, Request, Response, Uri}
import org.http4s.client.Client
import org.typelevel.ci.CIString
import scala.concurrent.duration.*

/** Thin HTTP client for sing-box's Clash-compatible REST API (`experimental.clash_api`).
  * Never exposes controller secrets in errors or returned models.
  */
final class ClashApi(client: Client[IO]):
  import ClashApi.*

  def version(api: ApiEndpoint, timeout: FiniteDuration = 3.seconds): IO[Option[String]] =
    requestJson(api, Method.GET, baseUri(api) / "version", timeout = timeout).map { json =>
      json.hcursor.get[String]("version").toOption.map(_.trim).filter(_.nonEmpty)
    }

  def groups(api: ApiEndpoint): IO[Vector[ProxyGroup]] =
    fetchProxiesMap(api).map { proxies =>
      proxies.valuesIterator
        .filter(entry => isGroupKind(entry.kind))
        .map(entry => ProxyGroup(entry.name, entry.kind, entry.now, entry.all.size))
        .toVector
        .sortBy(_.name)
    }

  def nodes(api: ApiEndpoint, group: String): IO[ProxyGroupDetail] =
    val cleanGroup = requireNonBlank("group", group)
    fetchProxiesMap(api).flatMap { proxies =>
      proxies.get(cleanGroup).filter(e => isGroupKind(e.kind)) match
        case None =>
          IO.raiseError(SingboxFailure("singbox_not_found", s"No proxy group named '$cleanGroup'"))
        case Some(entry) =>
          val items = entry.all.map { nodeName =>
            val detail = proxies.get(nodeName)
            ProxyNode(
              name = nodeName,
              kind = detail.map(_.kind).getOrElse("Unknown"),
              alive = detail.map(_.alive).getOrElse(true),
              current = nodeName == entry.now,
              lastDelayMs = detail.flatMap(_.lastDelayMs)
            )
          }
          IO.pure(ProxyGroupDetail(entry.name, entry.kind, entry.now, items))
    }

  def use(api: ApiEndpoint, group: String, node: String): IO[ProxySwitchResult] =
    val cleanGroup = requireNonBlank("group", group)
    val cleanNode = requireNonBlank("node", node)
    fetchProxiesMap(api).flatMap { proxies =>
      proxies.get(cleanGroup).filter(e => isGroupKind(e.kind)) match
        case None =>
          IO.raiseError(SingboxFailure("singbox_not_found", s"No proxy group named '$cleanGroup'"))
        case Some(entry) if !entry.kind.equalsIgnoreCase("Selector") =>
          IO.raiseError(SingboxFailure("singbox_conflict", s"Group '$cleanGroup' is ${entry.kind}; only Selector groups can be switched manually"))
        case Some(entry) if !entry.all.contains(cleanNode) =>
          IO.raiseError(SingboxFailure("invalid_singbox", s"Node '$cleanNode' is not a candidate in group '$cleanGroup'"))
        case Some(entry) =>
          val target = baseUri(api) / "proxies" / cleanGroup
          val payload = Json.obj("name" -> Json.fromString(cleanNode))
          sendRaw(api, Method.PUT, target, Some(payload), 10.seconds).flatMap { (status, text) =>
            if status >= 200 && status < 300 then
              IO.pure(ProxySwitchResult(cleanGroup, entry.now, cleanNode))
            else if status == 401 || status == 403 then
              IO.raiseError(SingboxFailure("singbox_auth", s"Sing-box Clash API rejected authentication (HTTP $status)"))
            else
              IO.raiseError(SingboxFailure("singbox_api", s"PUT /proxies/$cleanGroup failed (HTTP $status): ${extractMessage(text)}"))
          }
    }

  def delay(
      api: ApiEndpoint,
      group: Option[String],
      groups: List[String],
      testUrl: String,
      timeoutMs: Int
  ): IO[Vector[ProxyDelayItem]] =
    val cleanGroup = group.map(_.trim).filter(_.nonEmpty)
    val cleanGroups = groups.map(_.trim).filter(_.nonEmpty).distinct
    val cleanUrl = validateDelayUrl(testUrl)
    if timeoutMs < 100 || timeoutMs > 60000 then
      IO.raiseError(SingboxFailure("invalid_singbox", "timeoutMs must be between 100 and 60000"))
    else if cleanGroup.nonEmpty && cleanGroups.nonEmpty then
      IO.raiseError(SingboxFailure("invalid_singbox", "Specify either 'group' (all nodes of one group) or 'groups' (selected groups), not both"))
    else
      val requestDeadline = (timeoutMs.toLong + 5000L).millis
      cleanGroup match
        case Some(targetGroup) =>
          fetchSingleProxy(api, targetGroup).flatMap { entry =>
            if !isGroupKind(entry.kind) then
              IO.raiseError(SingboxFailure("singbox_not_found", s"No proxy group named '$targetGroup'"))
            else
              val uri = (baseUri(api) / "group" / targetGroup / "delay")
                .withQueryParam("url", cleanUrl)
                .withQueryParam("timeout", timeoutMs.toString)
              sendRaw(api, Method.GET, uri, None, requestDeadline).flatMap { (status, text) =>
                if status == 401 || status == 403 then
                  IO.raiseError(SingboxFailure("singbox_auth", s"Sing-box Clash API rejected authentication (HTTP $status)"))
                else if status >= 200 && status < 300 then
                  parseJsonText(text).map { json =>
                    val obj = json.asObject.map(_.toMap).getOrElse(Map.empty)
                    val knownSet = entry.all.toSet
                    val allNames = entry.all ++ obj.keys.filterNot(knownSet.contains)
                    allNames.map { nodeName =>
                      obj.get(nodeName) match
                        case Some(v) =>
                          v.asNumber.flatMap(_.toInt).filter(_ > 0) match
                            case Some(ms) => ProxyDelayItem(Some(targetGroup), nodeName, Some(ms), None)
                            case None =>
                              val msg = v.hcursor.get[String]("message").toOption.getOrElse("timeout")
                              ProxyDelayItem(Some(targetGroup), nodeName, None, Some(msg))
                        case None =>
                          ProxyDelayItem(Some(targetGroup), nodeName, None, Some("timeout"))
                    }.sortBy(item => (item.delayMs.getOrElse(Int.MaxValue), item.node))
                  }
                else if status == 404 then
                  // Fallback if `/group/{name}/delay` is unsupported: probe each candidate node concurrently
                  entry.all.parTraverseN(8)(probeNodeDelay(api, Some(targetGroup), _, cleanUrl, timeoutMs, requestDeadline))
                    .map(_.sortBy(item => (item.delayMs.getOrElse(Int.MaxValue), item.node)))
                else if status == 408 || status == 502 || status == 503 || status == 504 then
                  val msg = extractMessage(text)
                  IO.pure(entry.all.map(nodeName => ProxyDelayItem(Some(targetGroup), nodeName, None, Some(msg))))
                else
                  IO.raiseError(SingboxFailure("singbox_api", s"GET /group/$targetGroup/delay failed (HTTP $status): ${extractMessage(text)}"))
              }
          }

        case None =>
          fetchProxiesMap(api).flatMap { proxies =>
            val selectedEntries: IO[Vector[RawProxy]] =
              if cleanGroups.nonEmpty then
                cleanGroups.toVector.traverse { name =>
                  proxies.get(name).filter(e => isGroupKind(e.kind)) match
                    case Some(found) => IO.pure(found)
                    case None => IO.raiseError(SingboxFailure("singbox_not_found", s"No proxy group named '$name'"))
                }
              else
                IO.pure(proxies.valuesIterator.filter(e => isGroupKind(e.kind)).toVector.sortBy(_.name))

            selectedEntries.flatMap { entries =>
              entries.parTraverseN(8) { entry =>
                if entry.now.isEmpty then
                  IO.pure(ProxyDelayItem(Some(entry.name), "", None, Some("no active node")))
                else
                  probeNodeDelay(api, Some(entry.name), entry.now, cleanUrl, timeoutMs, requestDeadline)
              }
            }
          }

  private def probeNodeDelay(
      api: ApiEndpoint,
      groupOpt: Option[String],
      nodeName: String,
      cleanUrl: String,
      timeoutMs: Int,
      requestDeadline: FiniteDuration
  ): IO[ProxyDelayItem] =
    val uri = (baseUri(api) / "proxies" / nodeName / "delay")
      .withQueryParam("url", cleanUrl)
      .withQueryParam("timeout", timeoutMs.toString)
    sendRaw(api, Method.GET, uri, None, requestDeadline).flatMap { (status, text) =>
      if status == 401 || status == 403 then
        IO.raiseError(SingboxFailure("singbox_auth", s"Sing-box Clash API rejected authentication (HTTP $status)"))
      else if status >= 200 && status < 300 then
        parseJsonText(text).map { json =>
          json.hcursor.get[Int]("delay").toOption.filter(_ > 0) match
            case Some(ms) => ProxyDelayItem(groupOpt, nodeName, Some(ms), None)
            case None => ProxyDelayItem(groupOpt, nodeName, None, Some("invalid delay"))
        }
      else
        IO.pure(ProxyDelayItem(groupOpt, nodeName, None, Some(extractMessage(text))))
    }

  def connections(
      api: ApiEndpoint,
      hostFilter: Option[String],
      ruleFilter: Option[String],
      limit: Int
  ): IO[ProxyConnectionsSnapshot] =
    if limit < 1 || limit > 500 then
      IO.raiseError(SingboxFailure("invalid_singbox", "limit must be between 1 and 500"))
    else
      val hostNeedle = hostFilter.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
      val ruleNeedle = ruleFilter.map(_.trim.toLowerCase(Locale.ROOT)).filter(_.nonEmpty)
      requestJson(api, Method.GET, baseUri(api) / "connections", timeout = 10.seconds).map { json =>
        val cursor = json.hcursor
        val downTotal = cursor.get[Long]("downloadTotal").getOrElse(0L)
        val upTotal = cursor.get[Long]("uploadTotal").getOrElse(0L)
        val rawItems = cursor.downField("connections").as[Vector[Json]].getOrElse(Vector.empty)
        val parsed = rawItems.map(decodeConnection)
        val filtered = parsed.filter { conn =>
          val hostOk = hostNeedle.forall { needle =>
            conn.host.toLowerCase(Locale.ROOT).contains(needle) ||
              conn.destinationIp.toLowerCase(Locale.ROOT).contains(needle)
          }
          val ruleOk = ruleNeedle.forall { needle =>
            conn.rule.toLowerCase(Locale.ROOT).contains(needle)
          }
          hostOk && ruleOk
        }
        val top = filtered
          .sortBy(c => (-(c.downloadBytes + c.uploadBytes), c.id))
          .take(limit)
        ProxyConnectionsSnapshot(
          totalConnections = parsed.size,
          downloadTotalBytes = downTotal,
          uploadTotalBytes = upTotal,
          connections = top
        )
      }

  private def fetchProxiesMap(api: ApiEndpoint): IO[Map[String, RawProxy]] =
    requestJson(api, Method.GET, baseUri(api) / "proxies", timeout = 10.seconds).flatMap { json =>
      json.hcursor.downField("proxies").as[Map[String, Json]] match
        case Left(err) => IO.raiseError(SingboxFailure("singbox_api", s"Invalid /proxies payload: ${err.message}"))
        case Right(entries) => IO.pure(entries.map((k, v) => k -> decodeRawProxy(k, v)))
    }

  private def fetchSingleProxy(api: ApiEndpoint, name: String): IO[RawProxy] =
    requestJson(api, Method.GET, baseUri(api) / "proxies" / name, timeout = 10.seconds).map { json =>
      decodeRawProxy(name, json)
    }

  private def requestJson(
      api: ApiEndpoint,
      method: Method,
      uri: Uri,
      body: Option[Json] = None,
      timeout: FiniteDuration
  ): IO[Json] =
    sendRaw(api, method, uri, body, timeout).flatMap { (status, text) =>
      if status >= 200 && status < 300 then parseJsonText(text)
      else if status == 401 || status == 403 then
        IO.raiseError(SingboxFailure("singbox_auth", s"Sing-box Clash API rejected authentication (HTTP $status)"))
      else if status == 404 then
        IO.raiseError(SingboxFailure("singbox_not_found", s"Sing-box resource not found: ${extractMessage(text)}"))
      else
        IO.raiseError(SingboxFailure("singbox_api", s"Sing-box API ${method.name} ${uri.path.renderString} -> HTTP $status: ${extractMessage(text)}"))
    }

  private def sendRaw(
      api: ApiEndpoint,
      method: Method,
      uri: Uri,
      body: Option[Json],
      timeout: FiniteDuration
  ): IO[(Int, String)] =
    val authHeader = Option.when(api.secret.nonEmpty)(Header.Raw(CIString("Authorization"), s"Bearer ${api.secret}"))
    val ctHeader = body.map(_ => Header.Raw(CIString("Content-Type"), "application/json"))
    val headers = Headers(List(authHeader, ctHeader).flatten)
    val baseReq = Request[IO](method = method, uri = uri, headers = headers)
    val req = body.fold(baseReq)(json => baseReq.withEntity(json.noSpaces))

    client.run(req).use(resp => readBoundedBody(resp).map(text => (resp.status.code, text)))
      .timeoutTo(timeout, IO.raiseError(SingboxFailure("singbox_timeout", s"Sing-box Clash API ${method.name} ${uri.path.renderString} timed out after ${timeout.toSeconds}s")))
      .adaptError {
        case err: SingboxFailure => err
        case other =>
          SingboxFailure("singbox_api", s"Sing-box Clash API ${method.name} ${uri.path.renderString} unreachable: ${Option(other.getMessage).getOrElse(other.getClass.getSimpleName)}")
      }

  private def readBoundedBody(resp: Response[IO]): IO[String] =
    resp.body.chunks.scan((0, Vector.empty[Chunk[Byte]])) { case ((total, acc), chunk) =>
      val next = total + chunk.size
      if next > MaxControllerBytes then
        throw SingboxFailure("singbox_limit", s"Sing-box Clash API payload exceeds ${MaxControllerBytes / 1024} KiB")
      (next, acc :+ chunk)
    }.compile.lastOrError.map { case (_, chunks) =>
      val buf = new Array[Byte](chunks.iterator.map(_.size).sum)
      var offset = 0
      chunks.foreach { c =>
        val arr = c.toArray
        System.arraycopy(arr, 0, buf, offset, arr.length)
        offset += arr.length
      }
      new String(buf, UTF_8)
    }

object ClashApi:
  val DefaultDelayUrl = "https://www.gstatic.com/generate_204"
  val DefaultDelayTimeoutMs = 5000
  val MaxControllerBytes: Int = 5 * 1024 * 1024
  private val GroupKindsLower = Set("selector", "urltest", "fallback", "loadbalance")

  private def isGroupKind(kind: String): Boolean =
    GroupKindsLower.contains(kind.toLowerCase(Locale.ROOT))

  private final case class RawProxy(
      name: String,
      kind: String,
      now: String,
      all: Vector[String],
      alive: Boolean,
      lastDelayMs: Option[Int]
  )

  private def baseUri(api: ApiEndpoint): Uri =
    Uri.fromString(api.baseUrl) match
      case Right(uri) => uri
      case Left(err) => throw SingboxFailure("invalid_singbox", s"Invalid sing-box Clash API URL '${api.baseUrl}': ${err.message}")

  private def requireNonBlank(field: String, value: String): String =
    val trimmed = value.trim
    if trimmed.isEmpty then throw SingboxFailure("invalid_singbox", s"'$field' cannot be blank")
    trimmed

  private def validateDelayUrl(url: String): String =
    val trimmed = requireNonBlank("url", url)
    Uri.fromString(trimmed) match
      case Right(u) if u.scheme.exists(s => s.value == "http" || s.value == "https") => trimmed
      case _ => throw SingboxFailure("invalid_singbox", s"Invalid probe url '$trimmed' (expected http:// or https://)")

  private def parseJsonText(text: String): IO[Json] =
    parse(text) match
      case Right(json) => IO.pure(json)
      case Left(err) => IO.raiseError(SingboxFailure("singbox_api", s"Invalid JSON from sing-box Clash API: ${err.message}"))

  private def extractMessage(text: String): String =
    parse(text).toOption
      .flatMap(_.hcursor.get[String]("message").toOption)
      .map(_.trim)
      .filter(_.nonEmpty)
      .getOrElse(text.trim.take(200))

  private def decodeRawProxy(fallbackName: String, json: Json): RawProxy =
    val c = json.hcursor
    val name = c.get[String]("name").toOption.filter(_.nonEmpty).getOrElse(fallbackName)
    val kind = c.get[String]("type").getOrElse("Unknown")
    val now = c.get[String]("now").getOrElse("")
    val all = c.downField("all").as[Vector[String]].getOrElse(Vector.empty)
    val history = c.downField("history").as[Vector[Json]].getOrElse(Vector.empty)
    val lastDelay = history.lastOption.flatMap(_.hcursor.get[Int]("delay").toOption).filter(_ > 0)
    val alive = c.get[Boolean]("alive").toOption.getOrElse(history.isEmpty || lastDelay.isDefined)
    RawProxy(name, kind, now, all, alive, lastDelay)

  private def decodeConnection(json: Json): ProxyConnection =
    val c: HCursor = json.hcursor
    val meta = c.downField("metadata")
    val host = meta.get[String]("host").toOption.map(_.trim).filter(_.nonEmpty)
      .orElse(meta.get[String]("sniffHost").toOption.map(_.trim).filter(_.nonEmpty))
      .orElse(meta.get[String]("destinationIP").toOption.map(_.trim).filter(_.nonEmpty))
      .getOrElse("")
    val ruleName = c.get[String]("rule").getOrElse("")
    val rulePayload = c.get[String]("rulePayload").getOrElse("")
    val combinedRule = if rulePayload.nonEmpty then s"$ruleName($rulePayload)" else ruleName
    ProxyConnection(
      id = c.get[String]("id").getOrElse(""),
      host = host,
      network = meta.get[String]("network").getOrElse(""),
      sourceIp = meta.get[String]("sourceIP").getOrElse(""),
      destinationIp = meta.get[String]("destinationIP").getOrElse(""),
      destinationPort = meta.get[String]("destinationPort").orElse(meta.get[Int]("destinationPort").map(_.toString)).getOrElse(""),
      downloadBytes = c.get[Long]("download").getOrElse(0L),
      uploadBytes = c.get[Long]("upload").getOrElse(0L),
      chains = c.downField("chains").as[Vector[String]].getOrElse(Vector.empty),
      rule = combinedRule,
      start = c.get[String]("start").getOrElse("")
    )
