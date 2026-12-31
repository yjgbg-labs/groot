package groot.singbox

import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import java.util.Locale
import java.util.regex.{Pattern, PatternSyntaxException}
import scala.collection.mutable

/** Parses remote proxy subscriptions in either native sing-box JSON format or Clash Meta YAML format into
  * normalized sing-box outbound JSON objects. Never includes raw subscription URLs or credentials in error messages.
  */
object SubscriptionParser:

  private val NonNodeOutboundTypes = Set("selector", "urltest", "direct", "block", "dns")

  final case class ParsedSubscription(format: String, nodes: Vector[Json])

  def parseSubscription(rawText: String, excludeRegex: Option[String] = None): Either[SingboxFailure, ParsedSubscription] =
    val cleaned = rawText.stripPrefix("\uFEFF").trim
    if cleaned.isEmpty then
      Left(SingboxFailure("singbox_sub_invalid", "Subscription response body is empty"))
    else
      compileOptRegex("exclude", excludeRegex).flatMap { excludePat =>
        val parsedResult: Either[SingboxFailure, (String, Vector[Json])] =
          if cleaned.startsWith("{") || cleaned.startsWith("[") then
            parseSingboxJson(cleaned).map("sing-box-json" -> _)
          else
            parseClashYaml(cleaned).map("clash-yaml" -> _)

        parsedResult.flatMap { (fmt, rawNodes) =>
          val filtered = rawNodes.filter { node =>
            val tag = tagOf(node)
            tag.nonEmpty && excludePat.forall(p => !p.matcher(tag).find())
          }
          if filtered.isEmpty then
            Left(SingboxFailure("singbox_sub_invalid", s"Subscription ($fmt) yielded 0 usable proxy nodes"))
          else
            Right(ParsedSubscription(fmt, deduplicateTags(filtered)))
        }
      }

  private[singbox] def compileOptRegex(fieldName: String, raw: Option[String]): Either[SingboxFailure, Option[Pattern]] =
    raw.map(_.trim).filter(_.nonEmpty) match
      case None => Right(None)
      case Some(expr) =>
        try Right(Some(Pattern.compile(expr)))
        catch
          case e: PatternSyntaxException =>
            Left(SingboxFailure("invalid_singbox", s"Invalid $fieldName regex '$expr': ${e.getDescription}"))

  private[singbox] def tagOf(node: Json): String =
    node.hcursor.get[String]("tag").toOption.map(_.trim).getOrElse("")

  private[singbox] def typeOf(node: Json): String =
    node.hcursor.get[String]("type").toOption.map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("unknown")

  private[singbox] def deduplicateTags(nodes: Vector[Json], reserved: Set[String] = Set.empty): Vector[Json] =
    val seen = mutable.HashSet.from(reserved)
    nodes.map { node =>
      val base = tagOf(node)
      val unique =
        if !seen.contains(base) then base
        else
          var idx = 2
          while seen.contains(s"$base #$idx") do idx += 1
          s"$base #$idx"
      seen += unique
      if unique == base then node
      else node.mapObject(_.add("tag", Json.fromString(unique)))
    }

  private def parseSingboxJson(text: String): Either[SingboxFailure, Vector[Json]] =
    parse(text) match
      case Left(err) =>
        Left(SingboxFailure("singbox_sub_invalid", s"Failed to parse sing-box JSON subscription: ${err.message}"))
      case Right(json) =>
        val candidatesOpt: Option[Vector[Json]] =
          if json.isArray then json.asArray
          else json.hcursor.downField("outbounds").as[Vector[Json]].toOption

        candidatesOpt match
          case None =>
            Left(SingboxFailure("singbox_sub_invalid", "JSON subscription does not contain an 'outbounds' array"))
          case Some(items) =>
            val nodes = items.filter { item =>
              val tpe = typeOf(item)
              val tag = tagOf(item)
              item.isObject && tag.nonEmpty && tpe.nonEmpty && tpe != "unknown" && !NonNodeOutboundTypes.contains(tpe)
            }
            Right(nodes)

  // --- Minimal zero-dependency Clash Meta YAML `proxies:` converter ---

  private sealed trait YVal
  private object YVal:
    final case class Str(value: String) extends YVal
    final case class Arr(items: Vector[String]) extends YVal
    final case class Obj(fields: Map[String, YVal]) extends YVal

  private def parseClashYaml(text: String): Either[SingboxFailure, Vector[Json]] =
    val lines = text.replace("\r\n", "\n").replace('\r', '\n').split("\n", -1).toVector
    val proxiesStart = lines.indexWhere { raw =>
      val t = stripYamlComment(raw).trim
      t == "proxies:" || t.startsWith("proxies:")
    }
    if proxiesStart < 0 then
      Left(SingboxFailure("singbox_sub_invalid", "Subscription is neither valid sing-box JSON nor Clash YAML with 'proxies:'"))
    else
      val entries = extractYamlProxies(lines.drop(proxiesStart + 1))
      val converted = entries.flatMap(clashMapToSingboxOutbound)
      Right(converted)

  private def extractYamlProxies(lines: Vector[String]): Vector[Map[String, YVal]] =
    val results = Vector.newBuilder[Map[String, YVal]]
    var i = 0
    var stop = false
    while i < lines.length && !stop do
      val raw = lines(i)
      val cleaned = stripYamlComment(raw)
      val trimmed = cleaned.trim
      if trimmed.isEmpty then
        i += 1
      else
        val indent = leadingSpaces(cleaned)
        // Stop when hitting another top-level YAML key (indent == 0 and not a list item)
        if indent == 0 && !trimmed.startsWith("-") then
          stop = true
        else if trimmed.startsWith("-") then
          val afterDash = trimmed.drop(1).trim
          if afterDash.startsWith("{") && afterDash.endsWith("}") then
            val map = parseFlowMap(afterDash.substring(1, afterDash.length - 1))
            if map.nonEmpty then results += map
            i += 1
          else
            // Block-style YAML list entry: `- key: val` followed by deeper-indented lines
            val itemIndent = indent
            val blockLines = Vector.newBuilder[(Int, String)]
            if afterDash.nonEmpty then
              blockLines += ((itemIndent + 2, afterDash))
            i += 1
            var inBlock = true
            while i < lines.length && inBlock do
              val nextClean = stripYamlComment(lines(i))
              val nextTrim = nextClean.trim
              if nextTrim.isEmpty then
                i += 1
              else
                val nextIndent = leadingSpaces(nextClean)
                if nextIndent <= itemIndent then inBlock = false
                else
                  blockLines += ((nextIndent, nextTrim))
                  i += 1
            val map = parseBlockMap(blockLines.result())
            if map.nonEmpty then results += map
        else
          i += 1
    results.result()

  private def parseBlockMap(lines: Vector[(Int, String)]): Map[String, YVal] =
    if lines.isEmpty then Map.empty
    else
      val baseIndent = lines.map(_._1).min
      val out = mutable.LinkedHashMap.empty[String, YVal]
      var i = 0
      while i < lines.length do
        val (ind, text) = lines(i)
        if ind == baseIndent then
          splitKeyValue(text) match
            case Some((k, v)) if v.nonEmpty =>
              out(k) = parseScalarOrInline(v)
              i += 1
            case Some((k, _)) =>
              // Nested map or nested list
              i += 1
              val children = Vector.newBuilder[(Int, String)]
              while i < lines.length && lines(i)._1 > baseIndent do
                children += lines(i)
                i += 1
              val childVec = children.result()
              if childVec.forall(_._2.startsWith("-")) then
                val arr = childVec.map(_._2.drop(1).trim).map(unquoteYamlScalar).filter(_.nonEmpty)
                out(k) = YVal.Arr(arr)
              else
                out(k) = YVal.Obj(parseBlockMap(childVec))
            case None =>
              i += 1
        else
          i += 1
      out.toMap

  private def parseFlowMap(inner: String): Map[String, YVal] =
    splitTopLevel(inner, ',').flatMap { part =>
      splitKeyValue(part.trim).map { (k, v) =>
        k -> parseScalarOrInline(v)
      }
    }.toMap

  private def parseScalarOrInline(raw: String): YVal =
    val t = raw.trim
    if t.startsWith("[") && t.endsWith("]") then
      val inner = t.substring(1, t.length - 1).trim
      val items = if inner.isEmpty then Vector.empty else splitTopLevel(inner, ',').map(unquoteYamlScalar)
      YVal.Arr(items)
    else if t.startsWith("{") && t.endsWith("}") then
      YVal.Obj(parseFlowMap(t.substring(1, t.length - 1)))
    else
      YVal.Str(unquoteYamlScalar(t))

  private def splitKeyValue(text: String): Option[(String, String)] =
    var inSingle = false
    var inDouble = false
    var escaped = false
    var idx = 0
    var found = -1
    while idx < text.length && found < 0 do
      val c = text.charAt(idx)
      if escaped then escaped = false
      else if c == '\\' && inDouble then escaped = true
      else if c == '\'' && !inDouble then inSingle = !inSingle
      else if c == '"' && !inSingle then inDouble = !inDouble
      else if c == ':' && !inSingle && !inDouble then
        if idx + 1 == text.length || text.charAt(idx + 1).isWhitespace then found = idx
      idx += 1
    if found <= 0 then None
    else
      val key = unquoteYamlScalar(text.substring(0, found).trim)
      val value = text.substring(found + 1).trim
      Option.when(key.nonEmpty)(key -> value)

  private def splitTopLevel(text: String, sep: Char): Vector[String] =
    val buf = Vector.newBuilder[String]
    val cur = new java.lang.StringBuilder
    var inSingle = false
    var inDouble = false
    var escaped = false
    var depth = 0
    var i = 0
    while i < text.length do
      val c = text.charAt(i)
      if escaped then
        cur.append(c)
        escaped = false
      else if c == '\\' && inDouble then
        cur.append(c)
        escaped = true
      else if c == '\'' && !inDouble then
        inSingle = !inSingle
        cur.append(c)
      else if c == '"' && !inSingle then
        inDouble = !inDouble
        cur.append(c)
      else if !inSingle && !inDouble && (c == '{' || c == '[') then
        depth += 1
        cur.append(c)
      else if !inSingle && !inDouble && (c == '}' || c == ']') then
        depth = (depth - 1).max(0)
        cur.append(c)
      else if !inSingle && !inDouble && depth == 0 && c == sep then
        buf += cur.toString
        cur.setLength(0)
      else
        cur.append(c)
      i += 1
    if cur.length() > 0 then buf += cur.toString
    buf.result()

  private def stripYamlComment(line: String): String =
    var inSingle = false
    var inDouble = false
    var escaped = false
    var i = 0
    while i < line.length do
      val c = line.charAt(i)
      if escaped then escaped = false
      else if c == '\\' && inDouble then escaped = true
      else if c == '\'' && !inDouble then inSingle = !inSingle
      else if c == '"' && !inSingle then inDouble = !inDouble
      else if c == '#' && !inSingle && !inDouble && (i == 0 || line.charAt(i - 1).isWhitespace) then
        return line.substring(0, i)
      i += 1
    line

  private def unquoteYamlScalar(raw: String): String =
    val t = raw.trim
    if t.length >= 2 && t.startsWith("'") && t.endsWith("'") then
      t.substring(1, t.length - 1).replace("''", "'")
    else if t.length >= 2 && t.startsWith("\"") && t.endsWith("\"") then
      parse(t).flatMap(_.as[String]).getOrElse(t.substring(1, t.length - 1))
    else t

  private def leadingSpaces(s: String): Int =
    var i = 0
    while i < s.length && s.charAt(i) == ' ' do i += 1
    i

  private def getStr(m: Map[String, YVal], key: String): Option[String] =
    m.get(key).collect { case YVal.Str(v) if v.nonEmpty && v != "null" && v != "~" => v }

  private def getInt(m: Map[String, YVal], key: String): Option[Int] =
    getStr(m, key).flatMap(_.toIntOption)

  private def getBool(m: Map[String, YVal], key: String): Option[Boolean] =
    getStr(m, key).flatMap {
      case s if s.equalsIgnoreCase("true") => Some(true)
      case s if s.equalsIgnoreCase("false") => Some(false)
      case _ => None
    }

  private def getArr(m: Map[String, YVal], key: String): Vector[String] =
    m.get(key) match
      case Some(YVal.Arr(items)) => items.filter(_.nonEmpty)
      case Some(YVal.Str(single)) if single.nonEmpty => Vector(single)
      case _ => Vector.empty

  private def getObj(m: Map[String, YVal], key: String): Map[String, YVal] =
    m.get(key).collect { case YVal.Obj(fields) => fields }.getOrElse(Map.empty)

  private def buildTls(
      m: Map[String, YVal],
      defaultEnabled: Boolean,
      sniKeys: Vector[String] = Vector("sni", "servername")
  ): Option[Json] =
    val enabled = getBool(m, "tls").getOrElse(defaultEnabled)
    if !enabled then None
    else
      val serverName = sniKeys.iterator.flatMap(getStr(m, _)).nextOption().orElse(getStr(m, "server"))
      val insecure = getBool(m, "skip-cert-verify")
      val alpn = getArr(m, "alpn")
      val fp = getStr(m, "client-fingerprint")
      val reality = getObj(m, "reality-opts")
      val fields = Vector.newBuilder[(String, Json)]
      fields += ("enabled" -> Json.True)
      serverName.foreach(sn => fields += ("server_name" -> Json.fromString(sn)))
      insecure.filter(identity).foreach(_ => fields += ("insecure" -> Json.True))
      if alpn.nonEmpty then fields += ("alpn" -> Json.fromValues(alpn.map(Json.fromString)))
      fp.foreach { f =>
        fields += ("utls" -> Json.obj("enabled" -> Json.True, "fingerprint" -> Json.fromString(f)))
      }
      getStr(reality, "public-key").foreach { pk =>
        val rFields = Vector.newBuilder[(String, Json)]
        rFields += ("enabled" -> Json.True)
        rFields += ("public_key" -> Json.fromString(pk))
        getStr(reality, "short-id").foreach(sid => rFields += ("short_id" -> Json.fromString(sid)))
        fields += ("reality" -> Json.fromFields(rFields.result()))
      }
      Some(Json.fromFields(fields.result()))

  private def buildTransport(m: Map[String, YVal]): Option[Json] =
    getStr(m, "network").map(_.toLowerCase(Locale.ROOT)) match
      case Some("ws") =>
        val ws = getObj(m, "ws-opts")
        val headersObj = getObj(ws, "headers")
        val fields = Vector.newBuilder[(String, Json)]
        fields += ("type" -> Json.fromString("ws"))
        getStr(ws, "path").foreach(p => fields += ("path" -> Json.fromString(p)))
        if headersObj.nonEmpty then
          val hJson = Json.fromFields(headersObj.collect { case (hk, YVal.Str(hv)) => hk -> Json.fromString(hv) })
          fields += ("headers" -> hJson)
        Some(Json.fromFields(fields.result()))
      case Some("grpc") =>
        val grpc = getObj(m, "grpc-opts")
        val fields = Vector.newBuilder[(String, Json)]
        fields += ("type" -> Json.fromString("grpc"))
        getStr(grpc, "grpc-service-name").foreach(sn => fields += ("service_name" -> Json.fromString(sn)))
        Some(Json.fromFields(fields.result()))
      case _ => None

  private def clashMapToSingboxOutbound(m: Map[String, YVal]): Option[Json] =
    for
      name <- getStr(m, "name")
      rawType <- getStr(m, "type").map(_.toLowerCase(Locale.ROOT))
      server <- getStr(m, "server")
      port <- getInt(m, "port").filter(p => p >= 1 && p <= 65535)
      json <- rawType match
        case "trojan" =>
          getStr(m, "password").map { password =>
            val f = Vector.newBuilder[(String, Json)]
            f += ("type" -> Json.fromString("trojan"))
            f += ("tag" -> Json.fromString(name))
            f += ("server" -> Json.fromString(server))
            f += ("server_port" -> Json.fromInt(port))
            f += ("password" -> Json.fromString(password))
            if getBool(m, "udp").contains(false) then f += ("network" -> Json.fromString("tcp"))
            buildTls(m, defaultEnabled = true).foreach(t => f += ("tls" -> t))
            buildTransport(m).foreach(tr => f += ("transport" -> tr))
            Json.fromFields(f.result())
          }

        case "hysteria2" =>
          getStr(m, "password").map { password =>
            val f = Vector.newBuilder[(String, Json)]
            f += ("type" -> Json.fromString("hysteria2"))
            f += ("tag" -> Json.fromString(name))
            f += ("server" -> Json.fromString(server))
            f += ("server_port" -> Json.fromInt(port))
            f += ("password" -> Json.fromString(password))
            getStr(m, "obfs").foreach { obfsType =>
              val obfsFields = Vector.newBuilder[(String, Json)]
              obfsFields += ("type" -> Json.fromString(obfsType))
              getStr(m, "obfs-password").foreach(pw => obfsFields += ("password" -> Json.fromString(pw)))
              f += ("obfs" -> Json.fromFields(obfsFields.result()))
            }
            buildTls(m, defaultEnabled = true, sniKeys = Vector("sni")).foreach(t => f += ("tls" -> t))
            Json.fromFields(f.result())
          }

        case "anytls" =>
          getStr(m, "password").map { password =>
            val f = Vector.newBuilder[(String, Json)]
            f += ("type" -> Json.fromString("anytls"))
            f += ("tag" -> Json.fromString(name))
            f += ("server" -> Json.fromString(server))
            f += ("server_port" -> Json.fromInt(port))
            f += ("password" -> Json.fromString(password))
            buildTls(m, defaultEnabled = true).foreach(t => f += ("tls" -> t))
            Json.fromFields(f.result())
          }

        case "ss" | "shadowsocks" =>
          for
            cipher <- getStr(m, "cipher")
            password <- getStr(m, "password")
          yield
            val f = Vector.newBuilder[(String, Json)]
            f += ("type" -> Json.fromString("shadowsocks"))
            f += ("tag" -> Json.fromString(name))
            f += ("server" -> Json.fromString(server))
            f += ("server_port" -> Json.fromInt(port))
            f += ("method" -> Json.fromString(cipher))
            f += ("password" -> Json.fromString(password))
            if getBool(m, "udp").contains(false) then f += ("network" -> Json.fromString("tcp"))
            Json.fromFields(f.result())

        case "vless" =>
          getStr(m, "uuid").map { uuid =>
            val f = Vector.newBuilder[(String, Json)]
            f += ("type" -> Json.fromString("vless"))
            f += ("tag" -> Json.fromString(name))
            f += ("server" -> Json.fromString(server))
            f += ("server_port" -> Json.fromInt(port))
            f += ("uuid" -> Json.fromString(uuid))
            getStr(m, "flow").foreach(fl => f += ("flow" -> Json.fromString(fl)))
            if getBool(m, "udp").contains(false) then f += ("network" -> Json.fromString("tcp"))
            buildTls(m, defaultEnabled = false, sniKeys = Vector("servername", "sni")).foreach(t => f += ("tls" -> t))
            buildTransport(m).foreach(tr => f += ("transport" -> tr))
            Json.fromFields(f.result())
          }

        case "vmess" =>
          getStr(m, "uuid").map { uuid =>
            val f = Vector.newBuilder[(String, Json)]
            f += ("type" -> Json.fromString("vmess"))
            f += ("tag" -> Json.fromString(name))
            f += ("server" -> Json.fromString(server))
            f += ("server_port" -> Json.fromInt(port))
            f += ("uuid" -> Json.fromString(uuid))
            f += ("security" -> Json.fromString(getStr(m, "cipher").getOrElse("auto")))
            getInt(m, "alterId").filter(_ > 0).foreach(aid => f += ("alter_id" -> Json.fromInt(aid)))
            if getBool(m, "udp").contains(false) then f += ("network" -> Json.fromString("tcp"))
            buildTls(m, defaultEnabled = false, sniKeys = Vector("servername", "sni")).foreach(t => f += ("tls" -> t))
            buildTransport(m).foreach(tr => f += ("transport" -> tr))
            Json.fromFields(f.result())
          }

        case "socks5" =>
          val f = Vector.newBuilder[(String, Json)]
          f += ("type" -> Json.fromString("socks"))
          f += ("tag" -> Json.fromString(name))
          f += ("server" -> Json.fromString(server))
          f += ("server_port" -> Json.fromInt(port))
          f += ("version" -> Json.fromString("5"))
          getStr(m, "username").foreach(u => f += ("username" -> Json.fromString(u)))
          getStr(m, "password").foreach(p => f += ("password" -> Json.fromString(p)))
          Some(Json.fromFields(f.result()))

        case "http" =>
          val f = Vector.newBuilder[(String, Json)]
          f += ("type" -> Json.fromString("http"))
          f += ("tag" -> Json.fromString(name))
          f += ("server" -> Json.fromString(server))
          f += ("server_port" -> Json.fromInt(port))
          getStr(m, "username").foreach(u => f += ("username" -> Json.fromString(u)))
          getStr(m, "password").foreach(p => f += ("password" -> Json.fromString(p)))
          buildTls(m, defaultEnabled = false).foreach(t => f += ("tls" -> t))
          Some(Json.fromFields(f.result()))

        case _ => None
    yield Json.fromJsonObject(JsonObject.fromIterable(json.asObject.get.toIterable))
