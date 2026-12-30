package groot.cast

import groot.mpv.MpvValidation
import io.circe.Json
import io.circe.parser.parse
import java.net.{Inet4Address, NetworkInterface, URI, URLDecoder}
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import java.util.Locale
import scala.jdk.CollectionConverters.*

private[cast] object CastProtocol:
  val SsdpMulticastAddr = "239.255.255.250"

  val SinkProtocols: String = Vector(
    "http-get:*:video/mp4:*",
    "http-get:*:application/vnd.apple.mpegurl:*",
    "http-get:*:application/x-mpegURL:*",
    "http-get:*:audio/mpegurl:*",
    "http-get:*:video/mp2t:*",
    "http-get:*:video/vnd.dlna.mpeg-tts:*",
    "http-get:*:video/mpeg:*",
    "http-get:*:video/x-matroska:*",
    "http-get:*:video/x-msvideo:*",
    "http-get:*:video/x-flv:*",
    "http-get:*:video/webm:*",
    "http-get:*:video/quicktime:*",
    "http-get:*:video/3gpp:*",
    "http-get:*:audio/mpeg:*",
    "http-get:*:audio/mp4:*",
    "http-get:*:audio/x-m4a:*",
    "http-get:*:audio/aac:*",
    "http-get:*:audio/flac:*",
    "http-get:*:audio/wav:*",
    "http-get:*:audio/ogg:*"
  ).mkString(",")

  val UpnpServices: Vector[String] = Vector("AVTransport", "RenderingControl", "ConnectionManager", "NirvanaControl")

  final case class DeviceDescriptor(ip: String, port: Int, uuid: String, name: String)
  final case class ParsedSoapRequest(action: String, args: Map[String, String])
  final case class DidlMetadata(title: Option[String], durationSec: Option[Double], sourceApp: Option[String])
  final case class HttpHeaderProfile(userAgent: String, headers: Map[String, String])

  enum NvaInboundFrame:
    case Heartbeat(version: Int)
    case Command(version: Int, action: String, content: Json)

  def xmlEscape(raw: String): String =
    val s = Option(raw).getOrElse("")
    val sb = new java.lang.StringBuilder(s.length + 16)
    var i = 0
    while i < s.length do
      s.charAt(i) match
        case '&'  => sb.append("&amp;")
        case '<'  => sb.append("&lt;")
        case '>'  => sb.append("&gt;")
        case '"'  => sb.append("&quot;")
        case '\'' => sb.append("&apos;")
        case ch   => sb.append(ch)
      i += 1
    sb.toString

  private val CdataPattern = """(?s)<!\[CDATA\[(.*?)\]\]>""".r
  private val EntityPattern = """(?i)&(#x[0-9a-fA-F]+|#\d+|amp|lt|gt|quot|apos);""".r

  def decodeXmlEntities(raw: String): String =
    if raw == null || raw.isEmpty then ""
    else
      val unwrapped = CdataPattern.replaceAllIn(raw, m => java.util.regex.Matcher.quoteReplacement(m.group(1)))
      EntityPattern.replaceAllIn(
        unwrapped,
        m => {
          val ent = m.group(1)
          val lower = ent.toLowerCase(Locale.ROOT)
          val decoded = lower match
            case "amp"  => "&"
            case "lt"   => "<"
            case "gt"   => ">"
            case "quot" => "\""
            case "apos" => "'"
            case hex if hex.startsWith("#x") =>
              scala.util.Try(Integer.parseInt(hex.substring(2), 16)).toOption
                .filter(cp => cp > 0 && Character.isValidCodePoint(cp))
                .map(cp => new String(Character.toChars(cp)))
                .getOrElse(m.matched)
            case dec if dec.startsWith("#") =>
              scala.util.Try(Integer.parseInt(dec.substring(1), 10)).toOption
                .filter(cp => cp > 0 && Character.isValidCodePoint(cp))
                .map(cp => new String(Character.toChars(cp)))
                .getOrElse(m.matched)
            case _ => m.matched
          java.util.regex.Matcher.quoteReplacement(decoded)
        }
      )

  def parseHmsToSeconds(raw: String): Option[Double] =
    MpvValidation.parseHmsSeconds(raw)

  def formatSecondsToHms(sec: Double): String =
    val clamped = if sec.isFinite && sec > 0.0 then math.floor(sec).toLong else 0L
    val h = clamped / 3600L
    val m = (clamped % 3600L) / 60L
    val s = clamped % 60L
    f"$h%02d:$m%02d:$s%02d"

  private val XxeGuardPattern = """(?i)<!DOCTYPE|<!ENTITY""".r
  private val SoapBodyPattern = """(?is)<(?:[A-Za-z0-9_-]+:)?Body\b[^>]*>(.*?)</(?:[A-Za-z0-9_-]+:)?Body>""".r
  private val SoapActionOpenPattern = """(?s)^<(?:[A-Za-z0-9_-]+:)?([A-Za-z0-9_]+)\b[^>]*>(.*?)</(?:[A-Za-z0-9_-]+:)?\1\s*>""".r
  private val SoapActionSelfPattern = """(?s)^<(?:[A-Za-z0-9_-]+:)?([A-Za-z0-9_]+)\b[^>]*/>""".r
  private val SoapHeaderActionPattern = """#([A-Za-z0-9_]+)$""".r
  private val SoapArgPattern =
    """(?s)<(?:[A-Za-z0-9_-]+:)?([A-Za-z0-9_]+)\b[^>]*>(.*?)</(?:[A-Za-z0-9_-]+:)?\1\s*>|<(?:[A-Za-z0-9_-]+:)?([A-Za-z0-9_]+)\b[^>]*/>""".r

  def parseSoapRequest(xmlBody: String, soapActionHeader: Option[String] = None): Option[ParsedSoapRequest] =
    if xmlBody == null || xmlBody.isEmpty || xmlBody.length > 1024 * 1024 || XxeGuardPattern.findFirstIn(xmlBody).isDefined then
      None
    else
      val innerBody = SoapBodyPattern.findFirstMatchIn(xmlBody).map(_.group(1).trim).getOrElse(xmlBody.trim)
      val openMatch = SoapActionOpenPattern.findFirstMatchIn(innerBody)
      val selfMatch = if openMatch.isEmpty then SoapActionSelfPattern.findFirstMatchIn(innerBody) else None
      val parsedAction = openMatch.map(_.group(1)).orElse(selfMatch.map(_.group(1))).orElse {
        soapActionHeader.flatMap { hdr =>
          SoapHeaderActionPattern.findFirstMatchIn(hdr.replace("\"", "").trim).map(_.group(1))
        }
      }.getOrElse("")
      if parsedAction.isEmpty || parsedAction == "Fault" then None
      else
        val argsXml = openMatch.map(_.group(2)).getOrElse("")
        val argsBuilder = Map.newBuilder[String, String]
        SoapArgPattern.findAllMatchIn(argsXml).foreach { m =>
          if m.group(1) != null then
            argsBuilder += (m.group(1) -> decodeXmlEntities(Option(m.group(2)).getOrElse("")).trim)
          else if m.group(3) != null then
            argsBuilder += (m.group(3) -> "")
        }
        Some(ParsedSoapRequest(parsedAction, argsBuilder.result()))

  private val DidlTitlePattern = """(?is)<(?:[A-Za-z0-9_-]+:)?title\b[^>]*>(.*?)</(?:[A-Za-z0-9_-]+:)?title>""".r
  private val DidlDurationPattern = """(?i)\bduration\s*=\s*["']([^"']+)["']""".r

  def parseDidlMetadata(rawMeta: String): DidlMetadata =
    if rawMeta == null || rawMeta.isEmpty || XxeGuardPattern.findFirstIn(rawMeta).isDefined then
      DidlMetadata(None, None, None)
    else
      val didl =
        if rawMeta.contains("<DIDL-Lite") || rawMeta.contains("<item") then rawMeta
        else decodeXmlEntities(rawMeta)
      val rawTitle = DidlTitlePattern.findFirstMatchIn(didl).map(m => decodeXmlEntities(m.group(1)).trim)
      val cleanTitle = rawTitle.filter { t =>
        t.nonEmpty &&
        !t.toLowerCase(Locale.ROOT).startsWith("http://") &&
        !t.toLowerCase(Locale.ROOT).startsWith("https://") &&
        t.toLowerCase(Locale.ROOT) != "null" &&
        t != "unknown"
      }.map(_.take(180))
      val duration = DidlDurationPattern.findFirstMatchIn(didl).flatMap(m => parseHmsToSeconds(m.group(1)))
      val lower = didl.toLowerCase(Locale.ROOT)
      val sourceApp =
        if lower.contains("qq.com") || lower.contains("myqcloud.com") || lower.contains("gtimg.com") || lower.contains("qqlive") || lower.contains("txdlna") then
          Some("腾讯视频")
        else if lower.contains("bilibili") || lower.contains("bilivideo") || lower.contains("hdslb") then
          Some("哔哩哔哩")
        else if lower.contains("iqiyi") || lower.contains("qiyi") then
          Some("爱奇艺")
        else if lower.contains("youku") || lower.contains("alicdn") then
          Some("优酷视频")
        else None
      DidlMetadata(cleanTitle, duration, sourceApp)

  def inferSourceAppFromUrl(url: String, fallback: Option[String] = None): String =
    fallback.filter(_.nonEmpty).getOrElse {
      scala.util.Try(URI.create(url.trim).getHost).toOption.flatMap(Option(_)).map(_.toLowerCase(Locale.ROOT)) match
        case Some(host) if host.endsWith("qq.com") || host.endsWith("gtimg.com") || host.endsWith("myqcloud.com") || host.endsWith("smtcdns.net") =>
          "腾讯视频"
        case Some(host) if host.endsWith("bilivideo.com") || host.endsWith("bilibili.com") || host.endsWith("hdslb.com") || host.contains("bili") =>
          "哔哩哔哩"
        case Some(host) if host.endsWith("iqiyi.com") || host.endsWith("inter.iqiyi.com") || host.contains("qiyi") =>
          "爱奇艺"
        case Some(host) if host.endsWith("youku.com") || host.endsWith("ykimg.com") =>
          "优酷视频"
        case _ =>
          "DLNA 投屏"
    }

  def resolveHttpHeadersForCastUrl(url: String): HttpHeaderProfile =
    scala.util.Try(URI.create(url.trim).getHost).toOption.flatMap(Option(_)).map(_.toLowerCase(Locale.ROOT)) match
      case Some(host)
          if host.endsWith("bilivideo.com") ||
            host.endsWith("bilibili.com") ||
            host.endsWith("hdslb.com") ||
            host.endsWith("akamaized.net") =>
        HttpHeaderProfile(
          userAgent = "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 Chrome/134.0.0.0 Safari/537.36",
          headers = Map("Referer" -> "https://www.bilibili.com/")
        )
      case Some(_) =>
        // Tencent Video CDNs (*.tc.qq.com, *.vod2.myqcloud.com, *.smtcdns.net) reject foreign Referer headers with HTTP 403!
        HttpHeaderProfile(
          userAgent = "Mozilla/5.0 (Linux; Android 13; Pixel 7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Mobile Safari/537.36",
          headers = Map.empty
        )
      case None =>
        HttpHeaderProfile("Mozilla/5.0", Map.empty)

  def buildSoapEnvelope(service: String, action: String, outArgs: Seq[(String, String)] = Seq.empty): String =
    val urn = s"urn:schemas-upnp-org:service:$service:1"
    val inner = outArgs.map((k, v) => s"<$k>${xmlEscape(v)}</$k>").mkString
    s"""<?xml version="1.0" encoding="utf-8"?>""" +
      s"""<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/" s:encodingStyle="http://schemas.xmlsoap.org/soap/encoding/">""" +
      s"""<s:Body><u:${action}Response xmlns:u="$urn">$inner</u:${action}Response></s:Body>""" +
      s"""</s:Envelope>"""

  def buildSoapFault(code: Int, description: String): String =
    s"""<?xml version="1.0" encoding="utf-8"?>""" +
      s"""<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/" s:encodingStyle="http://schemas.xmlsoap.org/soap/encoding/">""" +
      s"""<s:Body><s:Fault><faultcode>s:Client</faultcode><faultstring>UPnPError</faultstring>""" +
      s"""<detail><UPnPError xmlns="urn:schemas-upnp-org:control-1-0"><errorCode>$code</errorCode><errorDescription>${xmlEscape(description)}</errorDescription></UPnPError></detail></s:Fault></s:Body></s:Envelope>"""

  def serviceTypeUrn(name: String): String =
    if name == "NirvanaControl" then "urn:app-bilibili-com:service:NirvanaControl:3"
    else s"urn:schemas-upnp-org:service:$name:1"

  def buildDeviceDescriptionXml(desc: DeviceDescriptor): String =
    val servicesXml = UpnpServices.map { name =>
      val domain = if name == "NirvanaControl" then "app-bilibili-com" else "upnp-org"
      s"<service>" +
        s"<serviceType>${serviceTypeUrn(name)}</serviceType>" +
        s"<serviceId>urn:$domain:serviceId:$name</serviceId>" +
        s"<controlURL>/$name/action</controlURL>" +
        s"<eventSubURL>/$name/event</eventSubURL>" +
        s"<SCPDURL>/dlna/$name.xml</SCPDURL>" +
        s"</service>"
    }.mkString

    s"""<?xml version="1.0" encoding="utf-8"?>""" +
      s"""<root xmlns="urn:schemas-upnp-org:device-1-0" xmlns:dlna="urn:schemas-dlna-org:device-1-0">""" +
      s"""<specVersion><major>1</major><minor>0</minor></specVersion>""" +
      s"""<URLBase>http://${xmlEscape(desc.ip)}:${desc.port}/</URLBase>""" +
      s"""<device>""" +
      s"""<deviceType>urn:schemas-upnp-org:device:MediaRenderer:1</deviceType>""" +
      s"""<UDN>uuid:${xmlEscape(desc.uuid)}</UDN>""" +
      s"""<friendlyName>${xmlEscape(desc.name)}</friendlyName>""" +
      s"""<manufacturer>Groot HTPC</manufacturer>""" +
      s"""<manufacturerURL>https://bilibili.com/</manufacturerURL>""" +
      s"""<modelDescription>Groot 4K Living-Room MediaRenderer</modelDescription>""" +
      s"""<modelName>BRAVIA 4K</modelName>""" +
      s"""<modelNumber>2026</modelNumber>""" +
      s"""<serialNumber>2026</serialNumber>""" +
      s"""<X_brandName>ATV</X_brandName>""" +
      s"""<hostVersion>25</hostVersion>""" +
      s"""<ottVersion>105500</ottVersion>""" +
      s"""<channelName>master</channelName>""" +
      s"""<capability>255</capability>""" +
      s"""<dlna:X_DLNADOC>DMR-1.50</dlna:X_DLNADOC>""" +
      s"""<dlna:X_DLNACAP>playcontainer-1-0</dlna:X_DLNACAP>""" +
      s"""<serviceList>$servicesXml</serviceList>""" +
      s"""</device>""" +
      s"""</root>"""

  def buildScpdXml(path: String): String =
    val isRendering = path.contains("Rendering")
    val isConn = path.contains("ConnectionManager")
    val isNva = path.contains("Nirvana")
    type ArgDef = (String, String, String)
    val inst: ArgDef = ("InstanceID", "in", "A_ARG_TYPE_InstanceID")
    val chan: ArgDef = ("Channel", "in", "A_ARG_TYPE_Channel")

    val actions: Vector[(String, Vector[ArgDef])] =
      if isNva then Vector.empty
      else if isRendering then
        Vector(
          "GetVolume" -> Vector(inst, chan, ("CurrentVolume", "out", "Volume")),
          "SetVolume" -> Vector(inst, chan, ("DesiredVolume", "in", "Volume")),
          "GetMute" -> Vector(inst, chan, ("CurrentMute", "out", "Mute")),
          "SetMute" -> Vector(inst, chan, ("DesiredMute", "in", "Mute"))
        )
      else if isConn then
        Vector(
          "GetProtocolInfo" -> Vector(("Source", "out", "SourceProtocolInfo"), ("Sink", "out", "SinkProtocolInfo")),
          "GetCurrentConnectionIDs" -> Vector(("ConnectionIDs", "out", "CurrentConnectionIDs")),
          "GetCurrentConnectionInfo" -> Vector(
            ("ConnectionID", "in", "A_ARG_TYPE_ConnectionID"),
            ("RcsID", "out", "A_ARG_TYPE_RcsID"),
            ("AVTransportID", "out", "A_ARG_TYPE_AVTransportID"),
            ("ProtocolInfo", "out", "A_ARG_TYPE_ProtocolInfo"),
            ("PeerConnectionManager", "out", "A_ARG_TYPE_ConnectionManager"),
            ("PeerConnectionID", "out", "A_ARG_TYPE_ConnectionID"),
            ("Direction", "out", "A_ARG_TYPE_Direction"),
            ("Status", "out", "A_ARG_TYPE_ConnectionStatus")
          )
        )
      else
        Vector(
          "SetAVTransportURI" -> Vector(inst, ("CurrentURI", "in", "AVTransportURI"), ("CurrentURIMetaData", "in", "AVTransportURIMetaData")),
          "SetNextAVTransportURI" -> Vector(inst, ("NextURI", "in", "NextAVTransportURI"), ("NextURIMetaData", "in", "NextAVTransportURIMetaData")),
          "Play" -> Vector(inst, ("Speed", "in", "TransportPlaySpeed")),
          "Pause" -> Vector(inst),
          "Stop" -> Vector(inst),
          "Next" -> Vector(inst),
          "Previous" -> Vector(inst),
          "Seek" -> Vector(inst, ("Unit", "in", "A_ARG_TYPE_SeekMode"), ("Target", "in", "A_ARG_TYPE_SeekTarget")),
          "GetTransportInfo" -> Vector(
            inst,
            ("CurrentTransportState", "out", "TransportState"),
            ("CurrentTransportStatus", "out", "TransportStatus"),
            ("CurrentSpeed", "out", "TransportPlaySpeed")
          ),
          "GetPositionInfo" -> Vector(
            inst,
            ("Track", "out", "CurrentTrack"),
            ("TrackDuration", "out", "CurrentTrackDuration"),
            ("TrackMetaData", "out", "CurrentTrackMetaData"),
            ("TrackURI", "out", "CurrentTrackURI"),
            ("RelTime", "out", "RelativeTimePosition"),
            ("AbsTime", "out", "AbsoluteTimePosition"),
            ("RelCount", "out", "RelativeCounterPosition"),
            ("AbsCount", "out", "AbsoluteCounterPosition")
          ),
          "GetMediaInfo" -> Vector(
            inst,
            ("NrTracks", "out", "NumberOfTracks"),
            ("MediaDuration", "out", "CurrentMediaDuration"),
            ("CurrentURI", "out", "AVTransportURI"),
            ("CurrentURIMetaData", "out", "AVTransportURIMetaData"),
            ("NextURI", "out", "NextAVTransportURI"),
            ("NextURIMetaData", "out", "NextAVTransportURIMetaData"),
            ("PlayMedium", "out", "PlaybackStorageMedium"),
            ("RecordMedium", "out", "RecordStorageMedium"),
            ("WriteStatus", "out", "RecordMediumWriteStatus")
          ),
          "GetDeviceCapabilities" -> Vector(
            inst,
            ("PlayMedia", "out", "PossiblePlaybackStorageMedia"),
            ("RecMedia", "out", "PossibleRecordStorageMedia"),
            ("RecQualityModes", "out", "PossibleRecordQualityModes")
          ),
          "GetTransportSettings" -> Vector(
            inst,
            ("PlayMode", "out", "CurrentPlayMode"),
            ("RecQualityMode", "out", "CurrentRecordQualityMode")
          ),
          "GetCurrentTransportActions" -> Vector(inst, ("Actions", "out", "CurrentTransportActions"))
        )

    val baseVars = actions.flatMap(_._2.map(_._3)).distinct
    val allVars = if isNva || baseVars.contains("LastChange") then baseVars else baseVars :+ "LastChange"

    val actionsXml = actions.map { (name, argList) =>
      val argsStr = argList.map { (argName, dir, rel) =>
        s"<argument><name>$argName</name><direction>$dir</direction><relatedStateVariable>$rel</relatedStateVariable></argument>"
      }.mkString
      s"<action><name>$name</name><argumentList>$argsStr</argumentList></action>"
    }.mkString

    val stateVarsXml = allVars.map { v =>
      val sendEvents = if v == "LastChange" || v == "SinkProtocolInfo" || v == "SourceProtocolInfo" then "yes" else "no"
      val dataType =
        if v == "Volume" then "ui2"
        else if v == "Mute" then "boolean"
        else if v.endsWith("InstanceID") || v.endsWith("NumberOfTracks") || v.endsWith("CurrentTrack") then "ui4"
        else if v.endsWith("CounterPosition") || v.endsWith("ConnectionID") || v.endsWith("RcsID") || v.endsWith("AVTransportID") then "i4"
        else "string"
      val extra =
        if v == "A_ARG_TYPE_Channel" then "<allowedValueList><allowedValue>Master</allowedValue></allowedValueList>"
        else if v == "Volume" then "<allowedValueRange><minimum>0</minimum><maximum>100</maximum><step>1</step></allowedValueRange>"
        else ""
      s"""<stateVariable sendEvents="$sendEvents"><name>$v</name><dataType>$dataType</dataType>$extra</stateVariable>"""
    }.mkString

    s"""<?xml version="1.0" encoding="utf-8"?>""" +
      s"""<scpd xmlns="urn:schemas-upnp-org:service-1-0">""" +
      s"""<specVersion><major>1</major><minor>0</minor></specVersion>""" +
      s"""<actionList>$actionsXml</actionList>""" +
      s"""<serviceStateTable>$stateVarsXml</serviceStateTable>""" +
      s"""</scpd>"""

  def buildAvTransportLastChangeXml(transportState: String, durationSec: Double, currentUri: String): String =
    val dur = formatSecondsToHms(durationSec)
    val inner =
      s"""<Event xmlns="urn:schemas-upnp-org:metadata-1-0/AVT/">""" +
        s"""<InstanceID val="0">""" +
        s"""<TransportState val="$transportState"/>""" +
        s"""<TransportStatus val="OK"/>""" +
        s"""<CurrentTransportActions val="Play,Pause,Stop,Seek,Next,Previous"/>""" +
        s"""<CurrentTrackDuration val="$dur"/>""" +
        s"""<CurrentMediaDuration val="$dur"/>""" +
        s"""<AVTransportURI val="${xmlEscape(currentUri)}"/>""" +
        s"""</InstanceID>""" +
        s"""</Event>"""
    s"""<?xml version="1.0" encoding="utf-8"?>""" +
      s"""<e:propertyset xmlns:e="urn:schemas-upnp-org:event-1-0">""" +
      s"""<e:property><LastChange>${xmlEscape(inner)}</LastChange></e:property>""" +
      s"""</e:propertyset>"""

  def buildRenderingLastChangeXml(volume: Int, muted: Boolean): String =
    val inner =
      s"""<Event xmlns="urn:schemas-upnp-org:metadata-1-0/RCS/">""" +
        s"""<InstanceID val="0">""" +
        s"""<Volume channel="Master" val="$volume"/>""" +
        s"""<Mute channel="Master" val="${if muted then 1 else 0}"/>""" +
        s"""</InstanceID>""" +
        s"""</Event>"""
    s"""<?xml version="1.0" encoding="utf-8"?>""" +
      s"""<e:propertyset xmlns:e="urn:schemas-upnp-org:event-1-0">""" +
      s"""<e:property><LastChange>${xmlEscape(inner)}</LastChange></e:property>""" +
      s"""</e:propertyset>"""

  def ssdpTargetsForDevice(uuid: String): Vector[String] =
    Vector(
      "upnp:rootdevice",
      s"uuid:$uuid",
      "urn:schemas-upnp-org:device:MediaRenderer:1"
    ) ++ UpnpServices.map(serviceTypeUrn)

  def usnForTarget(uuid: String, target: String): String =
    if target == s"uuid:$uuid" then target else s"uuid:$uuid::$target"

  def matchSsdpSearchTargets(rawPacket: String, uuid: String): Vector[String] =
    if rawPacket == null || rawPacket.isEmpty then Vector.empty
    else
      val lines = rawPacket.split("\r?\n").map(_.trim)
      val isMSearch = lines.headOption.exists(l => l.toUpperCase(Locale.ROOT).matches("""^M-SEARCH\s+\*\s+HTTP/1\.1$"""))
      val hasDiscover = lines.exists { l =>
        val lower = l.toLowerCase(Locale.ROOT)
        lower.startsWith("man:") && lower.contains("ssdp:discover")
      }
      if !isMSearch || !hasDiscover then Vector.empty
      else
        val stOpt = lines.collectFirst {
          case l if l.toLowerCase(Locale.ROOT).startsWith("st:") => l.substring(3).trim
        }.filter(_.nonEmpty)
        stOpt match
          case None => Vector.empty
          case Some(st) =>
            val all = ssdpTargetsForDevice(uuid)
            if st.equalsIgnoreCase("ssdp:all") then all
            else all.filter(_.equalsIgnoreCase(st))

  private val IgnoredIfacesPattern =
    """(?i)^(lo|docker|veth|br-|virbr|cni|flannel|cali|cilium|lxc|kube|dummy|tun|tap|tailscale|wg|zt).*""".r

  def detectPrimaryLanIpv4(configured: String = ""): (String, Option[NetworkInterface]) =
    val explicit = Option(configured).map(_.trim).filter(_.nonEmpty)
    explicit match
      case Some(ip) =>
        val ifaceOpt = scala.util.Try(NetworkInterface.getByInetAddress(java.net.InetAddress.getByName(ip))).toOption.flatMap(Option(_))
        (ip, ifaceOpt)
      case None =>
        // 1. Ask kernel routing table which outbound local IPv4 & NIC carries default LAN/WAN traffic (zero packets sent).
        val routedOpt: Option[(String, Option[NetworkInterface])] = scala.util.Try {
          val probe = new java.net.DatagramSocket()
          try
            probe.connect(java.net.InetAddress.getByName("223.5.5.5"), 53)
            probe.getLocalAddress match
              case a: Inet4Address if !a.isLoopbackAddress && !a.isAnyLocalAddress =>
                val niOpt = Option(NetworkInterface.getByInetAddress(a))
                if niOpt.exists(ni => IgnoredIfacesPattern.findFirstIn(ni.getName).isEmpty) then
                  Some((a.getHostAddress, niOpt))
                else None
              case _ => None
          finally probe.close()
        }.toOption.flatten

        routedOpt.getOrElse {
          // 2. Fallback: scan up non-virtual interfaces, preferring physical NIC prefixes and subnet masks < /32.
          val interfaces = scala.util.Try(NetworkInterface.getNetworkInterfaces.asScala.toVector).getOrElse(Vector.empty)
          val candidates = interfaces
            .filter { ni =>
              scala.util.Try(ni.isUp && !ni.isLoopback && !ni.isPointToPoint).getOrElse(false) &&
              IgnoredIfacesPattern.findFirstIn(ni.getName).isEmpty
            }
            .flatMap { ni =>
              val name = ni.getName.toLowerCase(Locale.ROOT)
              val physRank = if name.startsWith("en") || name.startsWith("eth") || name.startsWith("wl") then 0 else 1
              ni.getInterfaceAddresses.asScala.collect {
                case ia if ia.getAddress.isInstanceOf[Inet4Address] && !ia.getAddress.isLoopbackAddress =>
                  val prefixRank = if ia.getNetworkPrefixLength > 0 && ia.getNetworkPrefixLength < 32 then 0 else 1
                  ((physRank, prefixRank, ni.getIndex), (ia.getAddress.getHostAddress, Some(ni)))
              }
            }
            .sortBy(_._1)
          candidates.headOption.map(_._2).getOrElse(("127.0.0.1", None))
        }

  def isSafeLanCallbackUrl(rawUrl: String): Boolean =
    scala.util.Try {
      val u = URI.create(rawUrl.trim)
      val schemeOk = "http".equalsIgnoreCase(u.getScheme)
      val h = Option(u.getHost).getOrElse("")
      val portOk = u.getPort == -1 || (u.getPort >= 1 && u.getPort <= 65535)
      val lanHost =
        h == "127.0.0.1" ||
          h.matches("""^10\.\d{1,3}\.\d{1,3}\.\d{1,3}$""") ||
          h.matches("""^192\.168\.\d{1,3}\.\d{1,3}$""") ||
          h.matches("""^172\.(1[6-9]|2\d|3[0-1])\.\d{1,3}\.\d{1,3}$""")
      schemeOk && portOk && lanHost
    }.getOrElse(false)

  def computeDeviceUuid(deviceName: String): String =
    val machineId =
      try
        val p = Path.of("/etc/machine-id")
        if Files.isReadable(p) then Files.readString(p, UTF_8).trim else "groot-htpc"
      catch case _: Throwable => "groot-htpc"
    val md5 = MessageDigest.getInstance("MD5").digest(s"groot-cast:$deviceName:$machineId".getBytes(UTF_8))
    val hex = md5.map(b => f"${b & 0xff}%02X").mkString
    s"${hex}ATV"

  // ==================== Bilibili NVA/1.0 Binary Framing ====================

  def encodeNvaServerEvent(currentVersion: Int, action: String, content: Json): (Array[Byte], Int) =
    val nextVer = currentVersion + 1
    val cmd = "Command".getBytes(UTF_8)
    val act = action.getBytes(UTF_8)
    val body = content.noSpaces.getBytes(UTF_8)
    val out = ByteBuffer.allocate(13 + cmd.length + act.length + body.length).order(ByteOrder.BIG_ENDIAN)
    out.put(224.toByte)
    out.put(3.toByte)
    out.putInt(nextVer)
    out.put(1.toByte)
    out.put(cmd.length.toByte)
    out.put(cmd)
    out.put(act.length.toByte)
    out.put(act)
    out.putInt(body.length)
    out.put(body)
    (out.array(), nextVer)

  def encodeNvaReply(version: Int, payload: Option[Json] = None): Array[Byte] =
    payload match
      case Some(json) =>
        val body = json.noSpaces.getBytes(UTF_8)
        val out = ByteBuffer.allocate(10 + body.length).order(ByteOrder.BIG_ENDIAN)
        out.put(192.toByte)
        out.put(1.toByte)
        out.putInt(version)
        out.putInt(body.length)
        out.put(body)
        out.array()
      case None =>
        val out = ByteBuffer.allocate(6).order(ByteOrder.BIG_ENDIAN)
        out.put(192.toByte)
        out.put(0.toByte)
        out.putInt(version)
        out.array()

  /** Consumes as many complete NVA binary frames as available, returning `(frames, remainingUnreadBytes)`. */
  def decodeNvaFrames(buffer: Array[Byte]): (Vector[NvaInboundFrame], Array[Byte]) =
    val frames = Vector.newBuilder[NvaInboundFrame]
    var pos = 0
    var needMore = false
    val total = buffer.length

    def readU32BE(offset: Int): Int =
      ByteBuffer.wrap(buffer, offset, 4).order(ByteOrder.BIG_ENDIAN).getInt()

    while !needMore && (total - pos) >= 6 do
      val isCmd = (buffer(pos) & 0xff) == 224
      val paramCount = buffer(pos + 1) & 0xff
      val frameVer = readU32BE(pos + 2)
      var off = pos + 6
      if paramCount == 0 then
        frames += NvaInboundFrame.Heartbeat(frameVer)
        pos = off
      else if !isCmd then
        if (total - pos) < 10 then needMore = true
        else
          val sz = readU32BE(pos + 6)
          if sz < 0 || sz > 1024 * 1024 then throw new IllegalArgumentException(s"Invalid NVA reply payload size: $sz")
          if (total - pos) < 10 + sz then needMore = true
          else pos = pos + 10 + sz
      else if (total - off) < 2 then
        needMore = true
      else
        off += 1 // skip param1 tag
        val cmdLen = buffer(off) & 0xff
        off += 1
        if (total - off) < cmdLen then needMore = true
        else
          off += cmdLen
          if paramCount == 1 then
            frames += NvaInboundFrame.Heartbeat(frameVer)
            pos = off
          else if (total - off) < 1 then
            needMore = true
          else
            val actLen = buffer(off) & 0xff
            off += 1
            if (total - off) < actLen then needMore = true
            else
              val action = new String(buffer, off, actLen, UTF_8)
              off += actLen
              if paramCount >= 3 then
                if (total - off) < 4 then needMore = true
                else
                  val bodyLen = readU32BE(off)
                  off += 4
                  if bodyLen < 0 || bodyLen > 1024 * 1024 then
                    throw new IllegalArgumentException(s"Invalid NVA command body size: $bodyLen")
                  if (total - off) < bodyLen then needMore = true
                  else
                    val bodyStr = new String(buffer, off, bodyLen, UTF_8)
                    off += bodyLen
                    val json = parse(bodyStr).getOrElse(Json.obj())
                    frames += NvaInboundFrame.Command(frameVer, action, json)
                    pos = off
              else
                frames += NvaInboundFrame.Command(frameVer, action, Json.obj())
                pos = off

    val remaining = if pos == 0 then buffer else java.util.Arrays.copyOfRange(buffer, pos, total)
    (frames.result(), remaining)

  def extractNvaUrlExt(rawUrl: String): (Option[String], Double) =
    scala.util.Try {
      val query = Option(URI.create(rawUrl.trim).getRawQuery).getOrElse("")
      val extRawOpt = query
        .split("&")
        .iterator
        .map(_.split("=", 2))
        .collectFirst { case Array("nva_ext", encoded) => URLDecoder.decode(encoded, UTF_8) }
      extRawOpt.flatMap(parse(_).toOption) match
        case Some(extJson) =>
          val content = extJson.hcursor.downField("content")
          val title = content.get[String]("title").toOption.map(_.trim).filter(_.nonEmpty)
          val seekTs = content.get[Double]("seekTs").toOption.filter(d => d.isFinite && d > 0.0).getOrElse(0.0)
          (title, seekTs)
        case None => (None, 0.0)
    }.getOrElse((None, 0.0))
