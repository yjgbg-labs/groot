package groot.kube

import io.circe.{Json, parser as circeParser}
import java.io.ByteArrayInputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.security.{KeyFactory, KeyStore, PrivateKey, SecureRandom}
import java.security.cert.{Certificate, CertificateFactory, X509Certificate}
import java.security.spec.PKCS8EncodedKeySpec
import java.util.Base64
import javax.net.ssl.{KeyManagerFactory, SSLContext, TrustManager, TrustManagerFactory, X509TrustManager}
import scala.collection.mutable

final case class ParsedCluster(
    name: String,
    server: String,
    certificateAuthorityData: Option[String] = None,
    certificateAuthority: Option[String] = None,
    insecureSkipTlsVerify: Boolean = false,
    baseDir: Option[Path] = None
)

final case class ParsedContext(
    name: String,
    cluster: String,
    user: String,
    namespace: Option[String] = None
)

final case class ParsedUser(
    name: String,
    clientCertificateData: Option[String] = None,
    clientCertificate: Option[String] = None,
    clientKeyData: Option[String] = None,
    clientKey: Option[String] = None,
    token: Option[String] = None,
    username: Option[String] = None,
    password: Option[String] = None,
    baseDir: Option[Path] = None
)

final case class ParsedKubeconfig(
    clusters: Map[String, ParsedCluster],
    contexts: Vector[ParsedContext],
    users: Map[String, ParsedUser],
    currentContext: Option[String],
    rawYaml: String,
    sourcePath: Option[Path] = None
):
  def contextSummaries: Vector[KubeContextSummary] =
    contexts.map { ctx =>
      KubeContextSummary(
        name = ctx.name,
        cluster = ctx.cluster,
        user = ctx.user,
        namespace = ctx.namespace,
        server = clusters.get(ctx.cluster).map(_.server),
        current = currentContext.contains(ctx.name)
      )
    }

  def resolve(requestedContext: Option[String], defaultContext: String): ResolvedKubeContext =
    val targetName =
      requestedContext.map(_.trim).filter(_.nonEmpty)
        .orElse(Option(defaultContext).map(_.trim).filter(_.nonEmpty))
        .orElse(currentContext.map(_.trim).filter(_.nonEmpty))
        .orElse(contexts.headOption.map(_.name))
        .getOrElse(throw KubeFailure("invalid_kube", "No kubeconfig context available"))

    val ctx = contexts.find(_.name == targetName).getOrElse(
      throw KubeFailure("kube_not_found", s"Kubeconfig context '$targetName' not found")
    )
    val cluster = clusters.getOrElse(
      ctx.cluster,
      throw KubeFailure("invalid_kube", s"Cluster '${ctx.cluster}' referenced by context '$targetName' not found")
    )
    val user = users.getOrElse(ctx.user, ParsedUser(ctx.user))
    ResolvedKubeContext(
      name = ctx.name,
      cluster = cluster,
      user = user,
      defaultNamespace = ctx.namespace,
      rawYaml = rawYaml,
      sourcePath = sourcePath
    )

final case class ResolvedKubeContext(
    name: String,
    cluster: ParsedCluster,
    user: ParsedUser,
    defaultNamespace: Option[String],
    rawYaml: String,
    sourcePath: Option[Path]
):
  def cacheKey: String =
    s"$name|${cluster.server}|${cluster.insecureSkipTlsVerify}|${cluster.certificateAuthorityData.getOrElse("")}|" +
      s"${cluster.certificateAuthority.getOrElse("")}|${user.clientCertificateData.getOrElse("")}|" +
      s"${user.clientCertificate.getOrElse("")}|${user.clientKeyData.getOrElse("")}|${user.clientKey.getOrElse("")}"

object KubeConfigParser:
  def parse(content: String, baseDir: Option[Path] = None, sourcePath: Option[Path] = None): ParsedKubeconfig =
    val trimmed = Option(content).getOrElse("").trim
    if trimmed.isEmpty then
      throw KubeFailure("invalid_kube", "Kubeconfig content is empty")
    if trimmed.startsWith("{") then
      parseJsonKubeconfig(trimmed, baseDir, sourcePath)
    else
      parseYamlKubeconfig(trimmed, baseDir, sourcePath)

  def merge(configs: Vector[ParsedKubeconfig]): ParsedKubeconfig =
    if configs.isEmpty then
      throw KubeFailure("invalid_kube", "No kubeconfig files found")
    if configs.size == 1 then configs.head
    else
      val clusters = mutable.LinkedHashMap.empty[String, ParsedCluster]
      val contexts = mutable.LinkedHashMap.empty[String, ParsedContext]
      val users = mutable.LinkedHashMap.empty[String, ParsedUser]
      var current: Option[String] = None
      configs.foreach { cfg =>
        if current.isEmpty then current = cfg.currentContext
        cfg.clusters.foreach { case (k, v) => if !clusters.contains(k) then clusters.put(k, v) }
        cfg.contexts.foreach { c => if !contexts.contains(c.name) then contexts.put(c.name, c) }
        cfg.users.foreach { case (k, v) => if !users.contains(k) then users.put(k, v) }
      }
      ParsedKubeconfig(
        clusters = clusters.toMap,
        contexts = contexts.values.toVector,
        users = users.toMap,
        currentContext = current,
        rawYaml = configs.head.rawYaml,
        sourcePath = None
      )

  private def parseJsonKubeconfig(raw: String, baseDir: Option[Path], sourcePath: Option[Path]): ParsedKubeconfig =
    val doc = circeParser.parse(raw).fold(
      err => throw KubeFailure("invalid_kube", s"Invalid JSON kubeconfig: ${err.message}"),
      identity
    )
    val c = doc.hcursor
    val current = c.get[String]("current-context").toOption.map(_.trim).filter(_.nonEmpty)

    val clusters = c.downField("clusters").as[Vector[Json]].getOrElse(Vector.empty).flatMap { item =>
      val ic = item.hcursor
      val name = ic.get[String]("name").toOption.map(_.trim).filter(_.nonEmpty)
      val cc = ic.downField("cluster")
      val server = cc.get[String]("server").toOption.map(_.trim).filter(_.nonEmpty)
      for n <- name; s <- server yield n -> ParsedCluster(
        name = n,
        server = s,
        certificateAuthorityData = cc.get[String]("certificate-authority-data").toOption.filter(_.nonEmpty),
        certificateAuthority = cc.get[String]("certificate-authority").toOption.filter(_.nonEmpty),
        insecureSkipTlsVerify = cc.get[Boolean]("insecure-skip-tls-verify").getOrElse(false),
        baseDir = baseDir
      )
    }.toMap

    val contexts = c.downField("contexts").as[Vector[Json]].getOrElse(Vector.empty).flatMap { item =>
      val ic = item.hcursor
      val name = ic.get[String]("name").toOption.map(_.trim).filter(_.nonEmpty)
      val cc = ic.downField("context")
      val cluster = cc.get[String]("cluster").toOption.map(_.trim).filter(_.nonEmpty)
      val user = cc.get[String]("user").toOption.map(_.trim).getOrElse("")
      val ns = cc.get[String]("namespace").toOption.map(_.trim).filter(_.nonEmpty)
      for n <- name; cl <- cluster yield ParsedContext(n, cl, user, ns)
    }

    val users = c.downField("users").as[Vector[Json]].getOrElse(Vector.empty).flatMap { item =>
      val ic = item.hcursor
      val name = ic.get[String]("name").toOption.map(_.trim).filter(_.nonEmpty)
      val uc = ic.downField("user")
      name.map { n =>
        n -> ParsedUser(
          name = n,
          clientCertificateData = uc.get[String]("client-certificate-data").toOption.filter(_.nonEmpty),
          clientCertificate = uc.get[String]("client-certificate").toOption.filter(_.nonEmpty),
          clientKeyData = uc.get[String]("client-key-data").toOption.filter(_.nonEmpty),
          clientKey = uc.get[String]("client-key").toOption.filter(_.nonEmpty),
          token = uc.get[String]("token").toOption.filter(_.nonEmpty),
          username = uc.get[String]("username").toOption.filter(_.nonEmpty),
          password = uc.get[String]("password").toOption.filter(_.nonEmpty),
          baseDir = baseDir
        )
      }
    }.toMap

    ParsedKubeconfig(clusters, contexts, users, current, raw, sourcePath)

  /** Lightweight, dependency-free YAML parser tailored for Kubernetes kubeconfig files. */
  private def parseYamlKubeconfig(raw: String, baseDir: Option[Path], sourcePath: Option[Path]): ParsedKubeconfig =
    val lines = raw.linesIterator.toVector
    var currentContext: Option[String] = None
    var section = ""

    val clusterEntries = mutable.ArrayBuffer.empty[mutable.Map[String, String]]
    val contextEntries = mutable.ArrayBuffer.empty[mutable.Map[String, String]]
    val userEntries = mutable.ArrayBuffer.empty[mutable.Map[String, String]]

    var activeMap: Option[mutable.Map[String, String]] = None
    var i = 0
    while i < lines.length do
      val rawLine = lines(i)
      val strippedComment = stripComment(rawLine)
      val trimmed = strippedComment.trim
      if trimmed.nonEmpty && trimmed != "---" then
        val indent = countIndent(rawLine)
        if indent == 0 && !trimmed.startsWith("-") then
          activeMap = None
          splitKeyValue(trimmed) match
            case Some(("current-context", v)) =>
              section = ""
              val cleaned = unquote(v)
              if cleaned.nonEmpty then currentContext = Some(cleaned)
            case Some((k @ ("clusters" | "contexts" | "users"), v)) =>
              section = if v == "[]" then "" else k
            case Some((k, _)) =>
              section = k
            case None =>
              section = ""
        else if section == "clusters" || section == "contexts" || section == "users" then
          val isListItem = trimmed.startsWith("- ") || trimmed == "-"
          if isListItem then
            val entry = mutable.Map.empty[String, String]
            section match
              case "clusters" => clusterEntries += entry
              case "contexts" => contextEntries += entry
              case "users"    => userEntries += entry
              case _          => ()
            activeMap = Some(entry)
            val rest = trimmed.drop(1).trim
            if rest.nonEmpty then
              splitKeyValue(rest).foreach { case (k, v) =>
                if v.nonEmpty && v != "{}" then entry.put(k, unquote(v))
              }
          else
            activeMap.foreach { entry =>
              splitKeyValue(trimmed).foreach { case (k, v) =>
                if v == "|" || v == "|-" || v == ">" || v == ">-" then
                  val blockIndent = indent
                  val sb = new StringBuilder
                  var j = i + 1
                  while j < lines.length && (lines(j).trim.isEmpty || countIndent(lines(j)) > blockIndent) do
                    if sb.nonEmpty then sb.append('\n')
                    sb.append(lines(j).trim)
                    j += 1
                  entry.put(k, sb.toString())
                  i = j - 1
                else if v.nonEmpty && v != "{}" && v != "[]" then
                  entry.put(k, unquote(v))
              }
            }
      i += 1

    val clusters = clusterEntries.flatMap { m =>
      for
        name <- m.get("name").map(_.trim).filter(_.nonEmpty)
        server <- m.get("server").map(_.trim).filter(_.nonEmpty)
      yield name -> ParsedCluster(
        name = name,
        server = server,
        certificateAuthorityData = m.get("certificate-authority-data").filter(_.nonEmpty),
        certificateAuthority = m.get("certificate-authority").filter(_.nonEmpty),
        insecureSkipTlsVerify = m.get("insecure-skip-tls-verify").exists(_.equalsIgnoreCase("true")),
        baseDir = baseDir
      )
    }.toMap

    val contexts = contextEntries.flatMap { m =>
      for
        name <- m.get("name").map(_.trim).filter(_.nonEmpty)
        cluster <- m.get("cluster").map(_.trim).filter(_.nonEmpty)
      yield ParsedContext(
        name = name,
        cluster = cluster,
        user = m.get("user").map(_.trim).getOrElse(""),
        namespace = m.get("namespace").map(_.trim).filter(_.nonEmpty)
      )
    }.toVector

    val users = userEntries.flatMap { m =>
      m.get("name").map(_.trim).filter(_.nonEmpty).map { name =>
        name -> ParsedUser(
          name = name,
          clientCertificateData = m.get("client-certificate-data").filter(_.nonEmpty),
          clientCertificate = m.get("client-certificate").filter(_.nonEmpty),
          clientKeyData = m.get("client-key-data").filter(_.nonEmpty),
          clientKey = m.get("client-key").filter(_.nonEmpty),
          token = m.get("token").filter(_.nonEmpty),
          username = m.get("username").filter(_.nonEmpty),
          password = m.get("password").filter(_.nonEmpty),
          baseDir = baseDir
        )
      }
    }.toMap

    ParsedKubeconfig(clusters, contexts, users, currentContext, raw, sourcePath)

  private def countIndent(line: String): Int =
    var idx = 0
    while idx < line.length && line.charAt(idx) == ' ' do idx += 1
    idx

  private def stripComment(line: String): String =
    var inSingle = false
    var inDouble = false
    var i = 0
    while i < line.length do
      val ch = line.charAt(i)
      if ch == '\'' && !inDouble then inSingle = !inSingle
      else if ch == '"' && !inSingle then inDouble = !inDouble
      else if ch == '#' && !inSingle && !inDouble && (i == 0 || line.charAt(i - 1).isWhitespace) then
        return line.substring(0, i)
      i += 1
    line

  private def splitKeyValue(text: String): Option[(String, String)] =
    val idx = text.indexOf(':')
    if idx <= 0 then None
    else
      val key = text.substring(0, idx).trim
      val value = text.substring(idx + 1).trim
      if key.isEmpty then None else Some((unquote(key), value))

  private def unquote(v: String): String =
    val t = v.trim
    if t.length >= 2 && ((t.startsWith("\"") && t.endsWith("\"")) || (t.startsWith("'") && t.endsWith("'"))) then
      t.substring(1, t.length - 1)
    else t

  def buildSslContext(resolved: ResolvedKubeContext): SSLContext =
    val trustManagers: Array[TrustManager] =
      if resolved.cluster.insecureSkipTlsVerify then
        Array(new X509TrustManager:
          override def checkClientTrusted(chain: Array[X509Certificate], authType: String): Unit = ()
          override def checkServerTrusted(chain: Array[X509Certificate], authType: String): Unit = ()
          override def getAcceptedIssuers: Array[X509Certificate] = Array.empty
        )
      else
        loadPemBytes(resolved.cluster.certificateAuthorityData, resolved.cluster.certificateAuthority, resolved.cluster.baseDir) match
          case Some(caPem) =>
            val cf = CertificateFactory.getInstance("X.509")
            val certs = cf.generateCertificates(new ByteArrayInputStream(caPem))
            val ts = KeyStore.getInstance(KeyStore.getDefaultType)
            ts.load(null, null)
            var idx = 0
            val it = certs.iterator()
            while it.hasNext do
              ts.setCertificateEntry(s"ca-$idx", it.next())
              idx += 1
            val tmf = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
            tmf.init(ts)
            tmf.getTrustManagers
          case None => null

    val keyManagers =
      for
        certPem <- loadPemBytes(resolved.user.clientCertificateData, resolved.user.clientCertificate, resolved.user.baseDir)
        keyPem <- loadPemBytes(resolved.user.clientKeyData, resolved.user.clientKey, resolved.user.baseDir)
      yield
        val cf = CertificateFactory.getInstance("X.509")
        val certCollection = cf.generateCertificates(new ByteArrayInputStream(certPem))
        val chain = certCollection.toArray(new Array[Certificate](certCollection.size()))
        val privateKey = parsePrivateKey(keyPem)
        val ks = KeyStore.getInstance(KeyStore.getDefaultType)
        ks.load(null, null)
        val pwd = Array.emptyCharArray
        ks.setKeyEntry("client", privateKey, pwd, chain)
        val kmf = KeyManagerFactory.getInstance(KeyManagerFactory.getDefaultAlgorithm)
        kmf.init(ks, pwd)
        kmf.getKeyManagers

    val ssl = SSLContext.getInstance("TLS")
    ssl.init(keyManagers.orNull, trustManagers, new SecureRandom())
    ssl

  private def loadPemBytes(base64Data: Option[String], filePath: Option[String], baseDir: Option[Path]): Option[Array[Byte]] =
    base64Data.map(_.replaceAll("\\s+", "")).filter(_.nonEmpty).map { b64 =>
      try Base64.getDecoder.decode(b64)
      catch case e: IllegalArgumentException =>
        throw KubeFailure("invalid_kube", s"Invalid base64 certificate/key data in kubeconfig: ${e.getMessage}")
    }.orElse {
      filePath.map(_.trim).filter(_.nonEmpty).map { rawPath =>
        val p = resolvePath(rawPath, baseDir)
        if !Files.isRegularFile(p) then
          throw KubeFailure("invalid_kube", s"Kubeconfig credential file not found: $p")
        Files.readAllBytes(p)
      }
    }

  private def resolvePath(raw: String, baseDir: Option[Path]): Path =
    val expanded =
      if raw.startsWith("~/") then Path.of(sys.props("user.home")).resolve(raw.drop(2))
      else Path.of(raw)
    if expanded.isAbsolute then expanded.normalize()
    else baseDir.map(_.resolve(expanded).normalize()).getOrElse(expanded.toAbsolutePath.normalize())

  private[kube] def parsePrivateKey(pemBytes: Array[Byte]): PrivateKey =
    val pem = new String(pemBytes, UTF_8)
    if pem.contains("-----BEGIN RSA PRIVATE KEY-----") then
      val pkcs1 = decodePemBlock(pem, "RSA PRIVATE KEY")
      val pkcs8 = wrapPkcs1RsaInPkcs8(pkcs1)
      KeyFactory.getInstance("RSA").generatePrivate(new PKCS8EncodedKeySpec(pkcs8))
    else if pem.contains("-----BEGIN PRIVATE KEY-----") then
      val pkcs8 = decodePemBlock(pem, "PRIVATE KEY")
      val spec = new PKCS8EncodedKeySpec(pkcs8)
      val algos = Vector("RSA", "EC", "Ed25519")
      algos.iterator.flatMap { alg =>
        try Some(KeyFactory.getInstance(alg).generatePrivate(spec))
        catch case _: Throwable => None
      }.nextOption().getOrElse(
        throw KubeFailure("invalid_kube", "Unsupported PKCS#8 private key algorithm in kubeconfig")
      )
    else
      throw KubeFailure("invalid_kube", "Unsupported private key PEM format in kubeconfig (expected PKCS#8 or PKCS#1 RSA)")

  private def decodePemBlock(pem: String, label: String): Array[Byte] =
    val begin = s"-----BEGIN $label-----"
    val end = s"-----END $label-----"
    val start = pem.indexOf(begin)
    val stop = pem.indexOf(end)
    if start < 0 || stop <= start then
      throw KubeFailure("invalid_kube", s"Malformed PEM block for $label")
    val body = pem.substring(start + begin.length, stop).replaceAll("\\s+", "")
    Base64.getDecoder.decode(body)

  /** Wrap PKCS#1 RSAPrivateKey DER bytes in a PKCS#8 PrivateKeyInfo ASN.1 envelope. */
  private def wrapPkcs1RsaInPkcs8(pkcs1: Array[Byte]): Array[Byte] =
    val version = Array[Byte](0x02, 0x01, 0x00) // INTEGER 0
    // SEQUENCE { OID 1.2.840.113549.1.1.1 (rsaEncryption), NULL }
    val algId = Array[Byte](
      0x30, 0x0d,
      0x06, 0x09, 0x2a, 0x86.toByte, 0x48, 0x86.toByte, 0xf7.toByte, 0x0d, 0x01, 0x01, 0x01,
      0x05, 0x00
    )
    val octetString = derTag(0x04, pkcs1)
    derTag(0x30, version ++ algId ++ octetString)

  private def derTag(tag: Byte, content: Array[Byte]): Array[Byte] =
    val len = content.length
    val lenBytes =
      if len < 128 then Array(len.toByte)
      else if len < 256 then Array(0x81.toByte, len.toByte)
      else if len < 65536 then Array(0x82.toByte, (len >> 8).toByte, (len & 0xff).toByte)
      else Array(0x83.toByte, (len >> 16).toByte, ((len >> 8) & 0xff).toByte, (len & 0xff).toByte)
    Array(tag) ++ lenBytes ++ content
