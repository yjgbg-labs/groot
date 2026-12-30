package groot.qishui

import io.circe.Json
import io.circe.parser.parse as parseJson
import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{KeyFactory, KeyPairGenerator, PrivateKey, SecureRandom, Signature}
import java.security.cert.{CertificateFactory, X509Certificate}
import java.security.spec.{ECGenParameterSpec, PKCS8EncodedKeySpec}
import java.util.{Base64, Locale}
import javax.imageio.ImageIO

private[qishui] object QishuiCrypto:
  private val rng = new SecureRandom()

  val CarUserAgent = "LunaOpenSDK/1.0.10"
  val CarClientKey = "aw4bbxfujo741d09"
  val CarPackageName = "com.luna.music.car"
  val CarAppIdentity = "82a0737a3f8d93d9958c8a7938bbc365" // md5("com.luna.music.car")
  val CarSignature = "cf9024ea72d9c71813238b13ea107a3d"
  val PlatformPrefix = "/api/luna/v1/platform"
  val QrScope =
    "user_info,luna.openapi.platform.interaction,luna.openapi.platform.me_tab,luna.commerce.openapi_platform.vip_info"

  final case class GuardPair(
      privateKeyPem: String,
      publicKeySpki: Array[Byte],
      csrBase64: String
  )

  final case class ServerGuardData(
      ticket: String,
      guardTsSign: String,
      guardCert: String,
      certNotAfterEpochMs: Option[Long]
  )

  def randomDeviceId(): String =
    val sb = new StringBuilder(19)
    sb.append('7')
    var i = 0
    while i < 18 do
      sb.append(('0' + rng.nextInt(10)).toChar)
      i += 1
    sb.toString

  def isValidDeviceId(value: String): Boolean =
    value != null && value.length == 19 && value.forall(_.isDigit)

  def randomNonce(): Int =
    rng.nextInt(65535) + 1

  def randomHex(bytesLen: Int): String =
    val buf = new Array[Byte](bytesLen)
    rng.nextBytes(buf)
    buf.map(b => f"${b & 0xff}%02x").mkString

  def randomUrlSafeToken(bytesLen: Int = 24): String =
    val buf = new Array[Byte](bytesLen)
    rng.nextBytes(buf)
    Base64.getUrlEncoder.withoutPadding().encodeToString(buf)

  // --- ECDSA P-256 & PKCS#10 CSR for bd-ticket-guard ---

  def createGuard(): GuardPair =
    val kpg = KeyPairGenerator.getInstance("EC")
    kpg.initialize(new ECGenParameterSpec("secp256r1"), rng)
    val kp = kpg.generateKeyPair()
    val spki = kp.getPublic.getEncoded
    val privPem = toPem("PRIVATE KEY", kp.getPrivate.getEncoded)

    val subject = der(
      0x30,
      subjectAttribute(3, "bd-ticket-guard"),
      subjectAttribute(11, ""),
      subjectAttribute(10, "")
    )
    val certReqInfo = der(
      0x30,
      der(0x02, Array[Byte](0x00)),
      subject,
      spki,
      Array[Byte](0xa0.toByte, 0x00)
    )
    val sig = Signature.getInstance("SHA256withECDSA")
    sig.initSign(kp.getPrivate, rng)
    sig.update(certReqInfo)
    val sigDer = sig.sign()

    // OID 1.2.840.10045.4.3.2 (ecdsa-with-SHA256)
    val ecdsaSha256Oid = der(0x06, Array[Byte](0x2a, 0x86.toByte, 0x48, 0xce.toByte, 0x3d, 0x04, 0x03, 0x02))
    val algId = der(0x30, ecdsaSha256Oid)
    val sigBitString = der(0x03, Array[Byte](0x00) ++ sigDer)
    val csrDer = der(0x30, certReqInfo, algId, sigBitString)
    val csrPem = toPem("CERTIFICATE REQUEST", csrDer)
    val csrB64 = Base64.getEncoder.encodeToString(csrPem.getBytes(UTF_8))
    GuardPair(privPem, spki, csrB64)

  def parsePrivateKeyPem(pem: String): PrivateKey =
    val base64Body = pem
      .linesIterator
      .map(_.trim)
      .filter(ln => ln.nonEmpty && !ln.startsWith("-----"))
      .mkString
    val pkcs8Bytes = Base64.getDecoder.decode(base64Body)
    KeyFactory.getInstance("EC").generatePrivate(new PKCS8EncodedKeySpec(pkcs8Bytes))

  def signTextDerBase64(privateKeyPem: String, text: String): String =
    val priv = parsePrivateKeyPem(privateKeyPem)
    val sig = Signature.getInstance("SHA256withECDSA")
    sig.initSign(priv, rng)
    sig.update(text.getBytes(UTF_8))
    Base64.getEncoder.encodeToString(sig.sign())

  def guardHeaders(
      cred: StoredQishuiCredentials,
      subpath: String,
      timestampEpochSec: Long = System.currentTimeMillis() / 1000L
  ): Map[String, String] =
    val fullPath =
      if subpath.startsWith("/api/") then subpath
      else if subpath.startsWith("/") then s"$PlatformPrefix$subpath"
      else s"$PlatformPrefix/$subpath"
    val content = s"ticket=${cred.ticket}&path=$fullPath&timestamp=$timestampEpochSec"
    val reqSign = signTextDerBase64(cred.guardKeyPem, content)
    val clientDataJson = Json.obj(
      "ts_sign" -> Json.fromString(cred.guardTsSign),
      "req_content" -> Json.fromString("ticket,path,timestamp"),
      "req_sign" -> Json.fromString(reqSign),
      "timestamp" -> Json.fromLong(timestampEpochSec)
    ).noSpaces
    Map(
      "access-token" -> cred.ticket,
      "bd-ticket-guard-version" -> "1",
      "bd-ticket-guard-client-cert" -> cred.guardCert,
      "bd-ticket-guard-client-data" -> Base64.getEncoder.encodeToString(clientDataJson.getBytes(UTF_8))
    )

  def readServerGuard(
      rawHeader: Option[String],
      fallbackCert: Option[String] = None,
      expectedSpki: Option[Array[Byte]] = None
  ): Either[String, ServerGuardData] =
    rawHeader.map(_.trim).filter(_.nonEmpty) match
      case None => Left("Missing bd-ticket-guard-server-data response header")
      case Some(hdr) if hdr.length > 65536 => Left("bd-ticket-guard-server-data header exceeds 64 KiB")
      case Some(hdr) =>
        val decodedEither: Either[String, String] =
          if hdr.startsWith("{") then Right(hdr)
          else
            try Right(new String(decodeBase64Flex(hdr), UTF_8))
            catch case e: Throwable => Left(s"Invalid Base64 in bd-ticket-guard-server-data: ${e.getMessage}")
        decodedEither.flatMap { jsonStr =>
          parseJson(jsonStr) match
            case Left(err) => Left(s"Invalid JSON in bd-ticket-guard-server-data: ${err.message}")
            case Right(json) =>
              val c = json.hcursor
              val ticketOpt = c.get[String]("ticket").toOption.map(_.trim).filter(s => s.nonEmpty && s.length <= 16384)
              val tsSignOpt = c.get[String]("ts_sign").toOption.map(_.trim).filter(s => s.nonEmpty && s.length <= 16384)
              val certOpt = c
                .get[String]("client_cert")
                .toOption
                .map(_.trim)
                .filter(s => s.nonEmpty && s.length <= 16384)
                .orElse(fallbackCert.map(_.trim).filter(_.nonEmpty))
              (ticketOpt, tsSignOpt, certOpt) match
                case (Some(ticket), Some(tsSign), Some(rawCert)) =>
                  val normalizedCert =
                    if rawCert.contains("-----BEGIN") then
                      Base64.getEncoder.encodeToString(rawCert.getBytes(UTF_8))
                    else rawCert.replaceAll("\\s+", "")
                  validateClientCert(normalizedCert, expectedSpki).map { notAfterOpt =>
                    ServerGuardData(
                      ticket = ticket,
                      guardTsSign = tsSign,
                      guardCert = normalizedCert,
                      certNotAfterEpochMs = notAfterOpt
                    )
                  }
                case _ =>
                  Left("Incomplete ticket/ts_sign/client_cert in bd-ticket-guard-server-data")
        }

  private def decodeBase64Flex(raw: String): Array[Byte] =
    val std = raw.trim.replace('-', '+').replace('_', '/').replaceAll("\\s+", "")
    val rem = std.length % 4
    val padded = if rem == 0 then std else std + ("=" * (4 - rem))
    Base64.getMimeDecoder.decode(padded)

  private def validateClientCert(
      certBase64: String,
      expectedSpki: Option[Array[Byte]]
  ): Either[String, Option[Long]] =
    try
      val certBytes = decodeBase64Flex(certBase64)
      val cf = CertificateFactory.getInstance("X.509")
      val cert = cf.generateCertificate(new ByteArrayInputStream(certBytes)).asInstanceOf[X509Certificate]
      expectedSpki match
        case Some(spki) if !java.util.Arrays.equals(cert.getPublicKey.getEncoded, spki) =>
          Left("Server client_cert public key does not match local ECDSA P-256 key")
        case _ =>
          Right(Option(cert.getNotAfter).map(_.getTime))
    catch
      case e: Throwable =>
        if expectedSpki.isDefined then Left(s"Invalid X.509 client_cert: ${e.getMessage}")
        else Right(None)

  def normalizeExpiryEpochMs(rawValue: Option[Long], nowMs: Long = System.currentTimeMillis()): Long =
    val v = rawValue.getOrElse(0L)
    if v > 1_000_000_000_000L then v
    else if v > 1_000_000_000L then v * 1000L
    else if v > 0L then nowMs + v * 1000L
    else nowMs + 6L * 3600L * 1000L

  // --- Spade (PlayAuth) -> 32-char lowercase hex AES-128 CENC key ---

  def decodeSpadeKey(spadeA: String): Option[String] =
    val trimmed = Option(spadeA).map(_.trim).getOrElse("")
    if trimmed.isEmpty then None
    else
      try
        val bytes = Base64.getDecoder.decode(trimmed)
        if bytes.length < 4 then None
        else
          val padLen = ((bytes(0) & 0xff) ^ (bytes(1) & 0xff) ^ (bytes(2) & 0xff)) - 48
          if padLen < 0 || bytes.length < padLen + 2 then None
          else
            val inner = java.util.Arrays.copyOfRange(bytes, 1, bytes.length - padLen)
            if inner.isEmpty then None
            else
              val buff = new Array[Byte](inner.length + 2)
              buff(0) = 0xfa.toByte
              buff(1) = 0x55.toByte
              System.arraycopy(inner, 0, buff, 2, inner.length)
              val out = new Array[Byte](inner.length)
              var i = 0
              while i < inner.length do
                var v = ((inner(i) & 0xff) ^ (buff(i) & 0xff)) - Integer.bitCount(i) - 21
                while v < 0 do v += 255
                out(i) = (v & 0xff).toByte
                i += 1
              val skip = decodeBase36(out(0) & 0xff)
              val endIdx = 1 + (bytes.length - padLen - 2) - skip
              if skip == 0xff || endIdx <= 1 || endIdx > out.length then None
              else
                val hex = new String(out, 1, endIdx - 1, UTF_8).trim.toLowerCase(Locale.ROOT)
                Option.when(hex.length == 32 && hex.forall(isHexChar))(hex)
      catch case _: Throwable => None

  private def decodeBase36(codePoint: Int): Int =
    if codePoint >= 48 && codePoint <= 57 then codePoint - 48
    else if codePoint >= 97 && codePoint <= 122 then codePoint - 97 + 10
    else 0xff

  private def isHexChar(c: Char): Boolean =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

  // --- Terminal QR Code Renderer (Base64 PNG -> UTF-8 half-block art) ---

  def renderQrBase64PngToUtf8(rawBase64OrDataUrl: String): Option[String] =
    val clean = Option(rawBase64OrDataUrl)
      .map(_.trim.stripPrefix("data:image/png;base64,").replaceAll("\\s+", ""))
      .getOrElse("")
    if clean.isEmpty then None
    else
      try renderQrPngToUtf8(Base64.getDecoder.decode(clean))
      catch case _: Throwable => None

  def renderQrPngToUtf8(pngBytes: Array[Byte]): Option[String] =
    try
      val img = ImageIO.read(new ByteArrayInputStream(pngBytes))
      if img == null then None
      else
        val w = img.getWidth
        val h = img.getHeight
        def isDark(x: Int, y: Int): Boolean =
          val argb = img.getRGB(x, y)
          val alpha = (argb >>> 24) & 0xff
          if alpha < 128 then false
          else
            val r = (argb >>> 16) & 0xff
            val g = (argb >>> 8) & 0xff
            val b = argb & 0xff
            (r * 299 + g * 587 + b * 114) / 1000 < 128

        var minX = w
        var minY = h
        var maxX = -1
        var maxY = -1
        var y = 0
        while y < h do
          var x = 0
          while x < w do
            if isDark(x, y) then
              if x < minX then minX = x
              if y < minY then minY = y
              if x > maxX then maxX = x
              if y > maxY then maxY = y
            x += 1
          y += 1

        if maxX <= minX || maxY <= minY then None
        else
          val spanX = maxX - minX + 1
          val spanY = maxY - minY + 1
          var bestRun = 0
          var dy = 0
          while dy < math.min(6, spanY) do
            var r = 0
            var scanX = minX
            while scanX <= maxX && isDark(scanX, minY + dy) do
              r += 1
              scanX += 1
            if r > bestRun then bestRun = r
            dy += 1
          val estMod = if bestRun >= 7 then bestRun.toDouble / 7.0 else math.max(1.0, spanX / 33.0)
          val rawDim = ((spanX / estMod) + (spanY / estMod)) / 2.0
          // Every valid QR code version V in 1..40 has exact dimension 17 + 4*V
          val version = math.round((rawDim - 17.0) / 4.0).toInt.max(1).min(40)
          val dim = 17 + 4 * version
          if dim < 21 || dim > 177 then None
          else
            val modW = spanX.toDouble / dim
            val modH = spanY.toDouble / dim
            val pad = 3
            val total = dim + pad * 2
            def cellDark(r: Int, c: Int): Boolean =
              val qrR = r - pad
              val qrC = c - pad
              if qrR < 0 || qrR >= dim || qrC < 0 || qrC >= dim then false
              else
                val px = (minX + (qrC + 0.5) * modW).toInt.min(w - 1).max(0)
                val py = (minY + (qrR + 0.5) * modH).toInt.min(h - 1).max(0)
                isDark(px, py)

            val ansiBlackOnWhite = "\u001b[38;2;0;0;0;48;2;255;255;255m"
            val ansiReset = "\u001b[0m"
            val sb = new StringBuilder
            var r = 0
            while r < total do
              sb.append(ansiBlackOnWhite)
              var c = 0
              while c < total do
                val top = cellDark(r, c)
                val bot = if r + 1 < total then cellDark(r + 1, c) else false
                val ch = (top, bot) match
                  case (true, true)   => '█'
                  case (true, false)  => '▀'
                  case (false, true)  => '▄'
                  case (false, false) => ' '
                sb.append(ch)
                c += 1
              sb.append(ansiReset)
              if r + 2 < total then sb.append('\n')
              r += 2
            Some(sb.toString)
    catch case _: Throwable => None

  // --- Minimal ASN.1 DER & PEM helpers ---

  private def subjectAttribute(attrId: Int, value: String): Array[Byte] =
    val oid = der(0x06, Array[Byte](0x55, 0x04, attrId.toByte))
    val utf8 = der(0x0c, value.getBytes(UTF_8))
    der(0x31, der(0x30, oid, utf8))

  private def der(tag: Int, parts: Array[Byte]*): Array[Byte] =
    val totalLen = parts.foldLeft(0)(_ + _.length)
    val out = new ByteArrayOutputStream(totalLen + 6)
    out.write(tag & 0xff)
    if totalLen < 128 then out.write(totalLen)
    else if totalLen < 256 then
      out.write(0x81)
      out.write(totalLen)
    else
      out.write(0x82)
      out.write((totalLen >>> 8) & 0xff)
      out.write(totalLen & 0xff)
    parts.foreach(p => out.write(p))
    out.toByteArray

  private def toPem(label: String, derBytes: Array[Byte]): String =
    val b64 = Base64.getEncoder.encodeToString(derBytes)
    val lines = b64.grouped(64).mkString("\n")
    s"-----BEGIN $label-----\n$lines\n-----END $label-----\n"
