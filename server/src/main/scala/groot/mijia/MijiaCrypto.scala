package groot.mijia

import java.io.ByteArrayInputStream
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64
import javax.imageio.ImageIO
import scala.collection.immutable.TreeMap

object MijiaCrypto:
  private val rng = new SecureRandom()

  def b64Encode(bytes: Array[Byte]): String =
    Base64.getEncoder.encodeToString(bytes)

  def b64Decode(str: String): Array[Byte] =
    try Base64.getDecoder.decode(str.trim)
    catch
      case e: IllegalArgumentException =>
        throw MijiaFailure("mijia_upstream", s"Invalid Base64 payload: ${e.getMessage}")

  def sha1Base64(text: String): String =
    val md = MessageDigest.getInstance("SHA-1")
    b64Encode(md.digest(text.getBytes(UTF_8)))

  def sha256Bytes(parts: Array[Byte]*): Array[Byte] =
    val md = MessageDigest.getInstance("SHA-256")
    parts.foreach(md.update)
    md.digest()

  final class Rc4Drop1024(key: Array[Byte]):
    if key.isEmpty then throw MijiaFailure("invalid_mijia", "RC4 key must not be empty")
    private val s = Array.tabulate[Int](256)(identity)
    private var i = 0
    private var j = 0

    locally {
      var k = 0
      var jj = 0
      while k < 256 do
        jj = (jj + s(k) + (key(k % key.length) & 0xff)) & 0xff
        val tmp = s(k)
        s(k) = s(jj)
        s(jj) = tmp
        k += 1

      var drop = 0
      while drop < 1024 do
        i = (i + 1) & 0xff
        j = (j + s(i)) & 0xff
        val tmp = s(i)
        s(i) = s(j)
        s(j) = tmp
        drop += 1
    }

    def crypt(data: Array[Byte]): Array[Byte] =
      val out = new Array[Byte](data.length)
      var idx = 0
      while idx < data.length do
        i = (i + 1) & 0xff
        j = (j + s(i)) & 0xff
        val tmp = s(i)
        s(i) = s(j)
        s(j) = tmp
        val mask = s((s(i) + s(j)) & 0xff)
        out(idx) = ((data(idx) & 0xff) ^ mask).toByte
        idx += 1
      out

  def rc4Crypt(key: Array[Byte], data: Array[Byte]): Array[Byte] =
    new Rc4Drop1024(key).crypt(data)

  def generateNonce(epochMillis: Long, random8: Option[Array[Byte]] = None): String =
    val r8 = random8 match
      case Some(b) if b.length == 8 => b
      case _ =>
        val buf = new Array[Byte](8)
        rng.nextBytes(buf)
        buf
    val minutes = (epochMillis / 60000L).toInt
    val bb = ByteBuffer.allocate(12)
    bb.put(r8)
    bb.putInt(minutes)
    b64Encode(bb.array())

  def signedNonce(ssecurityB64: String, nonceB64: String): Array[Byte] =
    sha256Bytes(b64Decode(ssecurityB64), b64Decode(nonceB64))

  def signedNonceBase64(ssecurityB64: String, nonceB64: String): String =
    b64Encode(signedNonce(ssecurityB64, nonceB64))

  /** Sign and RC4-encrypt parameters for Xiaomi IoT (`api.io.mi.com/app`) or Mi Health (`hlth.io.mi.com`).
    *
    * @param method       HTTP method ("GET" or "POST")
    * @param signingPath  Canonical path included in signature (e.g. "/v2/homeroom/gethome", "/app/v1/data/...", "/user/get_miot_user_profile")
    * @param plainParams  Plain string parameters (typically `Map("data" -> json)` or empty map)
    * @param nonceB64     12-byte Base64 nonce
    * @param ssecurityB64 Base64 ssecurity secret
    * @param includeSsecurityParam Include `ssecurity` in the output map (used by `xiaomiio`)
    * @param sharedStream Reuse one RC4 stream across sorted fields (used by `miothealth`)
    */
  def signEncryptedParams(
      method: String,
      signingPath: String,
      plainParams: Map[String, String],
      nonceB64: String,
      ssecurityB64: String,
      includeSsecurityParam: Boolean,
      sharedStream: Boolean
  ): Vector[(String, String)] =
    val skeyBytes = signedNonce(ssecurityB64, nonceB64)
    val skeyB64 = b64Encode(skeyBytes)
    val mUpper = method.trim.toUpperCase
    val cleanPath = if signingPath.startsWith("/") then signingPath else "/" + signingPath

    val sortedPlain = TreeMap.from(plainParams.filter((k, v) => k.nonEmpty && v != null && v.nonEmpty))
    val preHashItems = Vector(mUpper, cleanPath) ++ sortedPlain.map((k, v) => s"$k=$v") :+ skeyB64
    val rc4Hash = sha1Base64(preHashItems.mkString("&"))
    val withHash = sortedPlain.updated("rc4_hash__", rc4Hash)

    val encryptedSorted: TreeMap[String, String] =
      if sharedStream then
        val stream = new Rc4Drop1024(skeyBytes)
        TreeMap.from(withHash.map((k, v) => k -> b64Encode(stream.crypt(v.getBytes(UTF_8)))))
      else
        TreeMap.from(withHash.map((k, v) => k -> b64Encode(rc4Crypt(skeyBytes, v.getBytes(UTF_8)))))

    val postHashItems = Vector(mUpper, cleanPath) ++ encryptedSorted.map((k, v) => s"$k=$v") :+ skeyB64
    val signature = sha1Base64(postHashItems.mkString("&"))

    val tail =
      if includeSsecurityParam then Vector("signature" -> signature, "ssecurity" -> ssecurityB64, "_nonce" -> nonceB64)
      else Vector("signature" -> signature, "_nonce" -> nonceB64)

    encryptedSorted.toVector ++ tail

  def decryptResponse(encryptedBase64: String, nonceB64: String, ssecurityB64: String): String =
    val skeyBytes = signedNonce(ssecurityB64, nonceB64)
    val cipherBytes = b64Decode(encryptedBase64)
    new String(rc4Crypt(skeyBytes, cipherBytes), UTF_8)

  def randomAgent(): String =
    val charsA = (0 until 13).map(_ => ('A' + rng.nextInt(5)).toChar).mkString
    val charsB = (0 until 18).map(_ => ('a' + rng.nextInt(26)).toChar).mkString
    s"$charsB-$charsA APP/com.xiaomi.mihome APPV/10.5.201"

  def randomDeviceId(): String =
    (0 until 16).map(_ => ('a' + rng.nextInt(26)).toChar).mkString

  def stripJsonPrefix(raw: String): String =
    val trimmed = raw.trim
    if trimmed.startsWith("&&&START&&&") then trimmed.stripPrefix("&&&START&&&").trim
    else
      val brace = trimmed.indexOf('{')
      if brace > 0 then trimmed.substring(brace) else trimmed

  /** Convert Xiaomi's login QR PNG image into a compact UTF-8 half-block string for terminal display. */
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
          // Top-left finder pattern top bar has 7 dark modules
          var run = 0
          var scanX = minX
          while scanX <= maxX && isDark(scanX, minY + 1.min(maxY - minY)) do
            run += 1
            scanX += 1
          val modSize = if run >= 7 then run.toDouble / 7.0 else math.max(1.0, (maxX - minX + 1) / 33.0)
          val cols = math.round((maxX - minX + 1) / modSize).toInt
          val rows = math.round((maxY - minY + 1) / modSize).toInt
          if cols < 21 || cols > 177 || rows < 21 || rows > 177 then None
          else
            val pad = 2
            val totalCols = cols + pad * 2
            val totalRows = rows + pad * 2
            def cellDark(r: Int, c: Int): Boolean =
              val qrR = r - pad
              val qrC = c - pad
              if qrR < 0 || qrR >= rows || qrC < 0 || qrC >= cols then false
              else
                val px = (minX + (qrC + 0.5) * modSize).toInt.min(w - 1).max(0)
                val py = (minY + (qrR + 0.5) * modSize).toInt.min(h - 1).max(0)
                isDark(px, py)

            val sb = new StringBuilder
            var r = 0
            while r < totalRows do
              var c = 0
              while c < totalCols do
                val top = cellDark(r, c)
                val bot = if r + 1 < totalRows then cellDark(r + 1, c) else false
                val ch = (top, bot) match
                  case (true, true)   => '█'
                  case (true, false)  => '▀'
                  case (false, true)  => '▄'
                  case (false, false) => ' '
                sb.append(ch)
                c += 1
              if r + 2 < totalRows then sb.append('\n')
              r += 2
            Some(sb.toString)
    catch case _: Throwable => None
