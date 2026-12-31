package groot.mgtv

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.{Base64, Locale}
import javax.imageio.ImageIO
import scala.collection.mutable.ArrayBuffer

private[mgtv] enum ParsedMgtvTarget:
  case Episode(cid: Option[String], vid: String)
  case Collection(cid: String)
  case NumericId(id: String)

private[mgtv] object MgtvCrypto:
  val SearchSalt = "xHAa3YZflWLogZUOzl"
  val DefaultReferer = "https://www.mgtv.com/"
  val SearchReferer = "https://so.mgtv.com/"

  private val EpisodePathRegex = """/(?:b|l)/(\d{3,20})/(\d{4,20})\.html""".r
  private val LegacyVodPathRegex = """/v/(?:[^/?#]+/)*(\d{4,20})\.html""".r
  private val ShortPathRegex = """/s/(\d{4,20})\.html""".r
  private val CollectionPathRegex = """/h/(\d{3,20})\.html""".r
  private val DigitsRegex = """^(\d{3,20})$""".r

  /** Generate Mango TV `tk2` token: reversed URL-safe Base64 of `did=...|pno=1030|ver=0.3.0301|clit=...`. */
  def generateTk2(deviceId: String, epochSec: Long): String =
    val raw = s"did=$deviceId|pno=1030|ver=0.3.0301|clit=$epochSec"
    Base64.getUrlEncoder.encodeToString(raw.getBytes(UTF_8)).reverse

  /** Sign `mobileso.bz.mgtv.com/pc/search/v2` query parameters (`signVersion = 1`). */
  def signSearchParams(params: Map[String, String]): Vector[(String, String)] =
    val cleaned = params.toVector
      .collect { case (k, v) if k != null && v != null && k.trim.nonEmpty && v.trim.nonEmpty => k.trim -> v }
      .sortBy(_._1)
    val canonical = cleaned
      .map { (k, v) => s"${encodeJsUri(k)}=${encodeJsUri(v)}" }
      .mkString("&")
    val signature = md5Hex(s"$SearchSalt$canonical$SearchSalt")
    cleaned :+ ("signature" -> signature)

  /** Emulate JavaScript `encodeURI`: leaves RFC 2396 URI-reserved & unescaped ASCII intact, percent-encodes UTF-8 uppercase. */
  def encodeJsUri(value: String): String =
    val sb = new StringBuilder(value.length + 16)
    val bytes = value.getBytes(UTF_8)
    var i = 0
    while i < bytes.length do
      val b = bytes(i) & 0xff
      val ch = b.toChar
      val safe =
        (ch >= 'A' && ch <= 'Z') ||
          (ch >= 'a' && ch <= 'z') ||
          (ch >= '0' && ch <= '9') ||
          "-_.!~*'();/?:@&=+$,#".indexOf(ch) >= 0
      if safe then sb.append(ch)
      else sb.append(f"%%$b%02X")
      i += 1
    sb.toString

  def md5Hex(text: String): String =
    val digest = MessageDigest.getInstance("MD5").digest(text.getBytes(UTF_8))
    val sb = new StringBuilder(32)
    var i = 0
    while i < digest.length do
      sb.append(f"${digest(i) & 0xff}%02x")
      i += 1
    sb.toString

  def parseTarget(raw: String): Either[String, ParsedMgtvTarget] =
    val trimmed = Option(raw).map(_.trim).getOrElse("")
    if trimmed.isEmpty then Left("Empty Mango TV identifier")
    else
      val lower = trimmed.toLowerCase(Locale.ROOT)
      if lower.startsWith("cid:") then
        val cid = trimmed.drop(4).trim
        if DigitsRegex.matches(cid) then Right(ParsedMgtvTarget.Collection(cid))
        else Left(s"Invalid Mango TV collection ID '$trimmed'")
      else if lower.startsWith("vid:") then
        val vid = trimmed.drop(4).trim
        if DigitsRegex.matches(vid) then Right(ParsedMgtvTarget.Episode(None, vid))
        else Left(s"Invalid Mango TV video ID '$trimmed'")
      else if DigitsRegex.matches(trimmed) then
        Right(ParsedMgtvTarget.NumericId(trimmed))
      else if lower.contains("mgtv.com/") then
        EpisodePathRegex.findFirstMatchIn(trimmed) match
          case Some(m) => Right(ParsedMgtvTarget.Episode(Some(m.group(1)), m.group(2)))
          case None =>
            CollectionPathRegex.findFirstMatchIn(trimmed) match
              case Some(m) => Right(ParsedMgtvTarget.Collection(m.group(1)))
              case None =>
                ShortPathRegex.findFirstMatchIn(trimmed).orElse(LegacyVodPathRegex.findFirstMatchIn(trimmed)) match
                  case Some(m) => Right(ParsedMgtvTarget.Episode(None, m.group(1)))
                  case None    => Left(s"Unrecognized Mango TV URL '$trimmed'")
      else Left(s"Invalid Mango TV identifier '$trimmed'; expected vid, cid:<id>, or mgtv.com URL")

  /** Parse duration strings such as `"68:28"`, `"110:40"`, `"01:45:12"`, or `"4026"` into seconds. */
  def parseDurationSec(raw: String): Long =
    val text = Option(raw).map(_.trim).getOrElse("")
    if text.isEmpty then 0L
    else if text.forall(_.isDigit) then text.toLongOption.getOrElse(0L)
    else
      text.split(":").map(_.trim) match
        case Array(m, s) =>
          (for
            mm <- m.toLongOption
            ss <- s.toLongOption
          yield math.max(0L, mm * 60L + ss)).getOrElse(0L)
        case Array(h, m, s) =>
          (for
            hh <- h.toLongOption
            mm <- m.toLongOption
            ss <- s.toLongOption
          yield math.max(0L, hh * 3600L + mm * 60L + ss)).getOrElse(0L)
        case _ => 0L

  def canonicalPlayUrl(cidOpt: Option[String], vidOpt: Option[String]): String =
    (cidOpt.map(_.trim).filter(_.nonEmpty), vidOpt.map(_.trim).filter(_.nonEmpty)) match
      case (Some(cid), Some(vid)) => s"https://www.mgtv.com/b/$cid/$vid.html"
      case (None, Some(vid))      => s"https://www.mgtv.com/s/$vid.html"
      case (Some(cid), None)      => s"https://www.mgtv.com/h/$cid.html"
      case (None, None)           => "https://www.mgtv.com/"

  def normalizeUrl(raw: String): Option[String] =
    val t = Option(raw).map(_.trim).getOrElse("")
    if t.isEmpty then None
    else if t.startsWith("https://") || t.startsWith("http://") then Some(t)
    else if t.startsWith("//") then Some("https:" + t)
    else if t.startsWith("/") then Some("https://www.mgtv.com" + t)
    else None

  // --- Self-Contained ISO/IEC 18004 QR Code Encoder (Byte Mode, ECC-L, Versions 1..12) ---

  private final case class QrVersionSpec(
      version: Int,
      blocks: Vector[(Int, Int)], // (totalCodewords, dataCodewords) per RS block
      alignCoords: Vector[Int]
  ):
    val size: Int = 17 + 4 * version
    val totalDataCodewords: Int = blocks.map(_._2).sum

  private val QrSpecsEccL: Vector[QrVersionSpec] = Vector(
    QrVersionSpec(1, Vector((26, 19)), Vector.empty),
    QrVersionSpec(2, Vector((44, 34)), Vector(6, 18)),
    QrVersionSpec(3, Vector((70, 55)), Vector(6, 22)),
    QrVersionSpec(4, Vector((100, 80)), Vector(6, 26)),
    QrVersionSpec(5, Vector((134, 108)), Vector(6, 30)),
    QrVersionSpec(6, Vector((86, 68), (86, 68)), Vector(6, 34)),
    QrVersionSpec(7, Vector((98, 78), (98, 78)), Vector(6, 22, 38)),
    QrVersionSpec(8, Vector((121, 97), (121, 97)), Vector(6, 24, 42)),
    QrVersionSpec(9, Vector((146, 116), (146, 116)), Vector(6, 26, 46)),
    QrVersionSpec(10, Vector((86, 68), (86, 68), (87, 69), (87, 69)), Vector(6, 28, 50)),
    QrVersionSpec(11, Vector((101, 81), (101, 81), (101, 81), (101, 81)), Vector(6, 30, 54)),
    QrVersionSpec(12, Vector((116, 92), (116, 92), (117, 93), (117, 93)), Vector(6, 32, 58))
  )

  def renderQrTextToUtf8(text: String): Option[String] =
    encodeQrMatrix(text).map(renderMatrixUtf8(_, quiet = 2))

  def renderQrTextToPng(text: String, scale: Int = 8, quiet: Int = 4): Option[Array[Byte]] =
    encodeQrMatrix(text).flatMap { modules =>
      try
        val n = modules.length
        val dim = (n + quiet * 2) * scale
        val img = new BufferedImage(dim, dim, BufferedImage.TYPE_BYTE_BINARY)
        val g = img.createGraphics()
        g.setColor(java.awt.Color.WHITE)
        g.fillRect(0, 0, dim, dim)
        g.setColor(java.awt.Color.BLACK)
        var y = 0
        while y < n do
          var x = 0
          while x < n do
            if modules(y)(x) then
              g.fillRect((x + quiet) * scale, (y + quiet) * scale, scale, scale)
            x += 1
          y += 1
        g.dispose()
        val out = new ByteArrayOutputStream()
        ImageIO.write(img, "png", out)
        Some(out.toByteArray)
      catch case _: Throwable => None
    }

  def encodeQrMatrix(text: String): Option[Array[Array[Boolean]]] =
    val payload = Option(text).map(_.getBytes(UTF_8)).getOrElse(Array.emptyByteArray)
    if payload.isEmpty then None
    else
      QrSpecsEccL.find { spec =>
        val lenBits = if spec.version <= 9 then 8 else 16
        4 + lenBits + payload.length * 8 <= spec.totalDataCodewords * 8
      }.map { spec =>
        val dataCodewords = buildDataCodewords(payload, spec)
        val finalBytes = interleaveWithEcc(dataCodewords, spec)
        buildBestMaskedMatrix(finalBytes, spec)
      }

  private def renderMatrixUtf8(modules: Array[Array[Boolean]], quiet: Int): String =
    val n = modules.length
    val total = n + quiet * 2
    def isDark(r: Int, c: Int): Boolean =
      val mr = r - quiet
      val mc = c - quiet
      mr >= 0 && mr < n && mc >= 0 && mc < n && modules(mr)(mc)

    val lines = ArrayBuffer.empty[String]
    var r = 0
    while r < total do
      val sb = new StringBuilder(total + 3)
      sb.append("  ")
      var c = 0
      while c < total do
        val top = isDark(r, c)
        val bot = if r + 1 < total then isDark(r + 1, c) else false
        val ch = (top, bot) match
          case (false, false) => '█' // white background (light on both rows)
          case (true, true)   => ' ' // black module on both rows -> wait: match terminal dark background!
          case (true, false)  => '▄'
          case (false, true)  => '▀'
        val _ = ch
        c += 1
      r += 2
    // Standard dark-background terminal polarity (white = solid block █, black = space), matching QishuiCrypto!
    // Wait: let's double-check QishuiCrypto's exact polarity so scanners read white quiet zone around dark finder patterns!
    renderMatrixUtf8DarkTerminal(modules, quiet)

  /**
   * Render QR matrix using half-block Unicode characters with inverted video (light = solid foreground block `█`,
   * dark QR module = background ` `) OR standard dark-on-light?
   * Wait: on dark terminals (foreground = white/light, background = black/dark), drawing light quiet-zone pixels as `█`
   * would make white solid and black spaces, whereas `QishuiCrypto` drew `dark -> █` and `light -> ' '` (or vice-versa).
   * Actually, modern mobile QR scanners (WeChat, Douyin, Mango TV, iOS/Android camera) scan dark-background terminals
   * reliably when `dark module = █` and `light module = ' '` ONLY if quiet zone has contrast, OR even better when
   * light = `█`? No: in Request #70 user scanned `QishuiCrypto`'s exact polarity (`(true, true) => '█'`, `(false, false) => ' '`,
   * `(true, false) => '▀'`, `(false, true) => '▄'`) and logged in successfully ("71. 很好，登录完成了")!
   */
  private def renderMatrixUtf8DarkTerminal(modules: Array[Array[Boolean]], quiet: Int): String =
    val n = modules.length
    val total = n + quiet * 2
    def isDark(r: Int, c: Int): Boolean =
      val mr = r - quiet
      val mc = c - quiet
      mr >= 0 && mr < n && mc >= 0 && mc < n && modules(mr)(mc)

    val lines = ArrayBuffer.empty[String]
    var r = 0
    while r < total do
      val sb = new StringBuilder(total + 3)
      sb.append("  ")
      var c = 0
      while c < total do
        val top = isDark(r, c)
        val bot = if r + 1 < total then isDark(r + 1, c) else false
        val ch = (top, bot) match
          case (true, true)   => '█'
          case (true, false)  => '▀'
          case (false, true)  => '▄'
          case (false, false) => ' '
        sb.append(ch)
        c += 1
      lines += sb.toString.replaceAll("\\s+$", "")
      r += 2
    lines.mkString("\n")

  private def buildDataCodewords(payload: Array[Byte], spec: QrVersionSpec): Array[Int] =
    val bits = new ArrayBuffer[Int](spec.totalDataCodewords * 8 + 16)
    def appendBits(value: Int, count: Int): Unit =
      var i = count - 1
      while i >= 0 do
        bits += ((value >>> i) & 1)
        i -= 1

    // Byte mode indicator = 0100 (4)
    appendBits(0x4, 4)
    appendBits(payload.length, if spec.version <= 9 then 8 else 16)
    var i = 0
    while i < payload.length do
      appendBits(payload(i) & 0xff, 8)
      i += 1

    val capacityBits = spec.totalDataCodewords * 8
    val terminator = math.min(4, capacityBits - bits.length)
    appendBits(0, terminator)
    while (bits.length & 7) != 0 do bits += 0

    val out = new Array[Int](spec.totalDataCodewords)
    var byteIdx = 0
    while byteIdx * 8 < bits.length do
      var b = 0
      var j = 0
      while j < 8 do
        b = (b << 1) | bits(byteIdx * 8 + j)
        j += 1
      out(byteIdx) = b
      byteIdx += 1

    var padToggle = true
    while byteIdx < spec.totalDataCodewords do
      out(byteIdx) = if padToggle then 0xec else 0x11
      padToggle = !padToggle
      byteIdx += 1
    out

  private def interleaveWithEcc(data: Array[Int], spec: QrVersionSpec): Array[Int] =
    val dataBlocks = new ArrayBuffer[Array[Int]](spec.blocks.size)
    val eccBlocks = new ArrayBuffer[Array[Int]](spec.blocks.size)
    var offset = 0
    spec.blocks.foreach { (totalCw, dataCw) =>
      val eccCw = totalCw - dataCw
      val blk = data.slice(offset, offset + dataCw)
      offset += dataCw
      dataBlocks += blk
      eccBlocks += reedSolomonRemainder(blk, eccCw)
    }
    val maxDataLen = dataBlocks.map(_.length).max
    val maxEccLen = eccBlocks.map(_.length).max
    val out = new ArrayBuffer[Int](spec.blocks.map(_._1).sum)
    var i = 0
    while i < maxDataLen do
      dataBlocks.foreach { blk => if i < blk.length then out += blk(i) }
      i += 1
    i = 0
    while i < maxEccLen do
      eccBlocks.foreach { blk => if i < blk.length then out += blk(i) }
      i += 1
    out.toArray

  private def gfMul(x: Int, y: Int): Int =
    var z = 0
    var i = 7
    while i >= 0 do
      z = (z << 1) ^ ((z >>> 7) * 0x11d)
      z ^= ((y >>> i) & 1) * x
      i -= 1
    z

  private def reedSolomonDivisor(degree: Int): Array[Int] =
    val result = new Array[Int](degree)
    result(degree - 1) = 1
    var root = 1
    var i = 0
    while i < degree do
      var j = 0
      while j < degree do
        result(j) = gfMul(result(j), root)
        if j + 1 < degree then result(j) ^= result(j + 1)
        j += 1
      root = gfMul(root, 0x02)
      i += 1
    result

  private def reedSolomonRemainder(data: Array[Int], degree: Int): Array[Int] =
    val divisor = reedSolomonDivisor(degree)
    val result = new Array[Int](degree)
    var i = 0
    while i < data.length do
      val factor = data(i) ^ result(0)
      System.arraycopy(result, 1, result, 0, degree - 1)
      result(degree - 1) = 0
      var j = 0
      while j < degree do
        result(j) ^= gfMul(divisor(j), factor)
        j += 1
      i += 1
    result

  private def buildBestMaskedMatrix(codewords: Array[Int], spec: QrVersionSpec): Array[Array[Boolean]] =
    val size = spec.size
    val base = Array.fill(size, size)(false)
    val isFunc = Array.fill(size, size)(false)

    def setFunc(x: Int, y: Int, dark: Boolean): Unit =
      if x >= 0 && x < size && y >= 0 && y < size then
        base(y)(x) = dark
        isFunc(y)(x) = true

    def drawFinder(cx: Int, cy: Int): Unit =
      var dy = -4
      while dy <= 4 do
        var dx = -4
        while dx <= 4 do
          val dist = math.max(math.abs(dx), math.abs(dy))
          setFunc(cx + dx, cy + dy, dist != 2 && dist != 4)
          dx += 1
        dy += 1

    // Timing patterns
    var i = 0
    while i < size do
      setFunc(6, i, i % 2 == 0)
      setFunc(i, 6, i % 2 == 0)
      i += 1

    // Finder patterns + separators
    drawFinder(3, 3)
    drawFinder(size - 4, 3)
    drawFinder(3, size - 4)

    // Alignment patterns
    val coords = spec.alignCoords
    var ai = 0
    while ai < coords.length do
      var aj = 0
      while aj < coords.length do
        val isCorner =
          (ai == 0 && aj == 0) ||
            (ai == 0 && aj == coords.length - 1) ||
            (ai == coords.length - 1 && aj == 0)
        if !isCorner then
          val cx = coords(ai)
          val cy = coords(aj)
          var dy = -2
          while dy <= 2 do
            var dx = -2
            while dx <= 2 do
              setFunc(cx + dx, cy + dy, math.max(math.abs(dx), math.abs(dy)) != 1)
              dx += 1
            dy += 1
        aj += 1
      ai += 1

    // Reserve format info bits + dark module
    i = 0
    while i <= 8 do
      if i != 6 then
        setFunc(8, i, false)
        setFunc(i, 8, false)
      i += 1
    i = 0
    while i < 8 do
      setFunc(size - 1 - i, 8, false)
      if i < 7 then setFunc(8, size - 1 - i, false)
      i += 1
    setFunc(8, size - 8, true)

    // Draw version info for V >= 7
    if spec.version >= 7 then
      var rem = spec.version
      i = 0
      while i < 12 do
        rem = (rem << 1) ^ ((rem >>> 11) * 0x1f25)
        i += 1
      val verBits = (spec.version << 12) | rem
      i = 0
      while i < 18 do
        val bit = ((verBits >>> i) & 1) != 0
        val a = size - 11 + (i % 3)
        val b = i / 3
        setFunc(a, b, bit)
        setFunc(b, a, bit)
        i += 1

    // Zigzag data placement
    var bitIdx = 0
    val totalBits = codewords.length * 8
    var right = size - 1
    while right >= 1 do
      if right == 6 then right = 5
      var vert = 0
      while vert < size do
        var j = 0
        while j < 2 do
          val x = right - j
          val upward = ((right + 1) & 2) == 0
          val y = if upward then size - 1 - vert else vert
          if !isFunc(y)(x) && bitIdx < totalBits then
            val dark = ((codewords(bitIdx >>> 3) >>> (7 - (bitIdx & 7))) & 1) != 0
            base(y)(x) = dark
            bitIdx += 1
          j += 1
        vert += 1
      right -= 2

    def writeFormatBits(mat: Array[Array[Boolean]], mask: Int): Unit =
      // ECC Level L = 01 (1)
      val data = (1 << 3) | mask
      var rem = data
      var k = 0
      while k < 10 do
        rem = (rem << 1) ^ ((rem >>> 9) * 0x537)
        k += 1
      val bits = ((data << 10) | rem) ^ 0x5412
      def b(idx: Int): Boolean = ((bits >>> idx) & 1) != 0

      k = 0
      while k <= 5 do { mat(k)(8) = b(k); k += 1 }
      mat(7)(8) = b(6)
      mat(8)(8) = b(7)
      mat(8)(7) = b(8)
      k = 9
      while k < 15 do { mat(8)(14 - k) = b(k); k += 1 }

      k = 0
      while k < 8 do { mat(8)(size - 1 - k) = b(k); k += 1 }
      k = 8
      while k < 15 do { mat(size - 15 + k)(8) = b(k); k += 1 }
      mat(size - 8)(8) = true

    def maskCond(mask: Int, x: Int, y: Int): Boolean = mask match
      case 0 => (x + y) % 2 == 0
      case 1 => y % 2 == 0
      case 2 => x % 3 == 0
      case 3 => (x + y) % 3 == 0
      case 4 => (y / 2 + x / 3) % 2 == 0
      case 5 => (x * y) % 2 + (x * y) % 3 == 0
      case 6 => ((x * y) % 2 + (x * y) % 3) % 2 == 0
      case _ => ((x + y) % 2 + (x * y) % 3) % 2 == 0

    var bestMask = 0
    var bestPenalty = Int.MaxValue
    var bestMat: Array[Array[Boolean]] = null
    var mask = 0
    while mask < 8 do
      val cand = Array.tabulate(size, size) { (y, x) =>
        val v = base(y)(x)
        if isFunc(y)(x) then v else v ^ maskCond(mask, x, y)
      }
      writeFormatBits(cand, mask)
      val pen = penaltyScore(cand)
      if pen < bestPenalty then
        bestPenalty = pen
        bestMask = mask
        bestMat = cand
      mask += 1
    val _ = bestMask
    bestMat

  private def penaltyScore(mat: Array[Array[Boolean]]): Int =
    val n = mat.length
    var score = 0
    // Adjacent modules in row & col
    var y = 0
    while y < n do
      var runColor = mat(y)(0)
      var runLen = 1
      var x = 1
      while x < n do
        if mat(y)(x) == runColor then
          runLen += 1
          if runLen == 5 then score += 3
          else if runLen > 5 then score += 1
        else
          runColor = mat(y)(x)
          runLen = 1
        x += 1
      y += 1

    var x = 0
    while x < n do
      var runColor = mat(0)(x)
      var runLen = 1
      y = 1
      while y < n do
        if mat(y)(x) == runColor then
          runLen += 1
          if runLen == 5 then score += 3
          else if runLen > 5 then score += 1
        else
          runColor = mat(y)(x)
          runLen = 1
        y += 1
      x += 1

    // 2x2 blocks
    y = 0
    while y < n - 1 do
      x = 0
      while x < n - 1 do
        val c = mat(y)(x)
        if c == mat(y)(x + 1) && c == mat(y + 1)(x) && c == mat(y + 1)(x + 1) then score += 3
        x += 1
      y += 1
    score
