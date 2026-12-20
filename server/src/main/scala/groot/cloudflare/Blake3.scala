package groot.cloudflare

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64

/** Pure-Scala zero-dependency BLAKE3 implementation (standard 32-byte digest) for Cloudflare Pages Direct Upload. */
private[cloudflare] object Blake3:
  private val ChunkLen = 1024
  private val BlockLen = 64

  private val ChunkStart = 1 << 0
  private val ChunkEnd = 1 << 1
  private val Parent = 1 << 2
  private val Root = 1 << 3

  private val IV: Array[Int] = Array(
    0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
    0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  )

  private val MsgPerm: Array[Int] = Array(2, 6, 3, 10, 7, 0, 4, 13, 1, 11, 12, 5, 9, 14, 15, 8)

  private def rotr(x: Int, n: Int): Int = (x >>> n) | (x << (32 - n))

  private def g(s: Array[Int], a: Int, b: Int, c: Int, d: Int, mx: Int, my: Int): Unit =
    s(a) = s(a) + s(b) + mx
    s(d) = rotr(s(d) ^ s(a), 16)
    s(c) = s(c) + s(d)
    s(b) = rotr(s(b) ^ s(c), 12)
    s(a) = s(a) + s(b) + my
    s(d) = rotr(s(d) ^ s(a), 8)
    s(c) = s(c) + s(d)
    s(b) = rotr(s(b) ^ s(c), 7)

  private def round(s: Array[Int], m: Array[Int]): Unit =
    g(s, 0, 4, 8, 12, m(0), m(1))
    g(s, 1, 5, 9, 13, m(2), m(3))
    g(s, 2, 6, 10, 14, m(4), m(5))
    g(s, 3, 7, 11, 15, m(6), m(7))
    g(s, 0, 5, 10, 15, m(8), m(9))
    g(s, 1, 6, 11, 12, m(10), m(11))
    g(s, 2, 7, 8, 13, m(12), m(13))
    g(s, 3, 4, 9, 14, m(14), m(15))

  private def compress(cv: Array[Int], blockWords: Array[Int], counter: Long, blockLen: Int, flags: Int): Array[Int] =
    val s = Array(
      cv(0), cv(1), cv(2), cv(3),
      cv(4), cv(5), cv(6), cv(7),
      IV(0), IV(1), IV(2), IV(3),
      counter.toInt, (counter >>> 32).toInt, blockLen, flags
    )
    val m = blockWords.clone()
    var r = 0
    while r < 7 do
      round(s, m)
      if r < 6 then
        val next = new Array[Int](16)
        var i = 0
        while i < 16 do
          next(i) = m(MsgPerm(i))
          i += 1
        System.arraycopy(next, 0, m, 0, 16)
      r += 1
    var i = 0
    while i < 8 do
      s(i) ^= s(i + 8)
      s(i + 8) ^= cv(i)
      i += 1
    s

  private def wordsFromLeBytes(bytes: Array[Byte], offset: Int, len: Int): Array[Int] =
    val block = new Array[Byte](BlockLen)
    if len > 0 then System.arraycopy(bytes, offset, block, 0, len)
    val words = new Array[Int](16)
    var i = 0
    while i < 16 do
      val b = i * 4
      words(i) =
        (block(b) & 0xff) |
          ((block(b + 1) & 0xff) << 8) |
          ((block(b + 2) & 0xff) << 16) |
          ((block(b + 3) & 0xff) << 24)
      i += 1
    words

  private def leBytesFromWords(words: Array[Int], count: Int): Array[Byte] =
    val out = new Array[Byte](count * 4)
    var i = 0
    while i < count do
      val w = words(i)
      val b = i * 4
      out(b) = (w & 0xff).toByte
      out(b + 1) = ((w >>> 8) & 0xff).toByte
      out(b + 2) = ((w >>> 16) & 0xff).toByte
      out(b + 3) = ((w >>> 24) & 0xff).toByte
      i += 1
    out

  private final case class Output(cv: Array[Int], blockWords: Array[Int], counter: Long, blockLen: Int, flags: Int):
    def chainingValue: Array[Int] =
      val full = compress(cv, blockWords, counter, blockLen, flags)
      val out = new Array[Int](8)
      System.arraycopy(full, 0, out, 0, 8)
      out

    def rootBytes: Array[Byte] =
      val full = compress(cv, blockWords, 0L, blockLen, flags | Root)
      leBytesFromWords(full, 8)

  private def parentOutput(leftCv: Array[Int], rightCv: Array[Int]): Output =
    val blockWords = new Array[Int](16)
    System.arraycopy(leftCv, 0, blockWords, 0, 8)
    System.arraycopy(rightCv, 0, blockWords, 8, 8)
    Output(IV, blockWords, 0L, BlockLen, Parent)

  private def chunkOutput(input: Array[Byte], offset: Int, len: Int, chunkCounter: Long): Output =
    var cv = IV.clone()
    var pos = 0
    var blocksCompressed = 0
    if len == 0 then
      return Output(cv, new Array[Int](16), chunkCounter, 0, ChunkStart | ChunkEnd)
    while len - pos > BlockLen do
      val words = wordsFromLeBytes(input, offset + pos, BlockLen)
      val flags = if blocksCompressed == 0 then ChunkStart else 0
      val full = compress(cv, words, chunkCounter, BlockLen, flags)
      cv = new Array[Int](8)
      System.arraycopy(full, 0, cv, 0, 8)
      pos += BlockLen
      blocksCompressed += 1
    val rem = len - pos
    val lastWords = wordsFromLeBytes(input, offset + pos, rem)
    val lastFlags = (if blocksCompressed == 0 then ChunkStart else 0) | ChunkEnd
    Output(cv, lastWords, chunkCounter, rem, lastFlags)

  def hash(input: Array[Byte]): Array[Byte] =
    if input.length <= ChunkLen then
      return chunkOutput(input, 0, input.length, 0L).rootBytes

    val cvStack = new Array[Array[Int]](54)
    var stackLen = 0
    var offset = 0
    var chunkCounter = 0L

    while input.length - offset > ChunkLen do
      var newCv = chunkOutput(input, offset, ChunkLen, chunkCounter).chainingValue
      chunkCounter += 1
      var totalChunks = chunkCounter
      while (totalChunks & 1L) == 0L do
        stackLen -= 1
        newCv = parentOutput(cvStack(stackLen), newCv).chainingValue
        totalChunks >>>= 1
      cvStack(stackLen) = newCv
      stackLen += 1
      offset += ChunkLen

    var out = chunkOutput(input, offset, input.length - offset, chunkCounter)
    while stackLen > 0 do
      stackLen -= 1
      out = parentOutput(cvStack(stackLen), out.chainingValue)
    out.rootBytes

  def hex(input: Array[Byte]): String =
    hash(input).map(b => f"${b & 0xff}%02x").mkString

  /** Cloudflare Pages asset hash: `blake3(base64(bytes) + extWithoutDot).hex().take(32)`. */
  def pagesAssetHash(bytes: Array[Byte], extensionWithoutDot: String): String =
    val b64 = Base64.getEncoder.encodeToString(bytes)
    hex((b64 + extensionWithoutDot).getBytes(UTF_8)).take(32)
