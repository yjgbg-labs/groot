package groot.bilibili

import cats.effect.IO
import java.net.URLEncoder
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import java.sql.DriverManager
import java.util.Arrays
import javax.crypto.Cipher
import javax.crypto.SecretKeyFactory
import javax.crypto.spec.{IvParameterSpec, PBEKeySpec, SecretKeySpec}
import scala.util.Using

private[bilibili] object BilibiliWbi:
  private val MixinKeyEncTab: Array[Int] = Array(
    46, 47, 18, 2, 53, 8, 23, 32, 15, 50, 10, 31, 58, 3, 45, 35,
    27, 43, 5, 49, 33, 9, 42, 19, 29, 28, 14, 39, 12, 38, 41, 13,
    37, 48, 7, 16, 24, 55, 40, 61, 26, 17, 0, 1, 60, 51, 30, 4,
    22, 25, 54, 21, 56, 59, 6, 63, 57, 62, 11, 36, 20, 34, 44, 52
  )

  private val ForbiddenChars = Set('!', '\'', '(', ')', '*')

  def extractKeyFromUrl(url: String): Option[String] =
    val trimmed = Option(url).map(_.trim).getOrElse("")
    if trimmed.isEmpty then None
    else
      val fileName = trimmed.split('/').lastOption.getOrElse("")
      val stem = fileName.takeWhile(c => c != '.' && c != '?')
      Option.when(stem.nonEmpty)(stem)

  def deriveMixinKey(imgKey: String, subKey: String): String =
    val raw = imgKey + subKey
    val sb = new StringBuilder(32)
    var i = 0
    while i < MixinKeyEncTab.length && sb.length < 32 do
      val idx = MixinKeyEncTab(i)
      if idx >= 0 && idx < raw.length then sb.append(raw.charAt(idx))
      i += 1
    sb.toString

  def rfc3986Encode(value: String): String =
    URLEncoder
      .encode(value, UTF_8)
      .replace("+", "%20")
      .replace("*", "%2A")
      .replace("%7E", "~")

  def md5Hex(text: String): String =
    val digest = MessageDigest.getInstance("MD5").digest(text.getBytes(UTF_8))
    val sb = new StringBuilder(32)
    var i = 0
    while i < digest.length do
      sb.append(f"${digest(i) & 0xff}%02x")
      i += 1
    sb.toString

  def signQuery(params: Map[String, String], mixinKey: String, wtsEpochSec: Long): Vector[(String, String)] =
    val sanitized = params.map { (k, v) =>
      k -> v.filterNot(ForbiddenChars.contains)
    } + ("wts" -> wtsEpochSec.toString)
    val sorted = sanitized.toVector.sortBy(_._1)
    val canonical = sorted.map((k, v) => s"${rfc3986Encode(k)}=${rfc3986Encode(v)}").mkString("&")
    val wRid = md5Hex(canonical + mixinKey)
    sorted :+ ("w_rid" -> wRid)

/** Reads and decrypts Linux Chromium cookies (`Default/Cookies`) without launching Chrome. */
private[bilibili] final class BilibiliCookieStore(grootHome: Path):
  import BilibiliCookieStore.*

  private final case class CacheKey(
      path: Path,
      mtimeMs: Long,
      size: Long,
      walMtimeMs: Long,
      walSize: Long
  )

  private val lock = new Object()
  @volatile private var cached: Option[(CacheKey, Map[String, String])] = None

  def resolveCookiesPath(cfg: BilibiliConfig): Path =
    val userHome = System.getProperty("user.home", "")
    Option(cfg.cookiesDbPath).map(_.trim).filter(_.nonEmpty) match
      case Some("~") => Path.of(userHome).toAbsolutePath.normalize()
      case Some(p) if p.startsWith("~/") =>
        Path.of(userHome, p.drop(2)).toAbsolutePath.normalize()
      case Some(p) =>
        val raw = Path.of(p)
        (if raw.isAbsolute then raw else grootHome.resolve(raw)).toAbsolutePath.normalize()
      case None =>
        val profileDir = grootHome.resolve("chrome").resolve("instances").resolve(cfg.chromeInstance).resolve("profile")
        val defaultCookies = profileDir.resolve("Default").resolve("Cookies")
        val flatCookies = profileDir.resolve("Cookies")
        if Files.isRegularFile(defaultCookies) then defaultCookies.toAbsolutePath.normalize()
        else if Files.isRegularFile(flatCookies) then flatCookies.toAbsolutePath.normalize()
        else defaultCookies.toAbsolutePath.normalize()

  def loadCookies(cfg: BilibiliConfig): IO[Map[String, String]] = IO.blocking {
    val dbPath = resolveCookiesPath(cfg)
    if !Files.isRegularFile(dbPath) then Map.empty
    else
      val walPath = dbPath.resolveSibling(dbPath.getFileName.toString + "-wal")
      val key = CacheKey(
        path = dbPath,
        mtimeMs = safeMtime(dbPath),
        size = safeSize(dbPath),
        walMtimeMs = safeMtime(walPath),
        walSize = safeSize(walPath)
      )
      cached match
        case Some((k, map)) if k == key => map
        case _ =>
          lock.synchronized {
            cached match
              case Some((k, map)) if k == key => map
              case _ =>
                val loaded = readSqliteSnapshot(dbPath, walPath)
                cached = Some((key, loaded))
                loaded
          }
  }

object BilibiliCookieStore:
  // Chromium Linux OSCrypt v10 fallback key: PBKDF2-HMAC-SHA1("peanuts", "saltysalt", iterations=1, 16 bytes)
  private lazy val LinuxV10Key: SecretKeySpec =
    val factory = SecretKeyFactory.getInstance("PBKDF2WithHmacSHA1")
    val spec = new PBEKeySpec("peanuts".toCharArray, "saltysalt".getBytes(UTF_8), 1, 128)
    val bytes = factory.generateSecret(spec).getEncoded
    new SecretKeySpec(bytes, "AES")

  private val SpaceIvBytes: Array[Byte] = Array.fill[Byte](16)(' '.toByte)

  def hasLogin(cookies: Map[String, String]): Boolean =
    cookies.get("SESSDATA").exists(_.trim.nonEmpty)

  def formatCookieHeader(cookies: Map[String, String]): Option[String] =
    val pairs = cookies.toVector
      .sortBy(_._1)
      .flatMap { (name, value) =>
        val cleanName = sanitizeCookieToken(name)
        val cleanVal = sanitizeCookieValue(value)
        Option.when(cleanName.nonEmpty && cleanVal.nonEmpty)(s"$cleanName=$cleanVal")
      }
    Option.when(pairs.nonEmpty)(pairs.mkString("; "))

  private[bilibili] def decryptLinuxV10Value(
      encrypted: Array[Byte],
      hostKey: String,
      metaVersion: Int
  ): Option[String] =
    if encrypted == null || encrypted.length <= 3 then None
    else if encrypted(0) == 'v'.toByte && encrypted(1) == '1'.toByte && encrypted(2) == '0'.toByte then
      try
        val cipher = Cipher.getInstance("AES/CBC/PKCS5Padding")
        cipher.init(Cipher.DECRYPT_MODE, LinuxV10Key, new IvParameterSpec(SpaceIvBytes))
        val plain = cipher.doFinal(encrypted, 3, encrypted.length - 3)
        val payload = stripDomainDigestIfPresent(plain, hostKey, metaVersion)
        Some(new String(payload, UTF_8))
      catch case _: Throwable => None
    else None

  private[bilibili] def encryptLinuxV10ForTest(
      plaintext: String,
      hostKey: String,
      includeDomainDigest: Boolean = true
  ): Array[Byte] =
    val valueBytes = plaintext.getBytes(UTF_8)
    val raw =
      if includeDomainDigest then MessageDigest.getInstance("SHA-256").digest(hostKey.getBytes(UTF_8)) ++ valueBytes
      else valueBytes
    val cipher = Cipher.getInstance("AES/CBC/PKCS5Padding")
    cipher.init(Cipher.ENCRYPT_MODE, LinuxV10Key, new IvParameterSpec(SpaceIvBytes))
    "v10".getBytes(UTF_8) ++ cipher.doFinal(raw)

  private def stripDomainDigestIfPresent(plain: Array[Byte], hostKey: String, metaVersion: Int): Array[Byte] =
    if plain.length >= 32 then
      val hostDigest = MessageDigest.getInstance("SHA-256").digest(hostKey.getBytes(UTF_8))
      if Arrays.equals(Arrays.copyOfRange(plain, 0, 32), hostDigest) || metaVersion >= 24 then
        Arrays.copyOfRange(plain, 32, plain.length)
      else plain
    else plain

  private def readSqliteSnapshot(dbPath: Path, walPath: Path): Map[String, String] =
    Class.forName("org.sqlite.JDBC")
    val tmpDir = Files.createTempDirectory("groot-bili-cookies-")
    val snapDb = tmpDir.resolve("Cookies")
    val snapWal = tmpDir.resolve("Cookies-wal")
    try
      Files.copy(dbPath, snapDb, StandardCopyOption.REPLACE_EXISTING)
      if Files.isRegularFile(walPath) then
        try Files.copy(walPath, snapWal, StandardCopyOption.REPLACE_EXISTING)
        catch case _: Throwable => ()
      Using.resource(DriverManager.getConnection(s"jdbc:sqlite:${snapDb.toString}")) { conn =>
        val metaVersion =
          try
            Using.resource(conn.prepareStatement("SELECT value FROM meta WHERE key = 'version'")) { ps =>
              Using.resource(ps.executeQuery()) { rs =>
                if rs.next() then Option(rs.getString(1)).flatMap(_.trim.toIntOption).getOrElse(0) else 0
              }
            }
          catch case _: Throwable => 0

        val sql =
          "SELECT host_key, name, value, encrypted_value FROM cookies " +
            "WHERE host_key = 'bilibili.com' OR host_key LIKE '%.bilibili.com' " +
            "ORDER BY LENGTH(host_key) ASC"
        Using.resource(conn.prepareStatement(sql)) { ps =>
          Using.resource(ps.executeQuery()) { rs =>
            val acc = scala.collection.mutable.Map.empty[String, String]
            while rs.next() do
              val host = Option(rs.getString(1)).getOrElse("")
              val name = Option(rs.getString(2)).map(_.trim).getOrElse("")
              val plainVal = Option(rs.getString(3)).getOrElse("")
              val encBytes = rs.getBytes(4)
              if name.nonEmpty then
                val resolvedOpt =
                  if plainVal.nonEmpty then Some(plainVal)
                  else decryptLinuxV10Value(encBytes, host, metaVersion)
                resolvedOpt.map(sanitizeCookieValue).filter(_.nonEmpty).foreach { v =>
                  acc.put(name, v)
                }
            acc.toMap
          }
        }
      }
    catch case _: Throwable => Map.empty
    finally
      try Files.deleteIfExists(Path.of(snapDb.toString + "-shm")) catch case _: Throwable => ()
      try Files.deleteIfExists(snapWal) catch case _: Throwable => ()
      try Files.deleteIfExists(snapDb) catch case _: Throwable => ()
      try Files.deleteIfExists(tmpDir) catch case _: Throwable => ()

  private def sanitizeCookieToken(s: String): String =
    Option(s).getOrElse("").trim.filter(c => c > ' ' && c < 127 && c != ';' && c != '=')

  private def sanitizeCookieValue(s: String): String =
    Option(s).getOrElse("").trim.filter(c => c >= ' ' && c != '\r' && c != '\n' && c != '\u0000' && c != ';')

  private def safeMtime(p: Path): Long =
    try if Files.isRegularFile(p) then Files.getLastModifiedTime(p).toMillis else -1L
    catch case _: Throwable => -1L

  private def safeSize(p: Path): Long =
    try if Files.isRegularFile(p) then Files.size(p) else -1L
    catch case _: Throwable => -1L
