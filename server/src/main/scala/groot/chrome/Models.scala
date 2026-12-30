package groot.chrome

import framework.model.JsonModel
import framework.validation.*
import io.circe.Json

final case class ChromeConfig(
    @contract[String](s => !s.contains('\u0000') && (s.isEmpty || s.trim.nonEmpty), "must not be blank or contain NUL")
    home: String = "",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    binary: String = "",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    display: String = "",
    @contract[String](s => !s.contains('\u0000'), "must not contain NUL")
    waylandDisplay: String = "",
    @httpUrl versionsUrl: String =
      "https://googlechromelabs.github.io/chrome-for-testing/last-known-good-versions-with-downloads.json",
    @range(1, 120000) defaultTimeoutMs: Int = 30000
) derives JsonModel, Validator

final case class ChromeUpgradeResult(
    channel: String,
    version: String,
    previousVersion: Option[String],
    upgraded: Boolean,
    binaryPath: String,
    downloadUrl: String
) derives JsonModel

final case class ChromeFailure(code: String, message: String) extends RuntimeException(message)

case class ChromeInstance(instanceName: String, status: String, kiosk: Boolean, headless: Boolean,
    pid: Option[Long], profilePath: String, extraArgs: Vector[String] = Vector.empty,
    windowClass: Option[String] = None) derives JsonModel
case class ChromeTab(tabName: String, targetId: String, url: String, title: String) derives JsonModel
case class PageInfo(url: String, title: String) derives JsonModel
case class SnapshotNode(ref: Option[String], frameId: String, role: String, name: String,
    value: Option[Json], depth: Int, parentRef: Option[String], nodeType: Option[Int],
    tagName: Option[String], clickable: Boolean) derives JsonModel
case class PageSnapshot(url: String, title: String, nodes: Vector[SnapshotNode], truncated: Boolean,
    text: Option[String] = None) derives JsonModel
case class Screenshot(path: String, mimeType: String, width: Int, height: Int) derives JsonModel
case class ChromeCookie(name: String, value: String, domain: String, path: String, expires: Double,
    httpOnly: Boolean, secure: Boolean, sameSite: Option[String], partitionKey: Option[Json]) derives JsonModel

private[chrome] case class SavedInstance(instanceName: String, kiosk: Boolean, headless: Boolean,
    pid: Option[Long] = None, startedAt: Option[String] = None, tabs: Map[String, String] = Map.empty,
    extraArgs: Vector[String] = Vector.empty) derives JsonModel

private[chrome] object ChromeJson:
  def str(value: String): Json = Json.fromString(value)
  def obj(values: (String, Json)*): Json = Json.obj(values*)
  def text(json: Json, name: String): String = json.hcursor.get[String](name).getOrElse("")
  def array(json: Json, name: String): Vector[Json] = json.hcursor.get[Vector[Json]](name).getOrElse(Vector.empty)
  def field(json: Json, name: String): Json = json.hcursor.downField(name).focus.getOrElse(Json.Null)
  def flag(json: Json, name: String): Boolean = json.hcursor.get[Boolean](name).getOrElse(false)

private[chrome] object ChromeValidation:
  val NamePattern = "^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$"
  def name(value: String): Unit =
    if !value.matches(NamePattern) then
      throw ChromeFailure("invalid_chrome", "Names must contain 1–64 ASCII letters, digits, dots, underscores or hyphens, starting with a letter or digit")
  def isValidExtraArgs(values: Seq[String]): Boolean =
    values.size <= 128 && values.map(_.length.toLong).sum <= 65536 && values.forall { value =>
      value.length <= 4096 && !value.contains('\u0000') && value.matches("(?s)--[A-Za-z0-9][A-Za-z0-9-]*(=.*)?") && {
        val flag = value.takeWhile(_ != '=')
        !Set("--user-data-dir", "--headless", "--kiosk")(flag) && !flag.startsWith("--remote-debugging-")
      }
    }
  def extraArgs(values: Vector[String]): Unit =
    if values.size > 128 || values.map(_.length.toLong).sum > 65536 then
      throw ChromeFailure("invalid_chrome", "extraArgs exceeds 128 arguments or 65536 characters")
    values.foreach { value =>
      if value.length > 4096 || value.contains('\u0000') || !value.matches("(?s)--[A-Za-z0-9][A-Za-z0-9-]*(=.*)?") then
        throw ChromeFailure("invalid_chrome", "Each extraArgs entry must be --flag or --flag=value, at most 4096 characters")
      val flag = value.takeWhile(_ != '=')
      if Set("--user-data-dir", "--headless", "--kiosk")(flag) || flag.startsWith("--remote-debugging-") then
        throw ChromeFailure("invalid_chrome", s"$flag is managed by the Chrome service; use the instance mode parameters for headless/kiosk")
    }
  def domain(value: String): String =
    val normalized = try java.net.IDN.toASCII(value.stripPrefix(".").stripSuffix(".")).toLowerCase(java.util.Locale.ROOT)
      catch case _: IllegalArgumentException => throw ChromeFailure("invalid_chrome", "domain must be a valid hostname")
    if normalized.isEmpty || normalized.length > 253 || normalized.split("\\.", -1).exists(part =>
        part.isEmpty || part.length > 63 || !part.matches("[a-z0-9](?:[a-z0-9-]*[a-z0-9])?")) then
      throw ChromeFailure("invalid_chrome", "domain must be a hostname, without a scheme, port or path")
    normalized
  def matchesDomain(cookie: String, requested: String): Boolean =
    val host = cookie.stripPrefix(".").toLowerCase(java.util.Locale.ROOT)
    host == requested || host.endsWith("." + requested)
