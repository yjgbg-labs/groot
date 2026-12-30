package groot.chrome

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import framework.model.JsonModel
import io.circe.parser.parse
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.channels.FileChannel
import java.nio.file.{Files, LinkOption, Path, StandardCopyOption, StandardOpenOption}
import java.nio.file.attribute.PosixFilePermissions
import java.util.{Locale, UUID}
import java.util.zip.ZipInputStream
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Using

private[chrome] final class ChromeStore(val home: Path):
  def runtimeDir: Path = home.resolve("runtime")
  def managedBinary: Option[String] =
    val (_, _, exeRel) = ChromeStore.detectCftPlatformOpt.getOrElse(("linux64", "chrome-linux64", "chrome"))
    val candidate = runtimeDir.resolve("current").resolve(exeRel)
    Option.when(Files.isExecutable(candidate))(candidate.toString)
  def managedVersion: Option[String] =
    val current = runtimeDir.resolve("current")
    if Files.isSymbolicLink(current) && managedBinary.nonEmpty then
      Option(Files.readSymbolicLink(current).getFileName).map(_.toString).filter(_.nonEmpty)
    else None
  def directory(name: String): Path =
    ChromeValidation.name(name)
    home.resolve("instances").resolve(name)
  def profile(name: String): Path = directory(name).resolve("profile")
  def prepare(name: String): IO[Unit] = IO.blocking {
    val dir = directory(name)
    if Files.isSymbolicLink(dir) || Files.isSymbolicLink(profile(name)) then
      throw ChromeFailure("chrome_conflict", "Instance and profile directories must not be symbolic links")
    Files.createDirectories(profile(name))
    Files.setPosixFilePermissions(dir, PosixFilePermissions.fromString("rwx------"))
  }
  def save(value: SavedInstance): IO[Unit] = IO.blocking {
    val temporary = Files.createTempFile(directory(value.instanceName), ".instance-", ".json")
    try
      Files.writeString(temporary, JsonModel[SavedInstance].encoder(value).noSpaces)
      Files.move(temporary, directory(value.instanceName).resolve("instance.json"),
        StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    finally Files.deleteIfExists(temporary)
    ()
  }
  def load: IO[Vector[SavedInstance]] = IO.blocking {
    Using.resource(Files.list(home.resolve("instances"))) { paths => paths.iterator().asScala.toVector
      .filter(path => Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) && Files.isRegularFile(path.resolve("instance.json")))
      .map { path =>
        val state = parse(Files.readString(path.resolve("instance.json")))
          .flatMap(JsonModel[SavedInstance].decoder.decodeJson).fold(throw _, identity)
        if directory(state.instanceName) != path then throw ChromeFailure("chrome_conflict", s"Invalid instance metadata: $path")
        state
      }
    }
  }
  def remove(name: String): IO[Unit] = IO.blocking {
    val dir = directory(name)
    if Files.exists(dir, LinkOption.NOFOLLOW_LINKS) then
      Using.resource(Files.walk(dir))(_.iterator().asScala.toVector.reverse.foreach(Files.delete))
  }
  def endpoint(name: String, process: ProcessHandle): IO[URI] =
    def poll: IO[URI] = IO.blocking {
      if !process.isAlive then throw ChromeFailure("chrome_start_failed", s"Chromium exited; see ${directory(name).resolve("chrome.log")}")
      val path = profile(name).resolve("DevToolsActivePort")
      if !Files.exists(path) then None
      else
        val lines = Files.readAllLines(path).asScala
        if lines.size < 2 then None
        else
          val port = lines(0).toInt
          if port < 1 || port > 65535 || !lines(1).matches("/devtools/browser/[A-Za-z0-9-]+") then
            throw ChromeFailure("chrome_start_failed", "Invalid Chrome debugging endpoint")
          Some(URI.create(s"ws://127.0.0.1:$port${lines(1)}"))
    }.flatMap(_.fold(IO.sleep(100.millis) *> poll)(IO.pure))
    poll.timeoutTo(20.seconds, IO.raiseError(ChromeFailure("chrome_timeout", s"Chromium startup timed out; see ${directory(name).resolve("chrome.log")}")))

  def owned(value: SavedInstance): Option[ProcessHandle] = for
    pid <- value.pid
    process <- ProcessHandle.of(pid).toScala.filter(_.isAlive)
    started <- process.info().startInstant().toScala
    if value.startedAt.contains(started.toString)
    expected = s"--user-data-dir=${profile(value.instanceName)}"
    // Chromium's process-title rewrite can collapse argv into a single string.
    if process.info().arguments().toScala.exists(_.contains(expected)) || {
      try (" " + Files.readString(Path.of(s"/proc/$pid/cmdline")).replace('\u0000', ' ') + " ").contains(" " + expected + " ")
      catch case _: java.io.IOException => false
    }
  yield process

private[chrome] object ChromeStore:
  def resolveHome(configured: String = "", grootHome: Path = groot.core.config.ApplicationConfig.defaultHome): Path =
    val userHome = System.getProperty("user.home")
    Option(configured).map(_.trim).filter(_.nonEmpty) match
      case Some("~")                    => Path.of(userHome).toAbsolutePath.normalize()
      case Some(p) if p.startsWith("~/") => Path.of(userHome, p.drop(2)).toAbsolutePath.normalize()
      case Some(p)                      =>
        val path = Path.of(p)
        (if path.isAbsolute then path else grootHome.resolve(path)).toAbsolutePath.normalize()
      case None                         => grootHome.resolve("chrome").toAbsolutePath.normalize()

  def defaultHome: Path = resolveHome()
  def resource(home: Path): Resource[IO, ChromeStore] =
    Resource.eval(IO.blocking {
      Files.createDirectories(home.resolve("instances"))
      Files.createDirectories(home.resolve("screenshots"))
      Files.setPosixFilePermissions(home, PosixFilePermissions.fromString("rwx------"))
    }) *> groot.core.config.FileLock.exclusive(
      home.resolve("serve.lock"),
      ChromeFailure("chrome_conflict", s"Another Chrome service owns $home")
    ).as(new ChromeStore(home))

  def binary: String =
    Vector("/usr/bin/google-chrome", "/usr/bin/google-chrome-stable", "/snap/bin/chromium", "/usr/bin/chromium", "/usr/bin/chromium-browser")
      .find(path => Files.isExecutable(Path.of(path)))
      .getOrElse(throw ChromeFailure("chrome_unavailable", "Install Chromium, run 'groot chrome upgrade', or configure chrome.binary in application.conf"))

  private[chrome] def detectCftPlatformOpt: Option[(String, String, String)] =
    val os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT)
    val arch = System.getProperty("os.arch", "").toLowerCase(Locale.ROOT)
    if os.contains("linux") && (arch == "amd64" || arch == "x86_64") then
      Some(("linux64", "chrome-linux64", "chrome"))
    else if os.contains("mac") && (arch == "aarch64" || arch == "arm64") then
      Some(("mac-arm64", "chrome-mac-arm64", "Google Chrome for Testing.app/Contents/MacOS/Google Chrome for Testing"))
    else if os.contains("mac") && (arch == "x86_64" || arch == "amd64") then
      Some(("mac-x64", "chrome-mac-x64", "Google Chrome for Testing.app/Contents/MacOS/Google Chrome for Testing"))
    else None

  private def normalizeChannel(raw: String): String =
    Option(raw).map(_.trim.toLowerCase(Locale.ROOT)).getOrElse("stable") match
      case "" | "stable" => "Stable"
      case "beta"        => "Beta"
      case "dev"         => "Dev"
      case "canary"      => "Canary"
      case _             => throw ChromeFailure("invalid_chrome", "channel must be one of: Stable, Beta, Dev, Canary")

  private def deleteTree(root: Path): Unit =
    if Files.exists(root, LinkOption.NOFOLLOW_LINKS) then
      Using.resource(Files.walk(root))(_.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists))

  private def isExecutableMagic(header: Array[Byte], count: Int): Boolean =
    (count >= 4 && header(0) == 0x7f.toByte && header(1) == 'E'.toByte && header(2) == 'L'.toByte && header(3) == 'F'.toByte) ||
      (count >= 2 && header(0) == '#'.toByte && header(1) == '!'.toByte)

  def upgrade(client: HttpClient, store: ChromeStore, versionsUrl: String, channel: String, force: Boolean,
      canPruneOld: => Boolean): IO[ChromeUpgradeResult] =
    val normalizedChannel = normalizeChannel(channel)
    val (platform, archivePrefix, exeRel) = detectCftPlatformOpt.getOrElse(
      throw ChromeFailure("chrome_unavailable", s"Chrome for Testing is unsupported on ${System.getProperty("os.name")}/${System.getProperty("os.arch")}")
    )
    def sendGetFollowingRedirects[T](
        uri: URI,
        timeout: java.time.Duration,
        handler: HttpResponse.BodyHandler[T],
        remaining: Int = 5
    ): HttpResponse[T] =
      val req = HttpRequest.newBuilder(uri).timeout(timeout).GET().build()
      val res = client.send(req, handler)
      val loc = res.headers().firstValue("Location").orElse("")
      if remaining > 0 && Set(301, 302, 303, 307, 308).contains(res.statusCode()) && loc.nonEmpty then
        sendGetFollowingRedirects(uri.resolve(loc), timeout, handler, remaining - 1)
      else res

    IO.blocking {
      val metaRes =
        try sendGetFollowingRedirects(URI.create(versionsUrl), java.time.Duration.ofSeconds(30), HttpResponse.BodyHandlers.ofString())
        catch
          case e: java.net.http.HttpTimeoutException =>
            throw ChromeFailure("chrome_timeout", s"Timed out fetching Chrome for Testing metadata: ${e.getMessage}")
          case e: Throwable =>
            throw ChromeFailure("chrome_upgrade_failed", s"Failed to fetch Chrome for Testing metadata: ${e.getMessage}")
      if metaRes.statusCode() != 200 then
        throw ChromeFailure("chrome_upgrade_failed", s"Failed to fetch Chrome for Testing metadata: HTTP ${metaRes.statusCode()}")
      val json = parse(metaRes.body()).fold(e => throw ChromeFailure("chrome_upgrade_failed", s"Invalid metadata JSON: ${e.getMessage}"), identity)
      val chCursor = json.hcursor.downField("channels").downField(normalizedChannel)
      val targetVersion = chCursor.get[String]("version").toOption.map(_.trim).filter(_.matches("[0-9]+(?:\\.[0-9]+){2,4}"))
        .getOrElse(throw ChromeFailure("chrome_upgrade_failed", s"Missing valid version for channel $normalizedChannel"))
      val downloads = chCursor.downField("downloads").downField("chrome").as[Vector[io.circe.Json]].getOrElse(Vector.empty)
      val downloadUrl = downloads.find(_.hcursor.get[String]("platform").toOption.contains(platform))
        .flatMap(_.hcursor.get[String]("url").toOption.map(_.trim).filter(_.nonEmpty))
        .getOrElse(throw ChromeFailure("chrome_upgrade_failed", s"No Chrome for Testing download found for platform $platform"))

      val previous = store.managedVersion
      val runtime = store.runtimeDir
      val versionsDir = runtime.resolve("versions")
      val currentLink = runtime.resolve("current")
      if !force && previous.contains(targetVersion) && store.managedBinary.nonEmpty then
        ChromeUpgradeResult(normalizedChannel, targetVersion, previous, upgraded = false,
          currentLink.resolve(exeRel).toString, downloadUrl)
      else
        Files.createDirectories(versionsDir)
        val tempZip = Files.createTempFile(runtime, ".chrome-download-", ".zip")
        val tempExtract = Files.createTempDirectory(runtime, s".extract-$targetVersion-")
        var staleBackup: Option[Path] = None
        try
          val dlRes =
            try sendGetFollowingRedirects(URI.create(downloadUrl), java.time.Duration.ofMinutes(5), HttpResponse.BodyHandlers.ofFile(tempZip))
            catch
              case e: java.net.http.HttpTimeoutException =>
                throw ChromeFailure("chrome_timeout", s"Timed out downloading Chrome archive: ${e.getMessage}")
              case e: Throwable =>
                throw ChromeFailure("chrome_upgrade_failed", s"Failed to download Chrome archive: ${e.getMessage}")
          if dlRes.statusCode() != 200 then
            throw ChromeFailure("chrome_upgrade_failed", s"Failed to download Chrome archive: HTTP ${dlRes.statusCode()}")

          val execPerms = PosixFilePermissions.fromString("rwxr-xr-x")
          val filePerms = PosixFilePermissions.fromString("rw-r--r--")
          val prefixSlash = archivePrefix + "/"
          Using.resource(new ZipInputStream(Files.newInputStream(tempZip))) { zis =>
            val buf = new Array[Byte](65536)
            var entry = zis.getNextEntry
            while entry != null do
              val rawName = entry.getName.replace('\\', '/')
              val rel = if rawName.startsWith(prefixSlash) then rawName.substring(prefixSlash.length)
                else if rawName == archivePrefix then ""
                else rawName
              if rel.nonEmpty then
                val dest = tempExtract.resolve(rel).normalize()
                if !dest.startsWith(tempExtract) then
                  throw ChromeFailure("chrome_upgrade_failed", s"Unsafe zip entry path: $rawName")
                if entry.isDirectory then Files.createDirectories(dest)
                else
                  Option(dest.getParent).foreach(Files.createDirectories(_))
                  val header = new Array[Byte](4)
                  var headerLen = 0
                  Using.resource(Files.newOutputStream(dest, StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING)) { out =>
                    var n = zis.read(buf)
                    while n > 0 do
                      if headerLen < 4 then
                        val copy = math.min(4 - headerLen, n)
                        System.arraycopy(buf, 0, header, headerLen, copy)
                        headerLen += copy
                      out.write(buf, 0, n)
                      n = zis.read(buf)
                  }
                  val executableEntry = rel == exeRel || isExecutableMagic(header, headerLen)
                  Files.setPosixFilePermissions(dest, if executableEntry then execPerms else filePerms)
              zis.closeEntry()
              entry = zis.getNextEntry
          }

          val extractedBin = tempExtract.resolve(exeRel)
          if !Files.isExecutable(extractedBin) then
            throw ChromeFailure("chrome_upgrade_failed", s"Extracted archive does not contain executable $exeRel")

          val finalDir = versionsDir.resolve(targetVersion)
          if Files.exists(finalDir, LinkOption.NOFOLLOW_LINKS) then
            val backup = runtime.resolve(s".old-$targetVersion-${UUID.randomUUID()}")
            Files.move(finalDir, backup, StandardCopyOption.ATOMIC_MOVE)
            staleBackup = Some(backup)
          Files.move(tempExtract, finalDir, StandardCopyOption.ATOMIC_MOVE)

          val tmpLink = runtime.resolve(s".current-${UUID.randomUUID()}")
          try
            Files.createSymbolicLink(tmpLink, Path.of("versions").resolve(targetVersion))
            Files.move(tmpLink, currentLink, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
          finally Files.deleteIfExists(tmpLink)

          if canPruneOld then
            staleBackup.foreach(deleteTree)
            Using.resource(Files.list(versionsDir)) { stream =>
              stream.iterator().asScala.toVector
                .filter(_.getFileName.toString != targetVersion)
                .foreach(deleteTree)
            }
            Using.resource(Files.list(runtime)) { stream =>
              stream.iterator().asScala.toVector
                .filter(_.getFileName.toString.startsWith(".old-"))
                .foreach(deleteTree)
            }

          ChromeUpgradeResult(normalizedChannel, targetVersion, previous, upgraded = true,
            currentLink.resolve(exeRel).toString, downloadUrl)
        finally
          Files.deleteIfExists(tempZip)
          deleteTree(tempExtract)
    }

  private[chrome] def needsNoSandbox(executable: String): Boolean =
    try
      val realExe = Path.of(executable).toRealPath()
      val sandbox = Option(realExe.getParent).map(_.resolve("chrome_sandbox"))
      sandbox.exists { sb =>
        Files.exists(sb) && {
          val setuidRoot =
            try
              val uid = Files.getAttribute(sb, "unix:uid").asInstanceOf[Int]
              val mode = Files.getAttribute(sb, "unix:mode").asInstanceOf[Int]
              uid == 0 && (mode & 0x800) != 0
            catch case _: Throwable => false
          val usernsRestricted =
            try
              val p = Path.of("/proc/sys/kernel/apparmor_restrict_unprivileged_userns")
              Files.isReadable(p) && Files.readString(p).trim == "1"
            catch case _: Throwable => false
          !setuidRoot && usernsRestricted
        }
      }
    catch case _: Throwable => false

  def effectiveWindowClass(state: SavedInstance): Option[String] =
    if state.headless then None
    else
      val custom = state.extraArgs.collectFirst {
        case arg if arg.startsWith("--class=") && arg.length > "--class=".length =>
          arg.substring("--class=".length)
      }
      Some(custom.getOrElse(s"groot-chrome-${state.instanceName}"))

  def launch(executable: String, store: ChromeStore, state: SavedInstance, cfg: ChromeConfig = ChromeConfig()): IO[ProcessHandle] = IO.blocking {
    ChromeValidation.extraArgs(state.extraArgs)
    val profile = store.profile(state.instanceName)
    Files.deleteIfExists(profile.resolve("DevToolsActivePort"))
    val sandboxArg =
      if !state.extraArgs.contains("--no-sandbox") && needsNoSandbox(executable) then Vector("--no-sandbox")
      else Vector.empty
    val infobarArgs =
      (if state.extraArgs.contains("--disable-infobars") then Vector.empty else Vector("--disable-infobars")) ++
        (if state.extraArgs.contains("--test-type") then Vector.empty else Vector("--test-type")) ++
        (if state.extraArgs.exists(a => a == "--simulate-outdated-no-au" || a.startsWith("--simulate-outdated-no-au=")) then Vector.empty
         else Vector("--simulate-outdated-no-au=Tue, 31 Dec 2099 23:59:59 GMT"))
    val headedDefaults =
      if state.headless then Vector.empty
      else
        val classArg =
          if state.extraArgs.exists(a => a == "--class" || a.startsWith("--class=")) then Vector.empty
          else Vector(s"--class=groot-chrome-${state.instanceName}")
        val occludedArg =
          if state.extraArgs.contains("--disable-backgrounding-occluded-windows") then Vector.empty
          else Vector("--disable-backgrounding-occluded-windows")
        classArg ++ occludedArg
    val baseArgs = Vector(s"--user-data-dir=$profile", "--remote-debugging-address=127.0.0.1", "--remote-debugging-port=0",
      "--no-first-run", "--no-default-browser-check", "--disable-session-crashed-bubble", "--window-size=1280,800") ++
      infobarArgs ++ sandboxArg ++ headedDefaults ++
      (if state.headless then Vector("--headless=new") else if state.kiosk then Vector("--kiosk") else Vector.empty) ++
      state.extraArgs ++ Vector("about:blank")
    val builder = new ProcessBuilder().redirectErrorStream(true)
      .redirectOutput(ProcessBuilder.Redirect.appendTo(store.directory(state.instanceName).resolve("chrome.log").toFile))
    if !state.headless then
      val env = builder.environment()
      def cfgOption(value: String, platform: String) = Option(value).map(_.trim).filter(_.nonEmpty).map(platform -> _)
      def envOption(key: String, platform: String) = sys.env.get(key).filter(_.nonEmpty).map(platform -> _)
      val runtimeDirs = sys.env.get("XDG_RUNTIME_DIR").map(Path.of(_)).toVector ++ groot.sway.SwayIpc.resolveRuntimeDir().toVector
      val chosen = cfgOption(cfg.waylandDisplay, "wayland").orElse(cfgOption(cfg.display, "x11"))
        .orElse(envOption("DISPLAY", "x11")).orElse(envOption("WAYLAND_DISPLAY", "wayland"))
        .orElse(Option.when(Files.exists(Path.of("/tmp/.X11-unix/X0")))(("x11", ":0")))
        .orElse(runtimeDirs.distinct.collectFirst(Function.unlift { dir =>
          if Files.isDirectory(dir) then
            Using.resource(Files.list(dir))(_.iterator().asScala.map(_.getFileName.toString)
              .filter(_.matches("wayland-[0-9]+")).toVector.sorted.headOption.map { wl =>
                env.put("XDG_RUNTIME_DIR", dir.toString)
                "wayland" -> wl
              })
          else None
        })).getOrElse(throw ChromeFailure("chrome_unavailable", "No graphical session found; use headless=true or configure chrome.display/chrome.waylandDisplay in application.conf"))
      env.put(if chosen._1 == "wayland" then "WAYLAND_DISPLAY" else "DISPLAY", chosen._2)
      val headedCmd = Vector(executable, s"--ozone-platform=${chosen._1}") ++ baseArgs
      builder.command(headedCmd.asJava)
    else
      builder.command((executable +: baseArgs).asJava)
    val process = builder.start()
    process.getOutputStream.close()
    process.toHandle
  }

  def terminate(process: ProcessHandle): IO[Unit] = IO.uncancelable { _ =>
    IO.blocking(Using.resource(process.descendants())(_.iterator().asScala.toVector) :+ process).flatMap { all =>
      IO.blocking(all.reverse.foreach(p => if p.isAlive then p.destroy())) *>
        IO.fromCompletableFuture(IO(process.onExit())).void.timeoutTo(3.seconds, IO.unit) *>
        IO.blocking(all.reverse.foreach(p => if p.isAlive then p.destroyForcibly())).void
    }
  }
