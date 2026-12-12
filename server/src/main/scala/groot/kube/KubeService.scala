package groot.kube

import cats.effect.{Deferred, FiberIO, IO, Ref, Resource}
import cats.syntax.all.*
import framework.validation.Contracts
import io.circe.Json
import java.io.{BufferedReader, InputStream, InputStreamReader}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import java.time.Instant
import java.util.UUID
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

final private case class ManagedPortForward(
    info: PortForwardInfo,
    process: Process,
    tempKubeconfig: Option[Path],
    monitor: Option[FiberIO[Unit]] = None
)

final class KubeService private (
    config: IO[KubeConfig],
    client: KubeClient,
    appEngine: KubeAppEngine,
    forwards: Ref[IO, Map[String, ManagedPortForward]]
):
  import KubeService.*

  def contexts: IO[Vector[KubeContextSummary]] =
    for
      cfg <- config
      parsed <- loadKubeconfig(cfg)
    yield parsed.contextSummaries

  def appList(context: Option[String], namespace: Option[String]): IO[Vector[KubeAppSummary]] =
    for
      cfg <- config
      parsed <- loadKubeconfig(cfg)
      resolved <- IO(parsed.resolve(context, cfg.defaultContext))
      appNs = namespace.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.appNamespace)
      apps <- appEngine.listApps(resolved, appNs, cfg)
    yield apps

  def diff(req: KubeManifestRequest): IO[KubeAppSyncResult] =
    for
      cfg <- config
      cleanApp <- validateAppName(req.app)
      docs <- IO(normalizeManifests(req.resources))
      parsed <- loadKubeconfig(cfg)
      resolved <- IO(parsed.resolve(req.context, cfg.defaultContext))
      appNs = req.namespace.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.appNamespace)
      res <- appEngine.diff(resolved, cleanApp, docs, appNs, req.diffMask, req.prune, cfg)
    yield res

  def sync(req: KubeManifestRequest): IO[KubeAppSyncResult] =
    for
      cfg <- config
      _ <- ensureWritable(cfg, "kube.app.sync")
      cleanApp <- validateAppName(req.app)
      docs <- IO(normalizeManifests(req.resources))
      parsed <- loadKubeconfig(cfg)
      resolved <- IO(parsed.resolve(req.context, cfg.defaultContext))
      appNs = req.namespace.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.appNamespace)
      res <- appEngine.sync(resolved, cleanApp, docs, appNs, req.diffMask, req.prune, req.waitReady, req.waitTimeout, cfg)
    yield res

  def status(app: String, context: Option[String], namespace: Option[String]): IO[KubeAppStatusResult] =
    for
      cfg <- config
      cleanApp <- validateAppName(app)
      parsed <- loadKubeconfig(cfg)
      resolved <- IO(parsed.resolve(context, cfg.defaultContext))
      appNs = namespace.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.appNamespace)
      res <- appEngine.status(resolved, cleanApp, appNs, cfg)
    yield res

  def delete(app: String, context: Option[String], namespace: Option[String]): IO[KubeAppDeleteResult] =
    for
      cfg <- config
      _ <- ensureWritable(cfg, "kube.app.delete")
      cleanApp <- validateAppName(app)
      parsed <- loadKubeconfig(cfg)
      resolved <- IO(parsed.resolve(context, cfg.defaultContext))
      appNs = namespace.map(_.trim).filter(_.nonEmpty).getOrElse(cfg.appNamespace)
      res <- appEngine.deleteApp(resolved, cleanApp, appNs, cfg)
    yield res

  def rest(req: KubeRestRequest): IO[KubeRestResponse] =
    for
      cfg <- config
      parsed <- loadKubeconfig(cfg)
      resolved <- IO(parsed.resolve(req.context, cfg.defaultContext))
      res <- client.rest(resolved, req, cfg)
    yield res

  def portForwardStart(req: PortForwardStartRequest): IO[PortForwardInfo] =
    for
      cfg <- config
      target <- IO {
        val t = Option(req.target).map(_.trim).getOrElse("")
        if t.isEmpty || t.exists(_.isWhitespace) then
          throw KubeFailure("invalid_kube", "Port-forward target must be a non-empty resource (e.g. svc/radicale or pod/redis-0)")
        t
      }
      ns <- IO {
        val n = Option(req.namespace).map(_.trim).filter(_.nonEmpty).getOrElse("default")
        if !NamePattern.matches(n) then
          throw KubeFailure("invalid_kube", s"Invalid Kubernetes namespace '$n'")
        n
      }
      _ <-
        if req.remotePort < 1 || req.remotePort > 65535 then
          IO.raiseError(KubeFailure("invalid_kube", s"remotePort must be between 1 and 65535, got ${req.remotePort}"))
        else IO.unit
      localPortReq = req.localPort.getOrElse(0)
      _ <-
        if localPortReq < 0 || localPortReq > 65535 then
          IO.raiseError(KubeFailure("invalid_kube", s"localPort must be between 0 and 65535, got $localPortReq"))
        else IO.unit
      addr <- IO {
        val a = Option(req.address).map(_.trim).filter(_.nonEmpty).getOrElse("127.0.0.1")
        if a.exists(_.isWhitespace) then
          throw KubeFailure("invalid_kube", s"Invalid bind address '$a'")
        a
      }
      activeCount <- forwards.get.map(_.values.count(_.info.alive))
      _ <-
        if activeCount >= cfg.maxPortForwards then
          IO.raiseError(KubeFailure("kube_limit", s"Active port-forwards limit reached (${cfg.maxPortForwards})"))
        else IO.unit
      parsed <- loadKubeconfig(cfg)
      resolved <- IO(parsed.resolve(req.context, cfg.defaultContext))
      kubectlCmd <- resolveKubectlCommand(cfg)
      kcTemp <- createKubeconfigForLongLived(resolved)
      kcPath = kcTemp.getOrElse(resolved.sourcePath.get)
      portSpec = s"$localPortReq:${req.remotePort}"
      cmd = kubectlCmd ++ Vector(
        "port-forward",
        "--kubeconfig", kcPath.toString,
        "--context", resolved.name,
        "-n", ns,
        "--address", addr,
        target,
        portSpec
      )
      startupTimeout = Contracts.parseDuration(cfg.portForwardStartupTimeout)
      info <- launchPortForward(
        cmd = cmd,
        tempKc = kcTemp,
        req = req,
        ns = ns,
        target = target,
        addr = addr,
        contextName = resolved.name,
        startupTimeout = startupTimeout
      )
    yield info

  def portForwardList(includeStopped: Boolean = false): IO[Vector[PortForwardInfo]] =
    forwards.modify { current =>
      val refreshed = current.map { case (id, m) =>
        val aliveNow = m.process.isAlive
        val updated =
          if !aliveNow && m.info.alive then
            m.copy(info = m.info.copy(alive = false, exitCode = safeExitCode(m.process)))
          else m
        id -> updated
      }
      val list = refreshed.values.map(_.info).filter(i => includeStopped || i.alive).toVector.sortBy(_.startedAt)
      (refreshed, list)
    }

  def portForwardStop(id: Option[String], all: Boolean): IO[PortForwardStopResult] =
    for
      targets <- forwards.modify { current =>
        if all then
          (Map.empty, current.values.toVector)
        else
          val key = id.map(_.trim).filter(_.nonEmpty).getOrElse(
            throw KubeFailure("invalid_kube", "Provide either 'id' or set 'all' to true")
          )
          current.get(key) match
            case Some(found) => (current - key, Vector(found))
            case None =>
              throw KubeFailure("kube_not_found", s"Port-forward '$key' not found")
      }
      _ <- targets.traverse_(stopManaged)
    yield PortForwardStopResult(stopped = targets.map(_.info.id))

  private[kube] def shutdownAll: IO[Unit] =
    forwards.getAndSet(Map.empty).flatMap(_.values.toVector.traverse_(stopManaged))

  private def stopManaged(m: ManagedPortForward): IO[Unit] =
    IO.blocking {
      try m.process.descendants().forEach(d => try d.destroy() catch case _: Throwable => ())
      catch case _: Throwable => ()
      if m.process.isAlive then
        m.process.destroy()
        if !m.process.waitFor(2, TimeUnit.SECONDS) then
          try m.process.descendants().forEach(d => try d.destroyForcibly() catch case _: Throwable => ())
          catch case _: Throwable => ()
          m.process.destroyForcibly()
          m.process.waitFor(2, TimeUnit.SECONDS)
      try m.process.getInputStream.close()
      catch case _: Throwable => ()
      try m.process.getErrorStream.close()
      catch case _: Throwable => ()
    }.attempt *>
      m.monitor.traverse_(_.cancel).attempt *>
      IO.blocking(m.tempKubeconfig.foreach(p => Files.deleteIfExists(p))).attempt.void

  private def launchPortForward(
      cmd: Vector[String],
      tempKc: Option[Path],
      req: PortForwardStartRequest,
      ns: String,
      target: String,
      addr: String,
      contextName: String,
      startupTimeout: FiniteDuration
  ): IO[PortForwardInfo] =
    for
      process <- IO.blocking {
        val pb = new ProcessBuilder(cmd.asJava)
        pb.redirectErrorStream(false)
        pb.start()
      }.onError(_ => IO.blocking(tempKc.foreach(Files.deleteIfExists)).attempt.void)
      ready <- Deferred[IO, Either[String, Int]]
      stderrBuf <- Ref.of[IO, Vector[String]](Vector.empty)
      stdoutFiber <- readLines(process.getInputStream) { line =>
        ForwardingRegex.findFirstMatchIn(line) match
          case Some(m) =>
            val boundPort = m.group(1).toIntOption.getOrElse(req.localPort.getOrElse(0))
            ready.complete(Right(boundPort)).void
          case None => IO.unit
      }.start
      stderrFiber <- readLines(process.getErrorStream) { line =>
        stderrBuf.update(lines => (lines :+ line).takeRight(40))
      }.start
      exitWatcher <- IO.blocking(process.waitFor()).flatMap { code =>
        stderrBuf.get.flatMap { errLines =>
          val errMsg = errLines.mkString("\n").trim
          ready.complete(Left(if errMsg.nonEmpty then errMsg else s"port-forward exited immediately with code $code")).void
        }
      }.start
      boundPort <- ready.get.timeoutTo(
        startupTimeout,
        stderrBuf.get.map(lines =>
          Left(s"Timed out after ${startupTimeout.toSeconds}s waiting for port-forward to bind" +
            (if lines.nonEmpty then s": ${lines.mkString("; ")}" else ""))
        )
      ).flatMap {
        case Right(p) => IO.pure(p)
        case Left(err) =>
          (stdoutFiber.cancel *> stderrFiber.cancel *> exitWatcher.cancel).attempt *>
            IO.blocking {
              if process.isAlive then
                process.destroyForcibly()
                process.waitFor(2, TimeUnit.SECONDS)
              tempKc.foreach(Files.deleteIfExists)
            }.attempt *>
            IO.raiseError(KubeFailure("kube_upstream", s"Failed to start port-forward for $ns/$target: $err"))
      }
      id = s"pf_${UUID.randomUUID().toString.take(8)}"
      info = PortForwardInfo(
        id = id,
        name = req.name.map(_.trim).filter(_.nonEmpty),
        context = Some(contextName),
        namespace = ns,
        target = target,
        address = addr,
        localPort = boundPort,
        remotePort = req.remotePort,
        pid = process.pid(),
        startedAt = Instant.now().toString,
        alive = true
      )
      monitor <- (exitWatcher.joinWithNever *> stderrBuf.get.flatMap { errLines =>
        val code = safeExitCode(process)
        val errMsg = Option(errLines.mkString("\n").trim).filter(_.nonEmpty)
        forwards.update { cur =>
          cur.get(id) match
            case Some(m) =>
              cur.updated(id, m.copy(info = m.info.copy(alive = false, exitCode = code, lastError = errMsg)))
            case None => cur
        } *> IO.blocking(tempKc.foreach(Files.deleteIfExists)).attempt.void
      }).guarantee((stdoutFiber.cancel *> stderrFiber.cancel).attempt.void).start
      _ <- forwards.update(_.updated(id, ManagedPortForward(info, process, tempKc, Some(monitor))))
    yield info

  private def loadKubeconfig(cfg: KubeConfig): IO[ParsedKubeconfig] =
    val explicitPaths = cfg.kubeconfig.split(java.io.File.pathSeparatorChar).map(_.trim).filter(_.nonEmpty).toVector
    IO.blocking {
      val existingExplicit = explicitPaths.map(expandHome).filter(Files.isRegularFile(_))
      if existingExplicit.nonEmpty then
        val parsed = existingExplicit.map { p =>
          KubeConfigParser.parse(Files.readString(p, UTF_8), Option(p.getParent), Some(p))
        }
        Right(KubeConfigParser.merge(parsed))
      else
        val fallbackCandidates = Vector(
          Path.of(sys.props("user.home"), ".kube", "config"),
          sys.env.get("KUBE_MICROK8S_CONFIG").map(_.trim).filter(_.nonEmpty).map(expandHome).getOrElse(
            Path.of("/var/snap/microk8s/current/credentials/client.config")
          )
        ).distinct
        fallbackCandidates.find(p => Files.isRegularFile(p) && Files.isReadable(p)) match
          case Some(p) =>
            Right(KubeConfigParser.parse(Files.readString(p, UTF_8), Option(p.getParent), Some(p)))
          case None =>
            Left(explicitPaths)
    }.flatMap {
      case Right(parsed) => IO.pure(parsed)
      case Left(missingExplicit) =>
        val microk8sBin = resolveMicrok8sBinary(cfg)
        runProcess(Vector(microk8sBin, "config"), timeout = 15.seconds).attempt.flatMap {
          case Right(res) if res.exitCode == 0 && res.stdout.trim.nonEmpty =>
            IO(KubeConfigParser.parse(res.stdout, baseDir = None, sourcePath = None))
          case other =>
            val detail = other match
              case Right(r) => r.stderr.trim
              case Left(e)  => e.getMessage
            val hint =
              if missingExplicit.nonEmpty then s"Configured kubeconfig not found (${missingExplicit.mkString(", ")})"
              else "No ~/.kube/config found"
            IO.raiseError(KubeFailure("invalid_kube", s"$hint and '$microk8sBin config' failed: $detail"))
        }
    }

  private def createKubeconfigForLongLived(resolved: ResolvedKubeContext): IO[Option[Path]] =
    resolved.sourcePath match
      case Some(_) => IO.pure(None)
      case None    => writeTempKubeconfig(resolved.rawYaml).map(Some(_))

  private def writeTempKubeconfig(rawYaml: String): IO[Path] = IO.blocking {
    val perms = PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))
    val tmp = Files.createTempFile("groot-kubeconfig-", ".yaml", perms)
    Files.writeString(tmp, rawYaml, UTF_8)
    tmp
  }

  private def resolveMicrok8sBinary(cfg: KubeConfig): String =
    findExecutable(cfg.microk8sBinary)
      .orElse(if cfg.microk8sBinary == "microk8s" then findExecutable("/snap/bin/microk8s") else None)
      .map(_.toString)
      .getOrElse(cfg.microk8sBinary)

  private def resolveKubectlCommand(cfg: KubeConfig): IO[Vector[String]] =
    val explicit = cfg.kubectlBinary.trim
    if explicit.nonEmpty then IO.pure(explicit.split("\\s+").toVector)
    else
      IO.blocking {
        if findExecutable("kubectl").isDefined then Vector("kubectl")
        else
          val mk8s = resolveMicrok8sBinary(cfg)
          if findExecutable(mk8s).isDefined then Vector(mk8s, "kubectl")
          else throw KubeFailure("invalid_kube", s"Neither 'kubectl' nor '${cfg.microk8sBinary}' found on PATH; set kube.kubectlBinary")
      }

  private def ensureWritable(cfg: KubeConfig, op: String): IO[Unit] =
    if cfg.controlPolicy.trim.equalsIgnoreCase("readonly") then
      IO.raiseError(KubeFailure("kube_forbidden", s"$op blocked by kube.controlPolicy=readonly"))
    else IO.unit

object KubeService:
  private val NamePattern = "^[a-z0-9]([-a-z0-9]*[a-z0-9])?$".r
  private val ForwardingRegex = """Forwarding from [^:\s]+:(\d+)\s*->""".r

  final private case class ProcessOutput(exitCode: Int, stdout: String, stderr: String)

  def resource(config: IO[KubeConfig]): Resource[IO, KubeService] =
    for
      client <- KubeClient.resource
      appEngine = new KubeAppEngine(client)
      forwards <- Resource.eval(Ref.of[IO, Map[String, ManagedPortForward]](Map.empty))
      svc <- Resource.make(IO(new KubeService(config, client, appEngine, forwards)))(_.shutdownAll)
    yield svc

  private[kube] def normalizeManifests(resources: Json): Vector[Json] =
    val rawDocs: Vector[Json] =
      if resources.isArray then resources.asArray.getOrElse(Vector.empty)
      else if resources.isObject then
        val obj = resources.asObject.get
        val isList = obj("kind").flatMap(_.asString).exists(k => k == "List" || k.endsWith("List")) &&
          obj("items").exists(_.isArray)
        if isList then obj("items").flatMap(_.asArray).getOrElse(Vector.empty)
        else Vector(resources)
      else
        throw KubeFailure("invalid_kube", "Manifest 'resources' must be a Kubernetes resource JSON object or array of objects")

    if rawDocs.isEmpty then
      throw KubeFailure("invalid_kube", "Manifest 'resources' must contain at least one Kubernetes resource")

    rawDocs.zipWithIndex.map { case (doc, idx) =>
      val obj = doc.asObject.getOrElse(
        throw KubeFailure("invalid_kube", s"Resource at index $idx must be a JSON object")
      )
      val apiVersion = obj("apiVersion").flatMap(_.asString).map(_.trim).filter(_.nonEmpty)
      val kind = obj("kind").flatMap(_.asString).map(_.trim).filter(_.nonEmpty)
      if apiVersion.isEmpty || kind.isEmpty then
        throw KubeFailure("invalid_kube", s"Resource at index $idx must define non-empty 'apiVersion' and 'kind'")
      doc
    }

  private def validateAppName(app: String): IO[String] = IO {
    val clean = Option(app).map(_.trim).getOrElse("")
    if clean.isEmpty || !NamePattern.matches(clean) then
      throw KubeFailure("invalid_kube", s"Invalid app name '$clean' (expected DNS label matching [a-z0-9-])")
    clean
  }

  private def runProcess(cmd: Vector[String], timeout: FiniteDuration): IO[ProcessOutput] =
    IO.blocking {
      val pb = new ProcessBuilder(cmd.asJava)
      pb.redirectErrorStream(false)
      val proc =
        try pb.start()
        catch
          case e: Throwable =>
            throw KubeFailure("invalid_kube", s"Failed to execute '${cmd.headOption.getOrElse("")}': ${e.getMessage}")
      try
        val stdoutFuture = new java.util.concurrent.CompletableFuture[String]()
        val stderrFuture = new java.util.concurrent.CompletableFuture[String]()
        val tOut = new Thread((() => {
          stdoutFuture.complete(new String(proc.getInputStream.readAllBytes(), UTF_8))
          ()
        }): Runnable)
        val tErr = new Thread((() => {
          stderrFuture.complete(new String(proc.getErrorStream.readAllBytes(), UTF_8))
          ()
        }): Runnable)
        tOut.setDaemon(true)
        tErr.setDaemon(true)
        tOut.start()
        tErr.start()

        val finished = proc.waitFor(timeout.toMillis.max(1000L), TimeUnit.MILLISECONDS)
        if !finished then
          proc.destroyForcibly()
          proc.waitFor(2, TimeUnit.SECONDS)
          throw KubeFailure("kube_timeout", s"Command '${cmd.head}' timed out after ${timeout.toSeconds}s")
        tOut.join(2000)
        tErr.join(2000)
        ProcessOutput(proc.exitValue(), stdoutFuture.getNow(""), stderrFuture.getNow(""))
      finally
        if proc.isAlive then proc.destroyForcibly()
    }

  private def readLines(in: InputStream)(onLine: String => IO[Unit]): IO[Unit] =
    IO.blocking(new BufferedReader(new InputStreamReader(in, UTF_8))).flatMap { reader =>
      def loop: IO[Unit] =
        IO.interruptible(reader.readLine()).attempt.flatMap {
          case Left(_)     => IO.unit
          case Right(null) => IO.unit
          case Right(line) => onLine(line) *> loop
        }
      loop.guarantee(IO.blocking(reader.close()).attempt.void)
    }

  private def safeExitCode(p: Process): Option[Int] =
    try Some(p.exitValue())
    catch case _: IllegalThreadStateException => None

  private def expandHome(raw: String): Path =
    if raw.startsWith("~/") then Path.of(sys.props("user.home")).resolve(raw.drop(2)).normalize()
    else Path.of(raw).toAbsolutePath.normalize()

  private def findExecutable(bin: String): Option[Path] =
    val direct = Path.of(bin)
    if direct.isAbsolute || bin.contains(java.io.File.separator) then
      Option.when(Files.isExecutable(direct))(direct)
    else
      val pathEnv = sys.env.getOrElse("PATH", "")
      pathEnv.split(java.io.File.pathSeparatorChar).iterator
        .filter(_.nonEmpty)
        .map(dir => Path.of(dir, bin))
        .find(Files.isExecutable)
