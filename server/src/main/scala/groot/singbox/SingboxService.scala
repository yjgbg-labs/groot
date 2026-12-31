package groot.singbox

import cats.effect.{IO, Ref, Resource}
import cats.effect.std.{Dispatcher, Mutex, Queue}
import cats.syntax.all.*
import framework.model.JsonModel
import framework.rpc.{PlainText, SSE}
import framework.validation.Contracts
import fs2.Stream
import groot.core.http.JdkHttp
import groot.core.kv.KvService
import groot.core.shell.{ShellConfig, ShellEnvironment, ShellRequest, ShellResult, ShellService}
import io.circe.{Json, Printer}
import io.circe.parser.parse
import java.io.{BufferedReader, InputStreamReader}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.{Locale, UUID}
import java.util.concurrent.TimeUnit
import org.http4s.{Header, Headers, Method, Request, Response, Uri}
import org.http4s.client.Client
import org.typelevel.ci.CIString
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

final class SingboxService(
    runShell: (String, String) => IO[ShellResult],
    resolveShellEnv: IO[ShellEnvironment],
    kv: KvService,
    subHttp: Client[IO],
    api: ClashApi,
    config: IO[SingboxConfig],
    writeMutex: Mutex[IO],
    apiCache: Ref[IO, Option[ApiEndpoint]],
    refreshWakeup: Queue[IO, Unit],
    sshExecutable: IO[String] = IO.pure("/usr/bin/ssh"),
    customFollow: Option[Int => IO[Stream[IO, PlainText]]] = None
):
  import SingboxService.*

  @volatile private var cachedSettingsKey: Option[SingboxConfig] = None
  private def currentSettings: IO[SingboxConfig] = config
  private def apiUrlOverride(cfg: SingboxConfig): Option[String] =
    val t = cfg.apiUrl.trim
    Option.when(t.nonEmpty)(t)

  // --- Systemd Lifecycle & Logs ---

  def status: IO[SingboxStatus] = currentSettings.flatMap: settings =>
    val script =
      s"""set -euo pipefail
         |export LC_ALL=C
         |sudo -n systemctl show ${shellQuote(settings.serviceUnit)} --no-pager \\
         |  --property=ActiveState,SubState,UnitFileState,MainPID,ActiveEnterTimestamp,MemoryCurrent
         |""".stripMargin
    for
      res <- execChecked(script, "10s")
      props = parseProperties(res.stdout)
      activeState = props.getOrElse("ActiveState", "unknown")
      subState = props.getOrElse("SubState", "unknown")
      unitFileState = props.getOrElse("UnitFileState", "unknown")
      mainPid = props.get("MainPID").flatMap(_.toIntOption).getOrElse(0)
      since = props.get("ActiveEnterTimestamp").map(_.trim).filter(v => v.nonEmpty && v != "n/a")
      memoryBytes = props.get("MemoryCurrent").flatMap(_.toLongOption).filter(v => v >= 0 && v < Long.MaxValue)
      version <- if activeState == "active" then withApi(api.version(_, 2.seconds)).option.map(_.flatten) else IO.pure(None)
    yield SingboxStatus(activeState, subState, unitFileState, mainPid, since, memoryBytes, version)

  def start: IO[SingboxStatus] = lifecycleAction("start", clearCache = false)
  def stop: IO[SingboxStatus] = lifecycleAction("stop", clearCache = true)
  def restart: IO[SingboxStatus] = lifecycleAction("restart", clearCache = true)
  def reload: IO[SingboxStatus] =
    writeMutex.lock.surround(currentSettings.flatMap { settings =>
      val script =
        s"""set -euo pipefail
           |export LC_ALL=C
           |if ! sudo -n systemctl reload ${shellQuote(settings.serviceUnit)} 2>/dev/null; then
           |  sudo -n systemctl restart ${shellQuote(settings.serviceUnit)}
           |fi
           |""".stripMargin
      execChecked(script, "25s") *> apiCache.set(None) *> status
    })

  private def lifecycleAction(action: String, clearCache: Boolean): IO[SingboxStatus] =
    writeMutex.lock.surround(currentSettings.flatMap { settings =>
      val script =
        s"""set -euo pipefail
           |export LC_ALL=C
           |sudo -n systemctl $action ${shellQuote(settings.serviceUnit)}
           |""".stripMargin
      execChecked(script, "25s") *>
        (if clearCache then apiCache.set(None) else IO.unit) *>
        status
    })

  def logs(lines: Int): IO[PlainText] =
    if lines < 1 || lines > 5000 then
      IO.raiseError(SingboxFailure("invalid_singbox", "lines must be between 1 and 5000"))
    else currentSettings.flatMap: settings =>
      val script =
        s"""set -euo pipefail
           |export LC_ALL=C
           |sudo -n journalctl -u ${shellQuote(settings.serviceUnit)} -n $lines --no-pager
           |""".stripMargin
      execChecked(script, "15s").map(r => PlainText(r.stdout))

  def logsFollow(lines: Int): IO[SSE[PlainText]] =
    if lines < 1 || lines > 5000 then
      IO.raiseError(SingboxFailure("invalid_singbox", "lines must be between 1 and 5000"))
    else
      customFollow match
        case Some(factory) => factory(lines).map(SSE(_))
        case None =>
          (resolveShellEnv, currentSettings, sshExecutable).tupled.map { (env, settings, sshBin) =>
            val command: Vector[String] = env.target match
              case Some(sshTarget) =>
                Vector(
                  "/usr/bin/setsid", "--", sshBin,
                  "-T",
                  "-o", "BatchMode=yes",
                  "-o", "StrictHostKeyChecking=yes",
                  "-o", "ConnectTimeout=5",
                  "-o", "ConnectionAttempts=1",
                  "-o", "ServerAliveInterval=15",
                  "-o", "ServerAliveCountMax=2",
                  sshTarget,
                  s"exec sudo -n journalctl -u ${shellQuote(settings.serviceUnit)} -f -n $lines --no-pager"
                )
              case None =>
                Vector(
                  "/usr/bin/setsid", "--", "/bin/bash", "--noprofile", "--norc", "-c",
                  s"exec journalctl -u ${shellQuote(settings.serviceUnit)} -f -n $lines --no-pager"
                )
            SSE(streamProcessLines(command))
          }

  // --- Groot Source Config (`singbox:source` in KV) & Subscription Rendering ---

  def readSource: IO[PlainText] =
    loadSourceText.map(PlainText(_))

  def writeSource(rawContent: String, syncNow: Boolean): IO[SingboxSourceWriteResult] =
    for
      parsed <- IO.fromEither(SingboxRenderer.parseSource(rawContent))
      formatted = SourcePrinter.print(parsed.rawJson) + "\n"
      _ <- validatePayloadSize("Sing-box source configuration", formatted, MaxSourceBytes)
      _ <- kv.set(SourceKvKey, formatted)
      _ <- refreshWakeup.tryOffer(()).void
      syncedOpt <- if syncNow then sync(forceRefresh = true, allowStale = true).map(Some(_)) else IO.pure(None)
    yield SingboxSourceWriteResult(saved = true, synced = syncedOpt)

  def listSubscriptions: IO[Vector[SubscriptionStatus]] =
    for
      sourceText <- loadSourceText
      parsed <- IO.fromEither(SingboxRenderer.parseSource(sourceText))
      statuses <- parsed.subscriptions.traverse { spec =>
        kv.decodeJson[CachedSubscription](subKvKey(spec.name)).map {
          case Some(Right(cached)) =>
            val protoCounts = cached.nodes.groupBy(SubscriptionParser.typeOf).view.mapValues(_.size).toMap
            SubscriptionStatus(
              name = spec.name,
              maskedUrl = SingboxRenderer.maskUrl(spec.url),
              userAgent = spec.userAgent,
              enabled = spec.enabled,
              cachedNodeCount = cached.nodes.size,
              protocols = protoCounts,
              updatedAt = Option(cached.updatedAt).filter(_.nonEmpty),
              lastError = cached.lastError
            )
          case _ =>
            SubscriptionStatus(
              name = spec.name,
              maskedUrl = SingboxRenderer.maskUrl(spec.url),
              userAgent = spec.userAgent,
              enabled = spec.enabled,
              cachedNodeCount = 0,
              protocols = Map.empty,
              updatedAt = None,
              lastError = None
            )
        }
      }
    yield statuses

  def sync(forceRefresh: Boolean = true, allowStale: Boolean = true): IO[SingboxSyncResult] =
    writeMutex.lock.surround {
      syncLocked(forceRefresh = forceRefresh, allowStale = allowStale)
    }

  private def syncLocked(forceRefresh: Boolean, allowStale: Boolean): IO[SingboxSyncResult] =
    for
      sourceText <- loadSourceText
      parsed <- IO.fromEither(SingboxRenderer.parseSource(sourceText))
      resolvedSubs <- resolveAllSubscriptions(parsed.subscriptions, forceRefresh = forceRefresh, allowStale = allowStale)
      (subMap, fallbacks) = resolvedSubs
      rendered <- IO.fromEither(SingboxRenderer.render(parsed, subMap))
      writeRes <- applyRenderedConfigLocked(rendered.text)
    yield SingboxSyncResult(
      changed = writeRes.changed,
      reloaded = writeRes.reloaded,
      restarted = writeRes.restarted,
      backupPath = writeRes.backupPath,
      totalNodes = rendered.totalNodes,
      groupCounts = rendered.groupCounts,
      usedCacheFallback = fallbacks
    )

  private[singbox] def autoRefreshCycle: IO[Unit] =
    for
      settings <- currentSettings
      sourceText <- loadSourceText
      parsedEither = SingboxRenderer.parseSource(sourceText)
      _ <- parsedEither match
        case Left(err) =>
          IO(scribe.warn(s"Sing-box auto-refresh skipped due to invalid source config: ${err.getMessage}")) >>
            refreshWakeup.take
        case Right(parsed) =>
          val intervalStr = parsed.refreshInterval.getOrElse(settings.defaultRefreshInterval)
          val interval = Contracts.parseNonNegativeDuration(intervalStr)
          val hasActiveSubs = parsed.subscriptions.exists(_.enabled)
          if interval <= Duration.Zero || !hasActiveSubs then
            refreshWakeup.take
          else
            IO.race(IO.sleep(interval), refreshWakeup.take).flatMap {
              case Right(()) => IO.unit
              case Left(()) =>
                sync(forceRefresh = true, allowStale = true).attempt.flatMap {
                  case Right(_) => IO.unit
                  case Left(err) =>
                    IO(scribe.warn(s"Sing-box scheduled subscription sync failed: ${err.getMessage}"))
                }
            }
    yield ()

  private def loadSourceText: IO[String] =
    kv.get(SourceKvKey).flatMap {
      case Some(existing) if existing.trim.nonEmpty =>
        SingboxRenderer.upgradeLegacyGroupsJson(existing) match
          case Some(upgradedJson) if SingboxRenderer.parseSourceJson(upgradedJson).isRight =>
            val formatted = SourcePrinter.print(upgradedJson) + "\n"
            kv.set(SourceKvKey, formatted).as(formatted)
          case _ =>
            IO.pure(existing)
      case _ =>
        IO.pure(SourcePrinter.print(SingboxRenderer.defaultSourceJson) + "\n")
    }

  private def resolveAllSubscriptions(
      specs: Vector[SubscriptionSpec],
      forceRefresh: Boolean,
      allowStale: Boolean
  ): IO[(Map[String, Vector[Json]], Vector[String])] =
    specs.filter(_.enabled).traverse { spec =>
      resolveOneSubscription(spec, forceRefresh = forceRefresh, allowStale = allowStale)
    }.map { results =>
      val nodeMap = results.map((name, nodes, _) => name -> nodes).toMap
      val fallbacks = results.flatMap(_._3)
      (nodeMap, fallbacks)
    }

  private def resolveOneSubscription(
      spec: SubscriptionSpec,
      forceRefresh: Boolean,
      allowStale: Boolean
  ): IO[(String, Vector[Json], Option[String])] =
    val key = subKvKey(spec.name)
    kv.decodeJson[CachedSubscription](key).flatMap { cachedOpt =>
      val existingCache = cachedOpt.collect { case Right(c) if c.nodes.nonEmpty => c }
      if !forceRefresh && existingCache.isDefined then
        IO.pure((spec.name, existingCache.get.nodes, None))
      else
        fetchSubscriptionRemote(spec).attempt.flatMap {
          case Right(parsed) =>
            val snap = CachedSubscription(
              name = spec.name,
              nodes = parsed.nodes,
              updatedAt = Instant.now().toString,
              format = parsed.format,
              lastError = None
            )
            kv.putJson(key, snap).as((spec.name, parsed.nodes, None))

          case Left(err) =>
            val errMsg = Option(err.getMessage).getOrElse(err.getClass.getSimpleName)
            existingCache match
              case Some(stale) if allowStale =>
                val updatedStale = stale.copy(lastError = Some(errMsg))
                kv.putJson(key, updatedStale).as((spec.name, stale.nodes, Some(spec.name)))
              case Some(stale) =>
                kv.putJson(key, stale.copy(lastError = Some(errMsg))) *>
                  IO.raiseError(
                    err match
                      case sf: SingboxFailure => sf
                      case _ => SingboxFailure("singbox_sub_fetch", errMsg)
                  )
              case None =>
                IO.raiseError(
                  err match
                    case sf: SingboxFailure => sf
                    case _ => SingboxFailure("singbox_sub_fetch", errMsg)
                )
        }
    }

  private def fetchSubscriptionRemote(spec: SubscriptionSpec): IO[SubscriptionParser.ParsedSubscription] =
    val masked = SingboxRenderer.maskUrl(spec.url)
    val timeout = Contracts.parseDuration(spec.timeout)
    IO.fromEither(
      Uri.fromString(spec.url.trim).left.map(_ => SingboxFailure("invalid_singbox", s"Invalid subscription URL for '${spec.name}'"))
    ).flatMap { uri =>
      val req = Request[IO](
        method = Method.GET,
        uri = uri,
        headers = Headers(Header.Raw(CIString("User-Agent"), spec.userAgent))
      )
      subHttp.run(req).use { resp =>
        readBoundedSubBody(resp, spec.name).flatMap { bodyText =>
          if resp.status.code >= 200 && resp.status.code < 300 then
            IO.fromEither(SubscriptionParser.parseSubscription(bodyText, spec.exclude))
          else
            IO.raiseError(
              SingboxFailure("singbox_sub_fetch", s"Subscription '${spec.name}' ($masked) returned HTTP ${resp.status.code}")
            )
        }
      }.timeoutTo(
        timeout,
        IO.raiseError(SingboxFailure("singbox_timeout", s"Subscription '${spec.name}' ($masked) timed out after ${spec.timeout}"))
      ).adaptError {
        case sf: SingboxFailure => sf
        case other =>
          SingboxFailure(
            "singbox_sub_fetch",
            s"Failed to fetch subscription '${spec.name}' ($masked): ${Option(other.getMessage).getOrElse(other.getClass.getSimpleName)}"
          )
      }
    }

  private def readBoundedSubBody(resp: Response[IO], subName: String): IO[String] =
    resp.body.chunks.scan((0, Vector.empty[fs2.Chunk[Byte]])) { case ((total, acc), chunk) =>
      val next = total + chunk.size
      if next > MaxSubscriptionBytes then
        throw SingboxFailure("singbox_limit", s"Subscription '$subName' response exceeds ${MaxSubscriptionBytes / (1024 * 1024)} MiB")
      (next, acc :+ chunk)
    }.compile.lastOrError.map { case (_, chunks) =>
      val buf = new Array[Byte](chunks.iterator.map(_.size).sum)
      var offset = 0
      chunks.foreach { c =>
        val arr = c.toArray
        System.arraycopy(arr, 0, buf, offset, arr.length)
        offset += arr.length
      }
      new String(buf, UTF_8)
    }

  // --- Remote Rendered `/etc/sing-box/config.json` Operations ---

  def readConfig: IO[PlainText] =
    readRemoteConfig.map(PlainText(_))

  def validateConfig(content: String): IO[ConfigValidateResult] =
    for
      settings <- currentSettings
      bytes <- validateRenderedPayload(content)
      marker = s"__GROOT_SINGBOX_${UUID.randomUUID().toString.replace("-", "")}__"
      payload = if content.endsWith("\n") then content else content + "\n"
      script =
        s"""set -euo pipefail
           |export LC_ALL=C
           |tmp=$$(mktemp -d /tmp/groot-singbox-val.XXXXXX)
           |chmod 700 "$$tmp"
           |trap 'rm -rf "$$tmp"' EXIT
           |cat <<'$marker' > "$$tmp/config.json"
           |$payload$marker
           |truncate -s ${bytes.length} "$$tmp/config.json"
           |test "$$(wc -c < "$$tmp/config.json")" -eq ${bytes.length}
           |set +e
           |out=$$(sudo -n ${shellQuote(settings.binaryPath)} check -D ${shellQuote(settings.dataDir)} -c "$$tmp/config.json" 2>&1)
           |rc=$$?
           |set -e
           |printf '%d\\n%s\\n' "$$rc" "$$out"
           |""".stripMargin
      res <- execChecked(script, "25s")
    yield
      val newline = res.stdout.indexOf('\n')
      val (rcText, outText) =
        if newline < 0 then (res.stdout.trim, "")
        else (res.stdout.substring(0, newline).trim, res.stdout.substring(newline + 1).trim)
      ConfigValidateResult(valid = rcText == "0", output = outText)

  def writeConfig(content: String): IO[ConfigWriteResult] =
    writeMutex.lock.surround {
      applyRenderedConfigLocked(content)
    }

  def rollbackConfig: IO[ConfigRollbackResult] =
    writeMutex.lock.surround(currentSettings.flatMap { settings =>
      val fileName = fileNameOf(settings.configPath)
      val script =
        s"""set -euo pipefail
           |export LC_ALL=C
           |cfg=${shellQuote(settings.configPath)}
           |dir=${shellQuote(settings.configDir)}
           |data_dir=${shellQuote(settings.dataDir)}
           |bin=${shellQuote(settings.binaryPath)}
           |unit=${shellQuote(settings.serviceUnit)}
           |trap 'sudo -n rm -f "$$dir/.groot-singbox.tmp.$$" >/dev/null 2>&1 || true' EXIT
           |bak=$$(sudo -n find "$$dir" -maxdepth 1 -type f -name ${shellQuote(s"$fileName.bak.*")} -printf '%p\\n' | sort | tail -n 1)
           |if [ -z "$$bak" ]; then
           |  printf 'NO_BACKUP\\n'
           |  exit 0
           |fi
           |if ! out=$$(sudo -n "$$bin" check -D "$$data_dir" -c "$$bak" 2>&1); then
           |  printf 'INVALID\\n%s\\n' "$$out"
           |  exit 0
           |fi
           |grp="root"; mode="600"
           |if getent group sing-box >/dev/null 2>&1; then grp="sing-box"; mode="640"; fi
           |sudo -n install -o root -g "$$grp" -m "$$mode" "$$bak" "$$dir/.groot-singbox.tmp.$$"
           |sudo -n mv -f "$$dir/.groot-singbox.tmp.$$" "$$cfg"
           |active=$$(sudo -n systemctl is-active "$$unit" 2>/dev/null || true)
           |printf 'OK\\n%s\\n%s\\n' "$$bak" "$$active"
           |""".stripMargin
      for
        routerHost <- resolveRouterHost
        res <- execChecked(script, "25s")
        lines = res.stdout.split("\n", -1).toVector
        outcome <- lines.headOption.getOrElse("") match
          case "NO_BACKUP" =>
            IO.raiseError(SingboxFailure("singbox_not_found", s"No backup found for ${settings.configPath}"))
          case "INVALID" =>
            val detail = lines.drop(1).mkString("\n").trim
            IO.raiseError(SingboxFailure("singbox_config_invalid", s"Latest backup failed sing-box check: $detail"))
          case "OK" if lines.length >= 3 =>
            val restoredFrom = lines(1).trim
            val activeState = lines(2).trim
            for
              restoredText <- readRemoteConfig
              nextApi = SingboxRenderer.parseApiEndpoint(restoredText, routerHost, apiUrlOverride(settings))
              applied <- reloadOrStartService(activeState, nextApi)
            yield ConfigRollbackResult(restoredFrom, reloaded = applied._1, restarted = applied._2)
          case _ =>
            IO.raiseError(SingboxFailure("singbox_ssh", s"Unexpected rollback output: ${res.stdout.trim.take(200)}"))
      yield outcome
    })

  // --- Static DNS Hosts (`dns.servers` `type == "hosts"`) ---

  def listDns: IO[Vector[SingboxDnsHost]] =
    loadSourceText.flatMap { text =>
      IO.fromEither(parse(text).left.map(e => SingboxFailure("invalid_singbox", s"Invalid source JSON: ${e.message}")))
        .map(SingboxRenderer.listHosts)
    }

  def setDns(host: String, addresses: Vector[String]): IO[ConfigWriteResult] =
    writeMutex.lock.surround {
      for
        sourceText <- loadSourceText
        sourceJson <- IO.fromEither(parse(sourceText).left.map(e => SingboxFailure("invalid_singbox", s"Invalid source JSON: ${e.message}")))
        updatedJson <- IO.fromEither(SingboxRenderer.upsertHost(sourceJson, host, addresses))
        result <-
          if updatedJson == sourceJson then
            IO.pure(ConfigWriteResult(changed = false, reloaded = false, restarted = false, backupPath = None))
          else
            val formatted = SourcePrinter.print(updatedJson) + "\n"
            for
              _ <- validatePayloadSize("Sing-box source configuration", formatted, MaxSourceBytes)
              parsed <- IO.fromEither(SingboxRenderer.parseSourceJson(updatedJson))
              resolvedSubs <- resolveAllSubscriptions(parsed.subscriptions, forceRefresh = false, allowStale = true)
              rendered <- IO.fromEither(SingboxRenderer.render(parsed, resolvedSubs._1))
              wr <- applyRenderedConfigLocked(rendered.text)
              _ <- kv.set(SourceKvKey, formatted)
            yield wr
      yield result
    }

  def deleteDns(host: String): IO[SingboxDnsDeleteResult] =
    writeMutex.lock.surround {
      for
        sourceText <- loadSourceText
        sourceJson <- IO.fromEither(parse(sourceText).left.map(e => SingboxFailure("invalid_singbox", s"Invalid source JSON: ${e.message}")))
        (updatedJson, existed) <- IO.fromEither(SingboxRenderer.deleteHost(sourceJson, host))
        result <-
          if !existed then
            IO.pure(SingboxDnsDeleteResult(deleted = false, reloaded = false, restarted = false, backupPath = None))
          else
            val formatted = SourcePrinter.print(updatedJson) + "\n"
            for
              _ <- validatePayloadSize("Sing-box source configuration", formatted, MaxSourceBytes)
              parsed <- IO.fromEither(SingboxRenderer.parseSourceJson(updatedJson))
              resolvedSubs <- resolveAllSubscriptions(parsed.subscriptions, forceRefresh = false, allowStale = true)
              rendered <- IO.fromEither(SingboxRenderer.render(parsed, resolvedSubs._1))
              wr <- applyRenderedConfigLocked(rendered.text)
              _ <- kv.set(SourceKvKey, formatted)
            yield SingboxDnsDeleteResult(deleted = true, reloaded = wr.reloaded, restarted = wr.restarted, backupPath = wr.backupPath)
      yield result
    }

  // --- Runtime Proxy Inspection & Control via Clash API ---

  def proxyGroups: IO[Vector[ProxyGroup]] =
    withApi(api.groups)

  def proxyNodes(group: String): IO[ProxyGroupDetail] =
    withApi(api.nodes(_, group))

  def proxyUse(group: String, node: String): IO[ProxySwitchResult] =
    withApi(api.use(_, group, node))

  def proxyDelay(
      group: Option[String],
      groups: List[String],
      url: String,
      timeoutMs: Int
  ): IO[Vector[ProxyDelayItem]] =
    withApi(api.delay(_, group, groups, url, timeoutMs))

  def proxyConnections(
      host: Option[String],
      rule: Option[String],
      limit: Int
  ): IO[ProxyConnectionsSnapshot] =
    withApi(api.connections(_, host, rule, limit))

  // --- Internal Deployment & Helpers ---

  private def applyRenderedConfigLocked(nextContent: String): IO[ConfigWriteResult] =
    for
      bytes <- validateRenderedPayload(nextContent)
      beforeOpt <- readRemoteConfigIfExists
      result <-
        if beforeOpt.contains(nextContent) then
          IO.pure(ConfigWriteResult(changed = false, reloaded = false, restarted = false, backupPath = None))
        else
          deployValidatedConfig(nextContent, bytes)
    yield result

  private def deployValidatedConfig(nextContent: String, bytes: Array[Byte]): IO[ConfigWriteResult] =
    for
      settings <- currentSettings
      routerHost <- resolveRouterHost
      fileName = fileNameOf(settings.configPath)
      marker = s"__GROOT_SINGBOX_${UUID.randomUUID().toString.replace("-", "")}__"
      payload = if nextContent.endsWith("\n") then nextContent else nextContent + "\n"
      maxBackups = settings.maxBackups.max(1)
      script =
        s"""set -euo pipefail
           |export LC_ALL=C
           |cfg=${shellQuote(settings.configPath)}
           |dir=${shellQuote(settings.configDir)}
           |data_dir=${shellQuote(settings.dataDir)}
           |bin=${shellQuote(settings.binaryPath)}
           |unit=${shellQuote(settings.serviceUnit)}
           |tmp=$$(mktemp -d /tmp/groot-singbox-write.XXXXXX)
           |chmod 700 "$$tmp"
           |trap 'rm -rf "$$tmp"; sudo -n rm -f "$$dir/.groot-singbox.tmp.$$" >/dev/null 2>&1 || true' EXIT
           |sudo -n install -d -o root -g root -m 755 "$$dir"
           |if id -u sing-box >/dev/null 2>&1; then
           |  sudo -n install -d -o sing-box -g sing-box -m 750 "$$data_dir"
           |else
           |  sudo -n install -d -o root -g root -m 755 "$$data_dir"
           |fi
           |cat <<'$marker' > "$$tmp/config.json"
           |$payload$marker
           |truncate -s ${bytes.length} "$$tmp/config.json"
           |test "$$(wc -c < "$$tmp/config.json")" -eq ${bytes.length}
           |if ! out=$$(sudo -n "$$bin" check -D "$$data_dir" -c "$$tmp/config.json" 2>&1); then
           |  printf 'INVALID\\n%s\\n' "$$out"
           |  exit 0
           |fi
           |ts=$$(date -u +%Y%m%d%H%M%S)
           |bak="$${cfg}.bak.$${ts}"
           |if sudo -n test -f "$$cfg"; then
           |  sudo -n cp --preserve=mode,ownership,timestamps "$$cfg" "$$bak"
           |else
           |  bak=""
           |fi
           |grp="root"; mode="600"
           |if getent group sing-box >/dev/null 2>&1; then grp="sing-box"; mode="640"; fi
           |sudo -n install -o root -g "$$grp" -m "$$mode" "$$tmp/config.json" "$$dir/.groot-singbox.tmp.$$"
           |sudo -n mv -f "$$dir/.groot-singbox.tmp.$$" "$$cfg"
           |sudo -n find "$$dir" -maxdepth 1 -type f -name ${shellQuote(s"$fileName.bak.*")} -printf '%p\\n' | sort -r | tail -n +$$(( $maxBackups + 1 )) | xargs -r sudo -n rm -f
           |active=$$(sudo -n systemctl is-active "$$unit" 2>/dev/null || true)
           |printf 'OK\\n%s\\n%s\\n' "$$bak" "$$active"
           |""".stripMargin
      res <- execChecked(script, "30s")
      lines = res.stdout.split("\n", -1).toVector
      result <- lines.headOption.getOrElse("") match
        case "INVALID" =>
          val detail = lines.drop(1).mkString("\n").trim
          IO.raiseError(SingboxFailure("singbox_config_invalid", s"sing-box check failed: $detail"))
        case "OK" if lines.length >= 3 =>
          val backupPath = Option.when(lines(1).trim.nonEmpty)(lines(1).trim)
          val activeState = lines(2).trim
          val nextApi = SingboxRenderer.parseApiEndpoint(nextContent, routerHost, apiUrlOverride(settings))
          reloadOrStartService(activeState, nextApi).map { (reloaded, restarted) =>
            ConfigWriteResult(changed = true, reloaded = reloaded, restarted = restarted, backupPath = backupPath)
          }
        case _ =>
          IO.raiseError(SingboxFailure("singbox_ssh", s"Unexpected config write output: ${res.stdout.trim.take(200)}"))
    yield result

  /** Hot-reload active sing-box via `systemctl reload` (`SIGHUP`), falling back to `restart` if reload is unsupported;
    * starts the unit if currently inactive.
    */
  private def reloadOrStartService(
      activeState: String,
      nextApi: Option[ApiEndpoint]
  ): IO[(Boolean, Boolean)] = currentSettings.flatMap: settings =>
    if activeState == "active" then
      val reloadScript =
        s"""set -euo pipefail
           |export LC_ALL=C
           |if sudo -n systemctl reload ${shellQuote(settings.serviceUnit)} 2>/dev/null; then
           |  printf 'RELOADED\\n'
           |else
           |  sudo -n systemctl restart ${shellQuote(settings.serviceUnit)}
           |  printf 'RESTARTED\\n'
           |fi
           |""".stripMargin
      execChecked(reloadScript, "25s").flatMap { res =>
        val reloaded = res.stdout.trim == "RELOADED"
        apiCache.set(nextApi).as((reloaded, !reloaded))
      }
    else
      val startScript = s"set -euo pipefail\nsudo -n systemctl start ${shellQuote(settings.serviceUnit)}\n"
      execChecked(startScript, "25s") *> apiCache.set(nextApi).as((false, true))

  private def withApi[A](action: ApiEndpoint => IO[A]): IO[A] =
    resolveApiEndpoint(forceRefresh = false).flatMap { endpoint =>
      action(endpoint).recoverWith {
        case err: SingboxFailure if err.code == "singbox_auth" =>
          resolveApiEndpoint(forceRefresh = true).flatMap(action)
      }
    }

  private def resolveApiEndpoint(forceRefresh: Boolean): IO[ApiEndpoint] = currentSettings.flatMap: settings =>
    val validCache = !forceRefresh && cachedSettingsKey.forall(_ == settings)
    (if validCache then apiCache.get else IO.pure(None)).flatMap {
      case Some(cached) => IO.pure(cached)
      case None =>
        for
          routerHost <- resolveRouterHost
          configText <- readRemoteConfig
          endpoint <- IO.fromOption(SingboxRenderer.parseApiEndpoint(configText, routerHost, apiUrlOverride(settings)))(
            SingboxFailure("invalid_singbox", s"experimental.clash_api.external_controller is not enabled in ${settings.configPath}")
          )
          _ <- IO { cachedSettingsKey = Some(settings) } *> apiCache.set(Some(endpoint))
        yield endpoint
    }

  private def resolveRouterHost: IO[String] =
    resolveShellEnv.map(env => SingboxRenderer.extractSshHost(env.target))

  private def readRemoteConfig: IO[String] = currentSettings.flatMap: settings =>
    val script =
      s"""set -euo pipefail
         |export LC_ALL=C
         |if ! sudo -n test -f ${shellQuote(settings.configPath)}; then
         |  printf '__MISSING__'
         |  exit 0
         |fi
         |sudo -n cat ${shellQuote(settings.configPath)}
         |""".stripMargin
    execChecked(script, "15s").flatMap { res =>
      if res.stdout == "__MISSING__" then
        IO.raiseError(SingboxFailure("singbox_not_found", s"Remote configuration ${settings.configPath} does not exist yet; run singbox.sync first"))
      else
        IO.pure(res.stdout)
    }

  private def readRemoteConfigIfExists: IO[Option[String]] = currentSettings.flatMap: settings =>
    val script =
      s"""set -euo pipefail
         |export LC_ALL=C
         |if ! sudo -n test -f ${shellQuote(settings.configPath)}; then
         |  printf '__MISSING__'
         |  exit 0
         |fi
         |sudo -n cat ${shellQuote(settings.configPath)}
         |""".stripMargin
    execChecked(script, "15s").map { res =>
      if res.stdout == "__MISSING__" then None else Some(res.stdout)
    }

  private def execChecked(script: String, timeout: String): IO[ShellResult] =
    runShell(script, timeout).adaptError {
      case err: SingboxFailure => err
      case other =>
        val msg = Option(other.getMessage).getOrElse(other.getClass.getSimpleName)
        if msg.contains("No shell environment") then SingboxFailure("singbox_not_found", msg)
        else if msg.toLowerCase(Locale.ROOT).contains("exceeded") || msg.toLowerCase(Locale.ROOT).contains("timed out") then
          SingboxFailure("singbox_timeout", msg)
        else SingboxFailure("singbox_ssh", msg)
    }.flatMap { result =>
      if result.exitCode == 0 then IO.pure(result)
      else
        val detail = Option(result.stderr.trim).filter(_.nonEmpty).getOrElse(result.stdout.trim)
        IO.raiseError(SingboxFailure("singbox_ssh", if detail.nonEmpty then detail else s"Remote command exited with ${result.exitCode}"))
    }

object SingboxService:
  val MaxConfigBytes: Int = SingboxRenderer.MaxRenderedBytes
  val MaxSourceBytes: Int = 256 * 1024
  val MaxSubscriptionBytes: Int = 5 * 1024 * 1024
  val SourceKvKey = "singbox:source"
  private val SourcePrinter = Printer.spaces2.copy(dropNullValues = true)

  private def subKvKey(name: String): String = s"singbox:sub:$name"

  def resource(
      shell: ShellService,
      kv: KvService,
      singboxCfg: IO[SingboxConfig] = IO.pure(SingboxConfig()),
      shellCfg: IO[ShellConfig] = IO.pure(ShellConfig()),
      httpClient: Option[java.net.http.HttpClient] = None,
      enableAutoRefresh: Boolean = true
  ): Resource[IO, SingboxService] =
    for
      jdk <- JdkHttp.sharedOrManaged(httpClient)
      http = JdkHttp.fromJdkClient(jdk, requestTimeout = Some(java.time.Duration.ofSeconds(30)))
      mutex <- Resource.eval(Mutex[IO])
      cache <- Resource.eval(Ref.of[IO, Option[ApiEndpoint]](None))
      wakeup <- Resource.eval(Queue.dropping[IO, Unit](1))
      svc = new SingboxService(
        runShell = (script, timeout) => singboxCfg.flatMap(c => shell.execute(ShellRequest(c.shellEnv, script, timeout))),
        resolveShellEnv = singboxCfg.flatMap(c => shell.list.flatMap(envs =>
          IO.fromOption(envs.find(_.name == c.shellEnv))(SingboxFailure("singbox_not_found", s"Shell environment '${c.shellEnv}' is not registered")))),
        kv = kv,
        subHttp = http,
        api = new ClashApi(http),
        config = singboxCfg,
        writeMutex = mutex,
        apiCache = cache,
        refreshWakeup = wakeup,
        sshExecutable = shellCfg.map(_.sshExecutable)
      )
      _ <- if enableAutoRefresh then svc.autoRefreshCycle.foreverM.background.void else Resource.unit
    yield svc

  private def validatePayloadSize(label: String, content: String, maxBytes: Int): IO[Array[Byte]] = IO {
    if content.stripPrefix("\uFEFF").trim.isEmpty || content.contains('\u0000') then
      throw SingboxFailure("invalid_singbox", s"$label must be nonblank UTF-8 text without NUL bytes")
    val bytes = content.getBytes(UTF_8)
    if bytes.length > maxBytes then
      throw SingboxFailure("singbox_limit", s"$label exceeds ${maxBytes / 1024} KiB")
    bytes
  }

  private def validateRenderedPayload(content: String): IO[Array[Byte]] =
    validatePayloadSize("Sing-box configuration", content, MaxConfigBytes).flatMap { bytes =>
      parse(content) match
        case Right(j) if j.isObject => IO.pure(bytes)
        case Right(_) => IO.raiseError(SingboxFailure("invalid_singbox", "Sing-box configuration root must be a JSON object"))
        case Left(err) => IO.raiseError(SingboxFailure("invalid_singbox", s"Sing-box configuration must be valid JSON: ${err.message}"))
    }

  private def parseProperties(text: String): Map[String, String] =
    text.linesIterator.flatMap { line =>
      val eqIdx = line.indexOf('=')
      if eqIdx <= 0 then None
      else Some(line.substring(0, eqIdx).trim -> line.substring(eqIdx + 1).trim)
    }.toMap

  private def fileNameOf(path: String): String =
    val slash = path.lastIndexOf('/')
    if slash < 0 then path else path.substring(slash + 1)

  private[singbox] def shellQuote(value: String): String =
    "'" + value.replace("'", "'\\''") + "'"

  private def streamProcessLines(command: Vector[String]): Stream[IO, PlainText] =
    Stream.resource(Dispatcher.sequential[IO]).flatMap { dispatcher =>
      Stream.eval(Queue.bounded[IO, Option[Either[Throwable, PlainText]]](256)).flatMap { queue =>
        val acquire = IO.blocking {
          val builder = new ProcessBuilder(command.asJava)
          builder.environment().remove("BASH_ENV")
          builder.redirectErrorStream(true)
          val child = builder.start()
          try child.getOutputStream.close() catch case NonFatal(_) => ()
          Thread.ofPlatform().daemon().name("singbox-logs-follow").start(() => {
            try
              val reader = new BufferedReader(new InputStreamReader(child.getInputStream, UTF_8))
              var line = reader.readLine()
              while line != null do
                dispatcher.unsafeRunSync(queue.offer(Some(Right(PlainText(line)))))
                line = reader.readLine()
              val code = child.waitFor()
              if code != 0 then
                dispatcher.unsafeRunSync(queue.offer(Some(Left(SingboxFailure("singbox_ssh", s"journalctl follow exited with $code")))))
              dispatcher.unsafeRunSync(queue.offer(None))
            catch
              case NonFatal(_) =>
                try dispatcher.unsafeRunSync(queue.offer(None)) catch case NonFatal(_) => ()
          })
          child
        }
        Stream.resource(Resource.make(acquire)(stopProcessGroup)).flatMap { _ =>
          Stream.fromQueueNoneTerminated(queue).rethrow
        }
      }
    }

  private def stopProcessGroup(child: java.lang.Process): IO[Unit] =
    def signal(pid: Long, sig: String): IO[Unit] = IO.blocking {
      val killProc = new ProcessBuilder("/bin/kill", s"-$sig", "--", s"-$pid")
        .redirectOutput(ProcessBuilder.Redirect.DISCARD)
        .redirectError(ProcessBuilder.Redirect.DISCARD)
        .start()
      try killProc.getOutputStream.close() catch case NonFatal(_) => ()
      if !killProc.waitFor(1, TimeUnit.SECONDS) then killProc.destroyForcibly()
      ()
    }.handleErrorWith(_ => IO.unit)

    for
      pid <- IO(child.pid())
      _ <- signal(pid, "TERM")
      _ <- IO.blocking { child.toHandle.destroy(); () }.handleErrorWith(_ => IO.unit)
      _ <- IO.sleep(150.millis)
      _ <- signal(pid, "KILL")
      _ <- IO.blocking {
        if child.isAlive then child.toHandle.destroyForcibly()
        try child.getInputStream.close() catch case NonFatal(_) => ()
        try child.getErrorStream.close() catch case NonFatal(_) => ()
        child.waitFor(1, TimeUnit.SECONDS)
        ()
      }.handleErrorWith(_ => IO.unit)
    yield ()
