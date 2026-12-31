package groot.singbox

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootModule}
import groot.core.config.ConfigRegistry
import groot.core.kv.KvService
import groot.core.shell.ShellService
import java.net.http.HttpClient

object SingboxModule extends GrootModule[(ShellService, KvService, HttpClient), SingboxService], Configured["singbox", SingboxConfig]:
  override def service(in: (ShellService, KvService, HttpClient)): ConfigRegistry ?=> Resource[IO, SingboxService] =
    val (shell, kv, http) = in
    SingboxService.resource(
      shell = shell,
      kv = kv,
      singboxCfg = currentConfig,
      shellCfg = shell.currentConfig,
      httpClient = Some(http)
    )

  override def routes(service: SingboxService): CommandsScope ?=> Unit = commands("singbox") {
    description("Manage router sing-box service, subscription rendering, static DNS hosts and Clash API runtime proxies")
    exposeOn(cli, codemode, graaljs)

    val invalid = response.json[ErrorBody](400) { description("Invalid sing-box arguments, source schema or configuration validation failure") }
    val missing = response.json[ErrorBody](404) { description("Proxy group, backup, remote config or shell environment not found") }
    val conflict = response.json[ErrorBody](409) { description("Non-Selector proxy group cannot be switched manually") }
    val large = response.json[ErrorBody](413) { description("Configuration, subscription or controller payload exceeds size limits") }
    val upstream = response.json[ErrorBody](502) { description("Router SSH command, subscription HTTP fetch or Clash API call failed") }
    val timedOut = response.json[ErrorBody](504) { description("Router SSH command, subscription HTTP fetch or Clash API call timed out") }

    recover {
      case error: SingboxFailure =>
        val body = ErrorBody(error.code, error.getMessage)
        error.code match
          case "invalid_singbox" | "singbox_config_invalid" => invalid(body)
          case "singbox_not_found" => missing(body)
          case "singbox_conflict" => conflict(body)
          case "singbox_limit" => large(body)
          case "singbox_timeout" => timedOut(body)
          case _ => upstream(body)
    }

    command[SingboxStatus]("status") {
      description("Read systemd unit state, PID, memory usage and live sing-box version")
      handle { service.status }
    }

    command[SingboxStatus]("start") {
      description("Start sing-box.service on the router and return its updated status")
      handle { service.start }
    }

    command[SingboxStatus]("stop") {
      description("Stop sing-box.service on the router and return its updated status")
      handle { service.stop }
    }

    command[SingboxStatus]("restart") {
      description("Restart sing-box.service on the router and return its updated status")
      handle { service.restart }
    }

    command[SingboxStatus]("reload") {
      description("Hot-reload sing-box.service via SIGHUP (falling back to restart) and return its updated status")
      handle { service.reload }
    }

    command[PlainText]("logs") {
      description("Read the last N lines of sing-box.service journal logs")
      val lines = param[Int]("lines", "Number of journal lines to return") { default(100); minimum(1); maximum(5000) }
      handle { service.logs(lines.value) }
    }

    command[SSE[PlainText]]("logsFollow") {
      exposeOn(cli)
      description("Stream live sing-box.service journal lines via SSE until disconnected")
      val lines = param[Int]("lines", "Initial backlog lines before following") { default(100); minimum(1); maximum(5000) }
      handle { service.logsFollow(lines.value) }
    }

    command[SingboxSyncResult]("sync") {
      description("Fetch subscriptions (or reuse cached nodes), render sing-box JSON, validate with sing-box check and push/reload on the router")
      val forceRefresh = param[Boolean]("forceRefresh", "Fetch latest remote subscriptions instead of reusing KV node cache") { default(true) }
      val allowStale = param[Boolean]("allowStale", "Fall back to last cached nodes when a remote subscription fetch fails") { default(true) }
      handle { service.sync(forceRefresh = forceRefresh.value, allowStale = allowStale.value) }
    }

    commands("source") {
      description("Read and update Groot's sing-box source JSON (subscriptions, refreshInterval and extended root outbounds)")

      command[PlainText]("read") {
        description("Read the complete Groot sing-box source JSON stored in KV")
        handle { service.readSource }
      }

      command[SingboxSourceWriteResult]("write") {
        description("Validate and persist Groot's sing-box source JSON, optionally syncing and reloading the router immediately")
        val syncNow = param[Boolean]("sync", "Immediately render subscriptions and deploy to the router after saving") { default(true) }
        val content = body.text("Extended sing-box source JSON containing subscriptions, refreshInterval and selector/urltest outbounds with use/filter/exclude") { minLength(2); logSkip() }
        handle { service.writeSource(content.value, syncNow = syncNow.value) }
      }
    }

    commands("sub") {
      description("Inspect configured sing-box subscriptions and cached node metadata without exposing subscription tokens")

      command[Vector[SubscriptionStatus]]("list") {
        description("List configured subscriptions, masked URLs, cached node counts, protocol breakdown and last refresh status")
        handle { service.listSubscriptions }
      }
    }

    commands("config") {
      description("Read, validate, write and roll back the rendered /etc/sing-box/config.json on the router")

      command[PlainText]("read") {
        description("Read the rendered /etc/sing-box/config.json currently installed on the router")
        handle { service.readConfig }
      }

      command[ConfigValidateResult]("validate") {
        description("Validate candidate sing-box JSON on the router with sing-box check without modifying active config")
        val content = body.text("Candidate sing-box JSON configuration") { minLength(2); logSkip() }
        handle { service.validateConfig(content.value) }
      }

      command[ConfigWriteResult]("write") {
        description("Validate raw sing-box JSON with sing-box check, create a backup, install atomically and reload")
        val content = body.text("Complete rendered sing-box JSON configuration") { minLength(2); logSkip() }
        handle { service.writeConfig(content.value) }
      }

      command[ConfigRollbackResult]("rollback") {
        description("Validate and restore the latest config.json.bak.* backup on the router, then reload sing-box")
        handle { service.rollbackConfig }
      }
    }

    commands("dns") {
      description("Manage static DNS entries in the sing-box hosts server predefined map and re-render to the router")

      command[Vector[SingboxDnsHost]]("list") {
        description("List static host-to-IP mappings configured in the sing-box hosts DNS server")
        handle { service.listDns }
      }

      command[ConfigWriteResult]("set") {
        description("Add or update a static host IP mapping in the source config, re-render with cached nodes and reload")
        val host = param[String]("host", "Hostname to resolve") { minLength(1); maxLength(253) }
        val addresses = param[List[String]]("addresses", "One or more target IPv4/IPv6 literal addresses") {
          constraint("At least one nonblank address is required")(_.exists(_.trim.nonEmpty))
        }
        handle { service.setDns(host.value, addresses.value.toVector) }
      }

      command[SingboxDnsDeleteResult]("delete") {
        description("Delete a static host mapping from the source config, re-render with cached nodes and reload")
        val host = param[String]("host", "Hostname to remove") { minLength(1); maxLength(253) }
        handle { service.deleteDns(host.value) }
      }
    }

    commands("proxy") {
      description("Inspect and switch proxy groups, test latency and query active connections via sing-box Clash API")

      command[Vector[ProxyGroup]]("groups") {
        description("List proxy groups, their type, active selection and candidate count")
        handle { service.proxyGroups }
      }

      command[ProxyGroupDetail]("nodes") {
        description("List candidate nodes in a proxy group with current marker and last recorded delay")
        val group = param[String]("group", "Proxy group name") { minLength(1) }
        handle { service.proxyNodes(group.value) }
      }

      command[ProxySwitchResult]("use") {
        description("Switch a Selector proxy group to a specific candidate node")
        val group = param[String]("group", "Selector proxy group name") { minLength(1) }
        val node = param[String]("node", "Target candidate node name (preserve exact emoji and spacing)") { minLength(1) }
        handle { service.proxyUse(group.value, node.value) }
      }

      command[Vector[ProxyDelayItem]]("delay") {
        description("Test latency: set group to test all nodes in one group, or pass groups (or omit both) to test active nodes concurrently")
        val group = param[Option[String]]("group", "Single proxy group whose candidate nodes should all be tested")
        val groups = param[List[String]]("groups", "Selected proxy groups whose active (now) nodes should be tested concurrently")
        val url = param[String]("url", "Delay probe URL") { default(ClashApi.DefaultDelayUrl); minLength(1) }
        val timeoutMs = param[Int]("timeoutMs", "Per-probe timeout in milliseconds") { default(ClashApi.DefaultDelayTimeoutMs); minimum(100); maximum(60000) }
        handle { service.proxyDelay(group.value, groups.value, url.value, timeoutMs.value) }
      }

      command[ProxyConnectionsSnapshot]("connections") {
        description("List active connections sorted by traffic with total upload/download counters")
        val host = param[Option[String]]("host", "Case-insensitive substring filter on host or destination IP")
        val rule = param[Option[String]]("rule", "Case-insensitive substring filter on matched rule")
        val limit = param[Int]("limit", "Maximum connections to return") { default(50); minimum(1); maximum(500) }
        handle { service.proxyConnections(host.value, rule.value, limit.value) }
      }
    }
  }
