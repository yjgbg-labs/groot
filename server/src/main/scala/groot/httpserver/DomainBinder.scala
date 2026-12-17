package groot.httpserver

import cats.effect.IO
import cats.syntax.all.*
import groot.core.graaljs.GraalCommandSdk
import io.circe.Json

/** Manages DNS & tunnel routing for bound domains (`*.yjgbg.lab` via Mihomo DNS, `*.yjgbg.com` via Cloudflare DNS + Tunnel). */
private[httpserver] object DomainBinder:
  private val labelPattern = "^[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?$".r
  private val allowedSuffixes = List(".yjgbg.lab", ".yjgbg.com")

  def normalizeAndValidate(domains: List[String]): Either[String, List[String]] =
    if domains.isEmpty then Left("domains must contain at least one domain")
    else
      val normalized = domains.map(_.trim.toLowerCase(java.util.Locale.ROOT).stripSuffix(".")).distinct
      val invalid = normalized.find(d => !isAllowedDomain(d))
      invalid match
        case Some(bad) =>
          Left(s"Unsupported domain '$bad': only subdomains of yjgbg.lab and yjgbg.com are allowed")
        case None => Right(normalized)

  def isAllowedDomain(domain: String): Boolean =
    allowedSuffixes.exists { suffix =>
      domain.endsWith(suffix) && {
        val prefix = domain.stripSuffix(suffix)
        prefix.nonEmpty && prefix.split("\\.", -1).forall(labelPattern.matches)
      }
    }

  def isLab(domain: String): Boolean = domain.endsWith(".yjgbg.lab")
  def isCom(domain: String): Boolean = domain.endsWith(".yjgbg.com")

  def bindDomains(sdk: GraalCommandSdk, cfg: HttpServerConfig, domains: List[String]): IO[Unit] =
    if !cfg.syncDns || domains.isEmpty then IO.unit
    else
      val (labDomains, comDomains) = domains.partition(isLab)
      for
        _ <- labDomains.traverse_(bindLab(sdk, cfg, _))
        _ <- IO.whenA(comDomains.nonEmpty)(bindCom(sdk, cfg, comDomains))
      yield ()

  def unbindDomains(sdk: GraalCommandSdk, cfg: HttpServerConfig, domains: List[String]): IO[Unit] =
    if !cfg.syncDns || domains.isEmpty then IO.unit
    else
      val (labDomains, comDomains) = domains.partition(isLab)
      for
        _ <- labDomains.traverse_(unbindLab(sdk, _))
        _ <- IO.whenA(comDomains.nonEmpty)(unbindCom(sdk, cfg, comDomains))
      yield ()

  private[httpserver] def callOk(sdk: GraalCommandSdk, command: String, input: Option[Json], errCode: String, context: String): IO[Json] =
    sdk.call(command, input).flatMap { res =>
      val status = res.hcursor.get[Int]("status").getOrElse(500)
      if status >= 200 && status < 300 then IO.pure(res)
      else
        val detail = res.hcursor.downField("body").focus.map(_.noSpaces).getOrElse(res.noSpaces)
        IO.raiseError(HttpServerFailure(errCode, s"$context: HTTP $status $detail"))
    }.adaptError {
      case e: HttpServerFailure => e
      case err                  => HttpServerFailure(errCode, s"$context: ${err.getMessage}")
    }

  private def bindLab(sdk: GraalCommandSdk, cfg: HttpServerConfig, domain: String): IO[Unit] =
    callOk(
      sdk,
      "mihomo.dns.set",
      Some(Json.obj("host" -> Json.fromString(domain), "value" -> Json.fromString(cfg.mihomoTargetIp))),
      "dns_error",
      s"Failed to bind Mihomo DNS for '$domain'"
    ).void

  private def unbindLab(sdk: GraalCommandSdk, domain: String): IO[Unit] =
    callOk(
      sdk,
      "mihomo.dns.delete",
      Some(Json.obj("host" -> Json.fromString(domain))),
      "dns_error",
      s"Failed to delete Mihomo DNS for '$domain'"
    ).void.handleErrorWith { err =>
      IO(scribe.warn(err.getMessage))
    }

  private def bindCom(sdk: GraalCommandSdk, cfg: HttpServerConfig, domains: List[String]): IO[Unit] =
    val tunnelCname = s"${cfg.cloudflareTunnelId}.cfargotunnel.com"
    for
      _ <- domains.traverse_ { domain =>
        callOk(
          sdk,
          "cloudflare.dns.upsert",
          Some(Json.obj(
            "zone" -> Json.fromString(cfg.cloudflareZone),
            "name" -> Json.fromString(domain),
            "recordType" -> Json.fromString("CNAME"),
            "content" -> Json.fromString(tunnelCname),
            "proxied" -> Json.True,
            "comment" -> Json.fromString("Managed by groot httpServer")
          )),
          "dns_error",
          s"Failed to upsert Cloudflare DNS for '$domain'"
        ).void
      }
      _ <- updateTunnelIngress(sdk, cfg, add = domains, remove = Nil)
    yield ()

  private def unbindCom(sdk: GraalCommandSdk, cfg: HttpServerConfig, domains: List[String]): IO[Unit] =
    for
      _ <- updateTunnelIngress(sdk, cfg, add = Nil, remove = domains).handleErrorWith { err =>
        IO(scribe.warn(s"Failed to update Cloudflare tunnel ingress on unbind: ${err.getMessage}"))
      }
      _ <- domains.traverse_ { domain =>
        callOk(
          sdk,
          "cloudflare.dns.delete",
          Some(Json.obj(
            "zone" -> Json.fromString(cfg.cloudflareZone),
            "name" -> Json.fromString(domain),
            "recordType" -> Json.fromString("CNAME")
          )),
          "dns_error",
          s"Failed to delete Cloudflare DNS for '$domain'"
        ).void.handleErrorWith { err =>
          IO(scribe.warn(err.getMessage))
        }
      }
    yield ()

  private def updateTunnelIngress(
      sdk: GraalCommandSdk,
      cfg: HttpServerConfig,
      add: List[String],
      remove: List[String]
  ): IO[Unit] =
    val path = s"/accounts/${cfg.cloudflareAccountId}/cfd_tunnel/${cfg.cloudflareTunnelId}/configurations"
    for
      getRes <- callOk(
        sdk,
        "cloudflare.api",
        Some(Json.obj(
          "method" -> Json.fromString("GET"),
          "path" -> Json.fromString(path)
        )),
        "dns_error",
        "Failed to read Cloudflare tunnel config"
      )
      configObj = getRes.hcursor.downField("body").downField("body").downField("config").focus.flatMap(_.asObject).getOrElse(
        throw HttpServerFailure("dns_error", "Cloudflare tunnel response missing config object")
      )
      currentIngress = configObj("ingress").flatMap(_.asArray).getOrElse(Vector.empty)
      removeSet = (add ++ remove).toSet
      filtered = currentIngress.filterNot { rule =>
        rule.hcursor.get[String]("hostname").toOption.exists(h => removeSet.contains(h.toLowerCase(java.util.Locale.ROOT)))
      }
      (namedRules, catchAllRules) = filtered.partition(_.hcursor.get[String]("hostname").isRight)
      addedRules = add.map { domain =>
        Json.obj(
          "hostname" -> Json.fromString(domain),
          "service" -> Json.fromString(cfg.cloudflareOriginUrl)
        )
      }.toVector
      finalCatchAll = if catchAllRules.nonEmpty then catchAllRules else Vector(Json.obj("service" -> Json.fromString("http_status:404")))
      updatedConfig = configObj.add("ingress", Json.fromValues(namedRules ++ addedRules ++ finalCatchAll))
      _ <- callOk(
        sdk,
        "cloudflare.api",
        Some(Json.obj(
          "method" -> Json.fromString("PUT"),
          "path" -> Json.fromString(path),
          "body" -> Json.obj("config" -> Json.fromJsonObject(updatedConfig))
        )),
        "dns_error",
        "Failed to update Cloudflare tunnel config"
      )
    yield ()
