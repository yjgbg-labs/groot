package groot.cloudflare

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object CloudflareModule extends GrootModule.ConfiguredRoutes("cloudflare", CloudflareConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, CloudflareConfig]): Resource[IO, CommandsScope ?=> Unit] =
    CloudflareService.resource(ctx.kv, config = cfg.get).map(svc => CloudflareRoutes.register(svc))
