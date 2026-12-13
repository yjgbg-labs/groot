package groot.chrome

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object ChromeModule extends GrootModule.ConfiguredRoutes("chrome", ChromeConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, ChromeConfig]): Resource[IO, CommandsScope ?=> Unit] =
    ChromeService.resource(config = cfg.get, grootHome = ctx.home).map(svc => ChromeRoutes.register(svc))
