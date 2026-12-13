package groot.autobot

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object AutobotModule extends GrootModule.ConfiguredRoutes("autobot", AutobotConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, AutobotConfig]): Resource[IO, CommandsScope ?=> Unit] =
    AutobotService.resource(config = cfg.get).map(svc => AutobotRoutes.register(svc))
