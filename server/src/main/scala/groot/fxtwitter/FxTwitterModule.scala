package groot.fxtwitter

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object FxTwitterModule extends GrootModule.ConfiguredRoutes("fxTwitter", FxTwitterConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, FxTwitterConfig]): Resource[IO, CommandsScope ?=> Unit] =
    FxTwitterService.resource(config = cfg.get).map(svc => FxTwitterRoutes.register(svc))
