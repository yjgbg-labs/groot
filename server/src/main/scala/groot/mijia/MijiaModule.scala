package groot.mijia

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object MijiaModule extends GrootModule.ConfiguredRoutes("mijia", MijiaConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, MijiaConfig]): Resource[IO, CommandsScope ?=> Unit] =
    MijiaService.resource(ctx.kv, config = cfg.get).map(svc => MijiaRoutes.register(svc))
