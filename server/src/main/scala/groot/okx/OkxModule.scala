package groot.okx

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object OkxModule extends GrootModule.ConfiguredRoutes("okx", OkxConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, OkxConfig]): Resource[IO, CommandsScope ?=> Unit] =
    OkxService.resource(ctx.kv, config = cfg.get).map(svc => OkxRoutes.register(svc))
