package groot.adb

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object AdbModule extends GrootModule.ConfiguredRoutes("adb", AdbConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, AdbConfig]): Resource[IO, CommandsScope ?=> Unit] =
    AdbService.resource(ctx.kv, config = cfg.get).map(svc => AdbRoutes.register(svc))
