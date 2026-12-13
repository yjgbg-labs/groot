package groot.fs

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object FsModule extends GrootModule.ConfiguredRoutes("fs", FsConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, FsConfig]): Resource[IO, CommandsScope ?=> Unit] =
    Resource.pure(FsRoutes.register(new FsService(cfg.get)))
