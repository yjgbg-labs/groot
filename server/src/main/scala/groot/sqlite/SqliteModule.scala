package groot.sqlite

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object SqliteModule extends GrootModule.ConfiguredRoutes("sqlite", SqliteConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, SqliteConfig]): Resource[IO, CommandsScope ?=> Unit] =
    SqliteService.resource(ctx.home.resolve("sqlite"), config = cfg.get, kv = Some(ctx.kv)).map(svc => SqliteRoutes.register(svc))
