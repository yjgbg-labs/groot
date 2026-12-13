package groot.http

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object HttpModule extends GrootModule.ConfiguredRoutes("http", HttpConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, HttpConfig]): Resource[IO, CommandsScope ?=> Unit] =
    HttpService.resource(cfg.get).map(svc => HttpRoutes.register(svc))
