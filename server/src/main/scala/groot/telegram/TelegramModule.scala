package groot.telegram

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object TelegramModule extends GrootModule.ConfiguredRoutes("telegram", TelegramConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, TelegramConfig]): Resource[IO, CommandsScope ?=> Unit] =
    TelegramService.resource(ctx.kv, config = cfg.get).map(svc => TelegramRoutes.register(svc))
