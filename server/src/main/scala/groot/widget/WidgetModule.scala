package groot.widget

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object WidgetModule extends GrootModule.ConfiguredRoutes("widget", WidgetConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, WidgetConfig]): Resource[IO, CommandsScope ?=> Unit] =
    WidgetService.resource(ctx.home.resolve("widget"), config = cfg.get).map(svc => WidgetRoutes.register(svc))
