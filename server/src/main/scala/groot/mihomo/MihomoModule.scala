package groot.mihomo

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import groot.core.shell.ShellConfig

object MihomoModule extends GrootModule.ConfiguredRoutes("mihomo", MihomoConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, MihomoConfig]): Resource[IO, CommandsScope ?=> Unit] =
    MihomoService.resource(ctx.shell, cfg.get, ctx.config(ShellConfig.Section)).map(svc => MihomoRoutes.register(svc))
