package groot.shell

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import groot.core.shell.ShellConfig

object ShellModule extends GrootModule.ConfiguredRoutes(ShellConfig.Section):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, ShellConfig]): Resource[IO, CommandsScope ?=> Unit] =
    Resource.pure(ShellRoutes.register(ctx.shell))
