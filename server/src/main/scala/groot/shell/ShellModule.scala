package groot.shell

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object ShellModule extends GrootModule.ConfiguredRoutes("shell", ShellConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, ShellConfig]): Resource[IO, CommandsScope ?=> Unit] =
    Resource.pure(ShellRoutes.register(ctx.shell))
