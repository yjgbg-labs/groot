package groot.graaljs

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import groot.core.graaljs.GraalJsConfig

object GraalJsModule extends GrootModule.ConfiguredRoutes(GraalJsConfig.Section):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, GraalJsConfig]): Resource[IO, CommandsScope ?=> Unit] =
    Resource.pure(GraalJsRoutes.register(ctx.graaljs))
