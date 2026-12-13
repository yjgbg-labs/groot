package groot.graaljs

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object GraalJsModule extends GrootModule.ConfiguredRoutes("graaljs", GraalJsConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, GraalJsConfig]): Resource[IO, CommandsScope ?=> Unit] =
    Resource.pure(GraalJsRoutes.register(ctx.graaljs))
