package groot.kv

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import groot.core.kv.KvConfig

object KvModule extends GrootModule.ConfiguredRoutes(KvConfig.Section):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, KvConfig]): Resource[IO, CommandsScope ?=> Unit] =
    Resource.pure(KvRoutes.register(ctx.kv))
