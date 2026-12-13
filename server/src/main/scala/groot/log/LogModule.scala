package groot.log

import cats.effect.{IO, Resource}
import cats.kernel.Eq
import framework.rpc.CommandsScope
import framework.runtime.{LogConfig, Logging}
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import groot.core.config.ConfigRegistry

object LogModule extends GrootModule.ConfiguredRoutes("log", LogConfig()):
  override def onConfigReady(configs: ConfigRegistry): IO[Unit] =
    configs.get(config).flatMap(c => Logging.applyLevel(c.level))

  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, LogConfig]): Resource[IO, CommandsScope ?=> Unit] =
    cfg.discrete
      .map(_.level)
      .changes(using Eq.fromUniversalEquals)
      .evalMap(Logging.applyLevel)
      .compile
      .drain
      .background
      .map(_ => LogRoutes.register(new LogService(cfg.get)))
