package groot.kube

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object KubeModule extends GrootModule.ConfiguredRoutes("kube", KubeConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, KubeConfig]): Resource[IO, CommandsScope ?=> Unit] =
    KubeService.resource(config = cfg.get).map(svc => KubeRoutes.register(svc))
