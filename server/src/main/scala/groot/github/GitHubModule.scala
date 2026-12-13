package groot.github

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}

object GitHubModule extends GrootModule.ConfiguredRoutes("github", GitHubConfig()):
  override protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, GitHubConfig]): Resource[IO, CommandsScope ?=> Unit] =
    GitHubService.resource(ctx.kv, config = cfg.get).map(svc => GitHubRoutes.register(svc))
