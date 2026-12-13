package groot.notify

import cats.effect.{IO, Resource}
import fs2.concurrent.Signal
import groot.{GrootModule, MountedModule, ServerContext}

object NotifyModule extends GrootModule.Configured("notifications", NotifyConfig()):
  override protected def mountConfigured(ctx: ServerContext, cfg: Signal[IO, NotifyConfig]): Resource[IO, MountedModule] =
    for
      notify <- NotifyService.resource(config = cfg.get)
      triggers <- NotifyTriggerManager.resource(notify, ctx.graaljs, home = ctx.home, startLoop = false, config = cfg.get)
    yield MountedModule(
      register = NotifyRoutes.register(notify, Some(triggers)),
      background = triggers.loop
    )
