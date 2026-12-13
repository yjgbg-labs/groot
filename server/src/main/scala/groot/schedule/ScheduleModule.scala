package groot.schedule

import cats.effect.{IO, Resource}
import groot.{GrootModule, MountedModule, ServerContext}

object ScheduleModule extends GrootModule:
  override def mount(ctx: ServerContext): Resource[IO, MountedModule] =
    Scheduler.resource(ctx.graaljs, home = ctx.home, startLoop = false, kv = Some(ctx.kv)).map { scheduler =>
      MountedModule(
        register = ScheduleRoutes.register(scheduler),
        background = scheduler.loop
      )
    }
