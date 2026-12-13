package groot

import cats.effect.{IO, Resource}
import framework.model.JsonModel
import framework.rpc.CommandsScope
import framework.validation.Validator
import fs2.concurrent.Signal
import groot.core.config.{ConfigRegistry, ConfigSection, ConfigSnapshot}
import groot.core.graaljs.GraalManager
import groot.core.kv.KvService
import groot.core.shell.ShellService
import java.nio.file.Path

/** Shared core runtime infrastructure provided to all auto-discovered `GrootModule`s. */
final case class ServerContext(
    home: Path,
    configs: ConfigRegistry,
    kv: KvService,
    shell: ShellService,
    graaljs: GraalManager
):
  def signal[A](section: ConfigSection[A]): Signal[IO, A] = configs.signal(section)
  def config[A](section: ConfigSection[A]): IO[A] = configs.get(section)
  def snapshot: Signal[IO, ConfigSnapshot] = configs.snapshot

/** Route registrar and optional post-SDK background fiber produced by mounting a `GrootModule`. */
final class MountedModule(
    val register: CommandsScope ?=> Unit,
    val background: IO[Unit] = IO.unit
)

object MountedModule:
  def apply(register: CommandsScope ?=> Unit, background: IO[Unit] = IO.unit): MountedModule =
    new MountedModule(register, background)

/** Self-contained command module discovered at compile time under package `groot`. */
trait GrootModule:
  def configSections: Vector[ConfigSection[?]] = Vector.empty
  def onConfigReady(configs: ConfigRegistry): IO[Unit] = IO.unit
  def mount(ctx: ServerContext): Resource[IO, MountedModule]

object GrootModule:
  abstract class Unconfigured extends GrootModule:
    protected def mountRoutes(ctx: ServerContext): Resource[IO, CommandsScope ?=> Unit]

    final override def mount(ctx: ServerContext): Resource[IO, MountedModule] =
      mountRoutes(ctx).map(MountedModule(_))

  abstract class Configured[C](val config: ConfigSection[C]) extends GrootModule:
    def this(key: String, default: C)(using JsonModel[C], Validator[C]) =
      this(ConfigSection(key, default))

    override val configSections: Vector[ConfigSection[?]] = Vector(config)

    protected def mountConfigured(ctx: ServerContext, cfg: Signal[IO, C]): Resource[IO, MountedModule]

    final override def mount(ctx: ServerContext): Resource[IO, MountedModule] =
      mountConfigured(ctx, ctx.signal(config))

  abstract class ConfiguredRoutes[C](section: ConfigSection[C]) extends Configured[C](section):
    def this(key: String, default: C)(using JsonModel[C], Validator[C]) =
      this(ConfigSection(key, default))

    protected def mountRoutes(ctx: ServerContext, cfg: Signal[IO, C]): Resource[IO, CommandsScope ?=> Unit]

    final override protected def mountConfigured(ctx: ServerContext, cfg: Signal[IO, C]): Resource[IO, MountedModule] =
      mountRoutes(ctx, cfg).map(MountedModule(_))
