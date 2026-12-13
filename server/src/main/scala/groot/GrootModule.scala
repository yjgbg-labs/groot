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

/** Self-contained command module discovered at compile time under package `groot`. */
trait GrootModule:
  type Service
  private[groot] def configSection: Option[ConfigSection[?]] = None
  def service(ctx: ServerContext): Resource[IO, Service]
  def routes(svc: Service): CommandsScope ?=> Unit

  final def mount(ctx: ServerContext): Resource[IO, CommandsScope ?=> Unit] =
    service(ctx).map(svc => routes(svc))

object GrootModule:
  abstract class Configured[C](val config: ConfigSection[C]) extends GrootModule:
    def this(key: String, default: C)(using JsonModel[C], Validator[C]) =
      this(ConfigSection(key, default))

    final override private[groot] def configSection: Option[ConfigSection[?]] = Some(config)

    def service(ctx: ServerContext, cfg: Signal[IO, C]): Resource[IO, Service]

    final override def service(ctx: ServerContext): Resource[IO, Service] =
      service(ctx, ctx.signal(config))
