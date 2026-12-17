package groot

import cats.effect.{IO, Resource}
import framework.model.JsonModel
import framework.rpc.CommandsScope
import framework.validation.Validator
import fs2.concurrent.Signal
import groot.core.config.{ConfigRegistry, ConfigSection, ConfigSnapshot}
import groot.core.graaljs.{GraalCommandSdk, GraalManager}
import groot.core.http.JdkHttp
import groot.core.kv.KvService
import groot.core.shell.ShellService
import java.net.http.HttpClient
import java.nio.file.Path
import java.time.Duration as JDuration
import org.http4s.client.Client
import scala.util.NotGiven

/** Shared core runtime infrastructure provided to all auto-discovered `GrootModule`s. */
final case class ServerContext(
    home: Path,
    configs: ConfigRegistry,
    http: HttpClient,
    kv: KvService,
    shell: ShellService,
    graaljs: GraalManager,
    sdk: IO[GraalCommandSdk] = IO.raiseError(new IllegalStateException("Command SDK not initialized"))
):
  def signal[A](section: ConfigSection[A]): Signal[IO, A] = configs.signal(section)
  def config[A](section: ConfigSection[A]): IO[A] = configs.get(section)
  def snapshot: Signal[IO, ConfigSnapshot] = configs.snapshot
  def http4sClient(requestTimeout: Option[JDuration] = None): Client[IO] =
    JdkHttp.fromJdkClient(http, requestTimeout)

/** Self-contained command module discovered at compile time under package `groot`.
  * Pass `(key, default)` or an existing `ConfigSection[Config]` for configured modules,
  * or set `Config = Unit` (`extends GrootModule[MyService, Unit]`) when no configuration section is needed.
  */
abstract class GrootModule[Service, Config] private (
    private[groot] val configSection: Option[ConfigSection[Config]]
):
  def this(section: ConfigSection[Config]) =
    this(Some(section))

  def this(key: String, default: Config)(using JsonModel[Config], Validator[Config]) =
    this(Some(ConfigSection(key, default)))

  def this()(using Config =:= Unit) =
    this(None)

  final def config(using NotGiven[Config =:= Unit]): ConfigSection[Config] =
    configSection.get

  def service(ctx: ServerContext, cfg: Signal[IO, Config]): Resource[IO, Service]
  def routes(svc: Service): CommandsScope ?=> Unit

  final def mount(ctx: ServerContext): Resource[IO, CommandsScope ?=> Unit] =
    val sig: Signal[IO, Config] = configSection match
      case Some(sec) => ctx.signal(sec)
      case None      => Signal.constant(().asInstanceOf[Config])
    service(ctx, sig).map(svc => routes(svc))
