package groot

import cats.effect.{IO, Resource}
import framework.http.ServerSettings
import framework.model.JsonModel
import framework.rpc.CommandsScope
import framework.runtime.{Application, DynamicCommandEndpoint}
import framework.validation.Validator
import fs2.Stream
import fs2.concurrent.{Signal, SignallingRef}
import groot.core.config.{ConfigRegistry, ConfigSection, ConfigSnapshot}
import groot.core.graaljs.{GraalCommandSdk, GraalManager}
import groot.core.http.JdkHttp
import groot.core.kv.KvService
import groot.core.shell.ShellService
import java.net.http.HttpClient
import java.nio.file.Path
import java.time.Duration as JDuration
import java.util.concurrent.atomic.AtomicReference
import org.http4s.client.Client
import scala.util.NotGiven

/** Live registry bridging dynamic GraalJS-backed OpenAPI commands onto the static compiled `Application`. */
final class DynamicOverlayRegistry private (
    overlayRef: AtomicReference[(Vector[DynamicCommandEndpoint], Map[String, String])],
    baseAppRef: AtomicReference[Application],
    mergedAppRef: AtomicReference[(Application, (Vector[DynamicCommandEndpoint], Map[String, String]), Application)],
    sdkCacheRef: AtomicReference[(Application, GraalCommandSdk)],
    signalOpt: Option[SignallingRef[IO, (Vector[DynamicCommandEndpoint], Map[String, String])]]
):
  def staticOperationIds: Set[String] =
    Option(baseAppRef.get()).fold(Set.empty[String])(_.staticOperationIds)

  def staticPathShapes: Set[String] =
    Option(baseAppRef.get()).fold(Set.empty[String])(_.staticPathShapes)

  def publish(
      endpoints: Vector[DynamicCommandEndpoint],
      groupDescriptions: Map[String, String] = Map.empty
  ): IO[Unit] =
    val snap = (endpoints, groupDescriptions)
    IO(overlayRef.set(snap)) *> signalOpt.fold(IO.unit)(_.set(snap))

  def currentApplication(base: Application): Application =
    val ov = overlayRef.get()
    val cached = mergedAppRef.get()
    if cached != null && (cached._1 eq base) && (cached._2 eq ov) then cached._3
    else
      val built = base.withDynamic(ov._1, ov._2)
      mergedAppRef.set((base, ov, built))
      built

  def bind(base: Application): Signal[IO, Application] =
    baseAppRef.set(base)
    signalOpt match
      case Some(sig) => sig.map(_ => currentApplication(base))
      case None =>
        new Signal[IO, Application]:
          override def get: IO[Application] = IO(currentApplication(base))
          override def continuous: Stream[IO, Application] = Stream.repeatEval(get)
          override def discrete: Stream[IO, Application] = Stream.eval(get)

  def sdk(settings: IO[ServerSettings]): IO[GraalCommandSdk] = IO {
    val base = baseAppRef.get()
    if base == null then GraalCommandSdk.empty
    else
      val app = currentApplication(base)
      val cached = sdkCacheRef.get()
      if cached != null && (cached._1 eq app) then cached._2
      else
        val built = GraalCommandSdk(app, settings)
        sdkCacheRef.set((app, built))
        built
  }

object DynamicOverlayRegistry:
  private val EmptyOverlay = (Vector.empty[DynamicCommandEndpoint], Map.empty[String, String])

  def create: IO[DynamicOverlayRegistry] =
    SignallingRef[IO, (Vector[DynamicCommandEndpoint], Map[String, String])](EmptyOverlay).map { sig =>
      new DynamicOverlayRegistry(
        new AtomicReference(EmptyOverlay),
        new AtomicReference(null),
        new AtomicReference(null),
        new AtomicReference(null),
        Some(sig)
      )
    }

  def createUnsafe(): DynamicOverlayRegistry =
    new DynamicOverlayRegistry(
      new AtomicReference(EmptyOverlay),
      new AtomicReference(null),
      new AtomicReference(null),
      new AtomicReference(null),
      None
    )

/** Shared core runtime infrastructure provided to all auto-discovered `GrootModule`s. */
final case class ServerContext(
    home: Path,
    configs: ConfigRegistry,
    http: HttpClient,
    kv: KvService,
    shell: ShellService,
    graaljs: GraalManager,
    streams: BlockingStreamPool = BlockingStreamPool.shared,
    dynamicOverlay: DynamicOverlayRegistry = DynamicOverlayRegistry.createUnsafe()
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
