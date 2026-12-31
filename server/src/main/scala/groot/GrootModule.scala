package groot

import cats.effect.{IO, Resource}
import framework.http.ServerSettings
import framework.model.JsonModel
import framework.rpc.CommandsScope
import framework.runtime.{Application, DynamicCommandEndpoint}
import framework.validation.Validator
import fs2.Stream
import fs2.concurrent.{Signal, SignallingRef}
import groot.core.config.{ConfigRegistry, ConfigSection}
import groot.core.graaljs.GraalCommandSdk
import io.circe.Json
import java.nio.file.Path
import java.util.concurrent.atomic.AtomicReference

/** Nominal wrapper for `$GROOT_HOME` passed through compile-time module dependency injection. */
final case class GrootHome(path: Path):
  def resolve(other: String): Path = path.resolve(other)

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

/** Type-erased marker parent for `Configured[K, C]` allowing warning-free runtime section collection. */
sealed trait AnyConfigured:
  def config: ConfigSection[?]

/** Mixin declaring a module's typed HOCON configuration section `"key"` and providing contextual accessors.
  * Automatically synthesizes the default `C` instance from `JsonModel[C]` constructor defaults unless `defaultConfig` is overridden.
  */
trait Configured[K <: String & Singleton, C](using
    keyOf: ValueOf[K],
    model: JsonModel[C],
    validator: Validator[C]
) extends AnyConfigured:
  protected def defaultConfig: C = Configured.synthesizeDefault(model)

  override final lazy val config: ConfigSection[C] =
    ConfigSection(keyOf.value, defaultConfig)

  protected final def configSignal(using reg: ConfigRegistry): Signal[IO, C] =
    reg.signal(config)

  protected final def currentConfig(using reg: ConfigRegistry): IO[C] =
    reg.get(config)

object Configured:
  def synthesizeDefault[C](model: JsonModel[C]): C =
    model.decoder.decodeJson(Json.obj()) match
      case Right(value) => value
      case Left(err) =>
        throw new IllegalStateException(
          s"Cannot synthesize default configuration for ${model.typeId} (ensure all config fields define defaults or override defaultConfig): ${err.message}"
        )

/** Self-contained command module discovered and wired in topological dependency order at compile time.
  *
  * @tparam In  Required dependencies: `Unit` (or `EmptyTuple`) for none, a single type `A`, or a tuple `(A, B, ...)`.
  * @tparam Out Provided service(s): a single type `S`, a tuple `(S1, S2, ...)` whose elements are individually exported, or `Unit`.
  */
trait GrootModule[In, Out]:
  def service(in: In): ConfigRegistry ?=> Resource[IO, Out]
  def routes(svc: Out): CommandsScope ?=> Unit = ()
