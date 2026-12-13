package groot.widget

import cats.effect.{IO, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import framework.model.JsonModel
import framework.validation.{Contracts, Validator}
import fs2.Stream
import fs2.concurrent.SignallingRef
import groot.core.kv.KvService
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path
import scala.concurrent.duration.*

final class WidgetService private (
    kv: KvService,
    state: SignallingRef[IO, WidgetState],
    mutex: Mutex[IO],
    heartbeat: FiniteDuration,
    cfgIO: IO[WidgetConfig] = IO.pure(WidgetConfig())
):
  import WidgetService.*

  def show: IO[Vector[WidgetItem]] = state.get.map(_.items)
  def config: IO[WidgetSettings] = state.get.map(_.settings)

  def set(input: WidgetUpdate): IO[WidgetItem] = cfgIO.flatMap { wcfg =>
    update { (current, now) =>
      Validator[WidgetUpdate].validateMessage(input).left.foreach(msg => throw InvalidWidget(msg))
      val label = input.label.trim
      val value = input.value.map(_.trim).filter(_.nonEmpty)
      val item = WidgetItem(input.key, label, value, input.color, input.order, now)
      val items = (current.items.filterNot(_.key == input.key) :+ item).sortBy(item => (item.order, item.key))
      if items.size > wcfg.maxItems then throw WidgetLimit(s"Widget accepts at most ${wcfg.maxItems} items")
      (current.copy(items = items), item)
    }
  }

  def delete(name: String): IO[Boolean] = update { (current, _) =>
    if !name.matches(KeyPattern) then
      throw InvalidWidget("Key must contain 1 to 128 letters, digits, dots, underscores or hyphens")
    val items = current.items.filterNot(_.key == name)
    (current.copy(items = items), items.size != current.items.size)
  }

  def writeConfig(settings: WidgetSettings): IO[WidgetSettings] = update { (current, _) =>
    Validator[WidgetSettings].validateMessage(settings).left.foreach(msg => throw InvalidWidget(msg))
    (current.copy(settings = settings), settings)
  }

  private def update[A](f: (WidgetState, String) => (WidgetState, A)): IO[A] = mutex.lock.surround(IO.uncancelable { _ =>
    for
      current <- state.get
      now <- IO.realTimeInstant
      changed <- IO(f(current, now.toString))
      (candidate, result) = changed
      _ <- if candidate == current then IO.unit else
        val next = candidate.copy(revision = Math.addExact(current.revision, 1L))
        IO(validateState(next)) *> kv.putJson(StateKey, next) *> state.set(next)
    yield result
  })

  /** Signals carry no old payload: every notification/heartbeat reads the newest committed snapshot. */
  def subscribe: Stream[IO, WidgetSnapshot] =
    Stream.eval(if heartbeat == 15.seconds then cfgIO.map(c => Contracts.parseDuration(c.heartbeat)) else IO.pure(heartbeat)).flatMap { hb =>
      state.discrete.void.merge(Stream.awakeEvery[IO](hb).void).evalMap { _ =>
        for
          current <- state.get
          now <- IO.realTimeInstant
        yield WidgetSnapshot(current.revision.toString, now.toString, current.items, current.settings)
      }
    }

object WidgetService:
  val StateKey = "widget:state"
  val KeyPattern = "[A-Za-z0-9][A-Za-z0-9._-]{0,127}"
  val maxItems = 256

  private def validateState(state: WidgetState): Unit =
    Validator[WidgetState].validateMessage(state).left.foreach(msg => throw InvalidWidget(msg))
    if JsonModel[WidgetState].encoder(state).noSpaces.getBytes(UTF_8).length > 512 * 1024 then
      throw WidgetLimit("Widget state exceeds 512 KiB")

  def resource(
      home: Path = groot.core.config.ApplicationConfig.defaultHome,
      heartbeat: FiniteDuration = 15.seconds,
      config: IO[WidgetConfig] = IO.pure(WidgetConfig()),
      kv: Option[KvService] = None
  ): Resource[IO, WidgetService] =
    val kvStore = kv.getOrElse(KvService.forHome(home))
    for
      _ <- Resource.eval(IO(require(heartbeat > Duration.Zero, "Heartbeat must be positive")))
      initial <- Resource.eval(
        kvStore.decodeJson[WidgetState](StateKey).flatMap {
          case None               => IO.pure(WidgetState())
          case Some(Right(value)) => IO(validateState(value)).as(value)
          case Some(Left(err))    => IO.raiseError(InvalidWidget(s"Cannot read $StateKey: $err"))
        }
      )
      state <- Resource.eval(SignallingRef[IO, WidgetState](initial))
      mutex <- Resource.eval(Mutex[IO])
    yield new WidgetService(kvStore, state, mutex, heartbeat, config)
