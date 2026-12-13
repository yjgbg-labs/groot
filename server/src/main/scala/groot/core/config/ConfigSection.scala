package groot.core.config

import cats.effect.IO
import framework.model.JsonModel
import framework.validation.Validator
import fs2.concurrent.{Signal, SignallingRef}

/** Self-contained typed configuration block registered by an individual module or server core component. */
final class ConfigSection[A](
    val key: String,
    val default: A
)(using val model: JsonModel[A], val validator: Validator[A]):
  require(key.matches("[A-Za-z][A-Za-z0-9_-]*"), s"Invalid config section key: $key")

  override def toString: String = s"ConfigSection($key)"

/** Immutable typed snapshot across all registered `ConfigSection`s. */
final class ConfigSnapshot private[config] (private[config] val values: Map[String, Any]):
  def apply[A](section: ConfigSection[A]): A =
    values.get(section.key).map(_.asInstanceOf[A]).getOrElse(section.default)

  override def equals(other: Any): Boolean = other match
    case that: ConfigSnapshot => this.values == that.values
    case _                    => false

  override def hashCode(): Int = values.hashCode()

/** Hot-reloading configuration registry backed by an atomic snapshot signal and dedicated per-section signals
  * (each per-section `Signal[IO, A]` only emits on `.discrete` when that specific section's value changes).
  */
final class ConfigRegistry private[config] (
    val snapshot: Signal[IO, ConfigSnapshot],
    private val sectionRefs: Map[String, SignallingRef[IO, Any]]
):
  def signal[A](section: ConfigSection[A]): Signal[IO, A] =
    sectionRefs
      .getOrElse(
        section.key,
        throw new IllegalArgumentException(s"Unregistered config section '${section.key}'")
      )
      .asInstanceOf[Signal[IO, A]]

  def get[A](section: ConfigSection[A]): IO[A] =
    signal(section).get
