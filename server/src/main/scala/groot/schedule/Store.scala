package groot.schedule

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import groot.core.kv.KvService
import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardOpenOption}

class Store(val home: Path, kv: Option[KvService] = None):
  private val kvStore: KvService = kv.getOrElse(KvService.forHome(home))
  private val directory = home.resolve("schedule")

  private def readValidatedConfig: IO[ScheduleConfig] =
    kvStore.decodeJson[ScheduleConfig](Store.ConfigKey).map {
      case Some(Right(value)) =>
        Validation.config(value)
        value
      case Some(Left(err)) =>
        throw InvalidSchedule(s"Cannot read ${Store.ConfigKey}: $err")
      case None =>
        ScheduleConfig.empty
    }

  def initialize: IO[Unit] =
    kvStore.get(Store.ConfigKey).flatMap {
      case None    => kvStore.putJson(Store.ConfigKey, ScheduleConfig.empty)
      case Some(_) => readValidatedConfig.void
    }

  def config: IO[ScheduleConfig] = readValidatedConfig

  def writeConfig(value: ScheduleConfig): IO[Unit] =
    IO(Validation.config(value)) *> kvStore.putJson(Store.ConfigKey, value)

  def state(name: String): IO[JobState] =
    val key = Store.stateKey(name)
    kvStore.decodeJson[JobState](key).map {
      case None => JobState()
      case Some(Right(value)) =>
        if value.lastExitCode.exists(_ < 0) then throw InvalidSchedule(s"Invalid exit code in $key")
        value
      case Some(Left(err)) =>
        throw InvalidSchedule(s"Cannot read $key: $err")
    }

  def writeState(name: String, value: JobState): IO[Unit] =
    kvStore.putJson(Store.stateKey(name), value)

  def removeState(name: String): IO[Unit] =
    kvStore.clear(Store.stateKey(name)).void

  def ownership: Resource[IO, Unit] =
    groot.core.config.FileLock.exclusive(directory.resolve("serve.lock"), InvalidSchedule(s"A scheduler already owns $home"))

object Store:
  val ConfigKey = "schedule:config"
  val StatePrefix = "schedule:state:"

  def stateKey(name: String): String = s"$StatePrefix$name"

  def defaultHome: Path = groot.core.config.ApplicationConfig.defaultHome
