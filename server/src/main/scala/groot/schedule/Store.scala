package groot.schedule

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import framework.model.JsonModel
import io.circe.parser.parse
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}

class Store(val home: Path):
  val configPath: Path = home.resolve("schedule.json")
  private val directory = home.resolve("schedule")
  private val stateDir = directory.resolve("state")

  private def read[A: JsonModel](path: Path): A =
    val model = JsonModel[A]
    parse(Files.readString(path)).flatMap(model.decoder.decodeJson).fold(
      error => throw InvalidSchedule(s"Cannot read $path: ${error.getMessage}"), identity)

  private def write[A: JsonModel](path: Path, value: A): Unit =
    Files.createDirectories(path.getParent)
    val temporary = Files.createTempFile(path.getParent, ".schedule-", ".tmp")
    try
      Files.writeString(temporary, JsonModel[A].encoder(value).spaces2 + "\n")
      Files.move(temporary, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    finally Files.deleteIfExists(temporary)

  def initialize: IO[Unit] = IO.blocking {
    if !Files.exists(configPath) then write(configPath, ScheduleConfig.empty)
    Validation.config(read[ScheduleConfig](configPath))
  }

  def config: IO[ScheduleConfig] = IO.blocking {
    val value = read[ScheduleConfig](configPath)
    Validation.config(value)
    value
  }

  def writeConfig(value: ScheduleConfig): IO[Unit] = IO.blocking {
    Validation.config(value)
    write(configPath, value)
  }

  private def statePath(name: String): Path = stateDir.resolve(Store.fileName(name) + ".json")

  def state(name: String): IO[JobState] = IO.blocking {
    val path = statePath(name)
    if !Files.exists(path) then JobState()
    else
      val value = read[JobState](path)
      if value.lastExitCode.exists(_ < 0) then throw InvalidSchedule(s"Invalid exit code in $path")
      value
  }

  def writeState(name: String, value: JobState): IO[Unit] = IO.blocking(write(statePath(name), value))
  def removeState(name: String): IO[Unit] = IO.blocking { Files.deleteIfExists(statePath(name)); () }

  def ownership: Resource[IO, Unit] =
    Resource.make(IO.blocking {
      Files.createDirectories(directory)
      val channel = FileChannel.open(directory.resolve("serve.lock"), StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      try
        val lock = channel.tryLock()
        if lock == null then throw InvalidSchedule(s"A scheduler already owns $home")
        channel
      catch
        case error: Throwable => channel.close(); throw error
    })(channel => IO.blocking(channel.close())).void

object Store:
  def defaultHome: Path = Path.of(sys.env.getOrElse("GROOT_HOME",
    Path.of(sys.env.getOrElse("XDG_CONFIG_HOME", Path.of(sys.props("user.home"), ".config").toString), "groot").toString))

  // Match encodeURIComponent used by Groot, including UTF-8 and escaped slash names.
  def fileName(name: String): String = name.getBytes(UTF_8).map { byte =>
    val value = byte & 0xff
    if (value >= 'a' && value <= 'z') || (value >= 'A' && value <= 'Z') || (value >= '0' && value <= '9') || "-_.!~*'()".contains(value.toChar) then
      value.toChar.toString
    else f"%%$value%02X"
  }.mkString
