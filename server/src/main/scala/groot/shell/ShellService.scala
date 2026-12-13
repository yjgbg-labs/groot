package groot.shell

import cats.effect.{Deferred, IO, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import framework.model.JsonModel
import groot.graaljs.{InvalidGraalTask, Validation}
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}

/** Registry changes are atomic. Executions lease their environment, independently of later deletion/recreation. */
final class ShellService private (
    home: Path,
    ssh: String,
    mutex: Mutex[IO],
    config: IO[ShellConfig] = IO.pure(ShellConfig())
):
  import ShellService.*
  private class Entry(val environment: ShellEnvironment, val run: Run, val release: IO[Unit], val closed: Deferred[IO, Unit]):
    var users = 0
    var retired = false
  private var entries = Map.empty[String, Entry]
  private var retired = Set.empty[Entry]
  private var stopping = false

  private def serial[A](action: => IO[A]): IO[A] = mutex.lock.surround(IO.uncancelable(_ => IO.defer(action)))
  private def ensureOpen(): Unit = if stopping then throw ShellFailure("invalid_shell", "Shell service is shutting down")
  private def find(name: String): Entry = entries.getOrElse(name, throw ShellFailure("shell_not_found", s"No shell environment named $name"))

  private def create(environment: ShellEnvironment): IO[Entry] = for
    curSsh <- if ssh == "/usr/bin/ssh" then config.map(_.sshExecutable) else IO.pure(ssh)
    allocated <- ShellExecutor.resource(home.resolve("ssh"), environment, curSsh, config).allocated
    (executor, release) = allocated
    closed <- Deferred[IO, Unit]
  yield new Entry(environment, executor.execute, release, closed)

  private def save(values: Vector[ShellEnvironment]): IO[Unit] = IO.blocking {
    val path = home.resolve("environments.json")
    val temporary = Files.createTempFile(home, ".environments-", ".tmp")
    try
      Files.writeString(temporary, JsonModel[ShellRegistry].encoder(ShellRegistry(1, values.sortBy(_.name))).spaces2 + "\n")
      Files.move(temporary, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    finally Files.deleteIfExists(temporary)
  }

  private def initialize(initial: Vector[ShellEnvironment]): IO[Unit] = serial {
    for
      values <- IO.blocking {
        val path = home.resolve("environments.json")
        val values = if Files.exists(path) then
          val registry = io.circe.parser.parse(Files.readString(path)).flatMap(JsonModel[ShellRegistry].decoder.decodeJson)
            .fold(error => throw ShellFailure("invalid_shell", s"Cannot read $path: ${error.getMessage}"), identity)
          if registry.version != 1 then throw ShellFailure("invalid_shell", s"Unsupported shell registry version: ${registry.version}")
          registry.environments
        else initial
        values.foreach(validateEnvironment)
        if values.map(_.name).distinct.size != values.size then throw ShellFailure("invalid_shell", "Duplicate shell environment names")
        values
      }
      _ <- values.traverse_(value => create(value).flatMap(entry => IO { entries += value.name -> entry }))
      _ <- save(values)
    yield ()
  }

  def list: IO[Vector[ShellEnvironment]] = serial(IO { ensureOpen(); entries.valuesIterator.map(_.environment).toVector.sortBy(_.name) })

  def add(environment: ShellEnvironment): IO[ShellEnvironment] = serial {
    for
      _ <- IO {
        ensureOpen()
        validateEnvironment(environment)
        if entries.contains(environment.name) then throw ShellFailure("shell_exists", s"Shell environment already exists: ${environment.name}")
      }
      entry <- create(environment)
      _ <- save(entries.valuesIterator.map(_.environment).toVector :+ environment).onError { case _ => entry.release }
      _ <- IO { entries += environment.name -> entry }
    yield environment
  }

  private def closeIfIdle(entry: Entry): IO[Unit] =
    if entry.retired && entry.users == 0 then
      entry.release.guarantee(entry.closed.complete(()).void *> IO { retired -= entry })
    else IO.unit

  def delete(name: String): IO[Unit] = serial {
    for
      entry <- IO { ensureOpen(); find(name) }
      _ <- save(entries.valuesIterator.filterNot(_ eq entry).map(_.environment).toVector)
      _ <- IO { entries -= name; entry.retired = true; retired += entry }
      _ <- closeIfIdle(entry)
    yield ()
  }

  def execute(request: ShellRequest): IO[ShellResult] =
    config.flatMap { cfg =>
      Resource.make(serial(IO {
        ensureOpen()
        validateScript(request, cfg.maxScriptBytes)
        val entry = find(request.env)
        if request.cwd.nonEmpty && entry.environment.target.nonEmpty then throw ShellFailure("invalid_shell", "cwd is supported for local Bash only; use cd or Set-Location in remote scripts")
        entry.users += 1
        entry
      }))(entry => serial(IO { entry.users -= 1 } *> IO.defer(closeIfIdle(entry))))
        .use(_.run(request))
    }

  private def close: IO[Unit] = serial {
    IO {
      stopping = true
      val all = (entries.values.toSet ++ retired).toVector
      entries = Map.empty
      all.foreach { entry => entry.retired = true; retired += entry }
      all
    }.flatTap(_.traverse_(closeIfIdle))
  }.flatMap(_.traverse_(_.closed.get))

object ShellService:
  private type Run = ShellRequest => IO[ShellResult]
  private val maxBytes = ShellExecutor.maxBytes

  private def duration(value: String): Long =
    try Validation.durationMs("timeout", value)
    catch case error: InvalidGraalTask => throw ShellFailure("invalid_shell", error.getMessage)

  private def validateEnvironment(environment: ShellEnvironment): Unit =
    if environment.name.trim.isEmpty || environment.name.contains('\u0000') || environment.name.codePointCount(0, environment.name.length) > 128 then
      throw ShellFailure("invalid_shell", "Environment name must be nonblank, without NUL bytes, and at most 128 characters")
    environment.target.foreach { target =>
      if target.isEmpty || target.startsWith("-") || target.exists(c => c.isWhitespace || c == '\u0000') then
        throw ShellFailure("invalid_shell", "Invalid SSH target")
    }
    if environment.target.isEmpty && environment.shell != ShellKind.bash then
      throw ShellFailure("invalid_shell", "Local environments use Bash; Zsh and PowerShell require an SSH target")
    if duration(environment.idle) < 1000 then throw ShellFailure("invalid_shell", "SSH idle timeout must be at least one second")

  private def validateScript(request: ShellRequest, maxScript: Int = maxBytes): Unit =
    if request.script.stripPrefix("\uFEFF").trim.isEmpty || request.script.contains('\u0000') then
      throw ShellFailure("invalid_shell", "script must be nonblank and contain no NUL")
    if request.script.getBytes(UTF_8).length > maxScript then throw ShellFailure("shell_limit", s"Shell script exceeds ${maxScript / 1024} KiB")
    duration(request.timeout)
    ()

  /** Seed default environments when environments.json does not exist yet. Persisted changes, including deletions, win on later starts. */
  def defaults: Vector[ShellEnvironment] = Vector(
    ShellEnvironment("local"),
    ShellEnvironment("windows", ShellKind.powershell, Some("windows"), "5m"),
    ShellEnvironment("mac", ShellKind.zsh, Some("weichenglong@100.64.0.5"), "5m"),
    ShellEnvironment("r6s", ShellKind.bash, Some("router@100.64.0.7"), "5m")
  )

  def resource(
      home: Path = groot.schedule.Store.defaultHome.resolve("shell"),
      initial: Vector[ShellEnvironment] = defaults,
      ssh: String = "/usr/bin/ssh",
      config: IO[ShellConfig] = IO.pure(ShellConfig())
  ): Resource[IO, ShellService] = for
    directory <- Resource.eval(IO(home.toAbsolutePath.normalize()))
    _ <- Resource.make(IO.blocking {
      Files.createDirectories(directory)
      val channel = FileChannel.open(directory.resolve("serve.lock"), StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      try
        if channel.tryLock() == null then throw new IllegalStateException(s"A shell service already owns $directory")
        channel
      catch
        case error: Throwable =>
          channel.close()
          throw error
    })(channel => IO.blocking(channel.close()))
    mutex <- Resource.eval(Mutex[IO])
    service <- Resource.make(IO(new ShellService(directory, ssh, mutex, config)))(_.close)
    _ <- Resource.eval(service.initialize(initial))
  yield service
