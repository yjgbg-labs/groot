package groot.sqlite

import cats.effect.{IO, Resource}
import cats.effect.std.Mutex
import cats.syntax.all.*
import groot.kv.KvService
import io.circe.Json
import java.nio.file.{Files, Path}
import java.util.UUID
import scala.util.Using

/** The registry is serialized in KV (`sqlite:environments`); each SQL request owns an independent connection to its selected database. */
final class SqliteService private (
    directory: Path,
    kv: KvService,
    private var entries: Map[String, SqliteEnvironment],
    mutex: Mutex[IO],
    config: IO[SqliteConfig] = IO.pure(SqliteConfig())
):
  private def serial[A](action: => IO[A]): IO[A] = mutex.lock.surround(IO.uncancelable(_ => IO.defer(action)))

  private def validateName(name: String): Unit =
    if name.trim.isEmpty || name.contains('\u0000') || name.codePointCount(0, name.length) > 128 then
      throw InvalidSqlite("Environment name must be non-blank, without NUL bytes, and at most 128 characters")

  private def available(name: String): Unit =
    validateName(name)
    if entries.contains(name) then throw EnvironmentExists(name)

  private def save(next: Map[String, SqliteEnvironment]): IO[Unit] =
    kv.putJson(SqliteService.RegistryKey, next.values.toVector.sortBy(_.name))

  def list: IO[Vector[SqliteEnvironment]] = serial {
    IO(entries.values.toVector.sortBy(_.name))
  }

  def add(name: String): IO[SqliteEnvironment] = serial {
    for
      _ <- IO(available(name))
      path <- IO.blocking {
        val p = directory.resolve("databases").resolve(s"${UUID.randomUUID()}.sqlite3")
        Files.createFile(p)
        try
          Using.resource(SqliteExecutor.open(p)) { connection =>
            Using.resource(connection.createStatement())(_.execute("PRAGMA user_version=0"))
          }
          p
        catch
          case error: Throwable => Files.deleteIfExists(p); throw error
      }
      env = SqliteEnvironment(name, path.toString, true)
      next = entries.updated(name, env)
      _ <- save(next).onError { case _ => IO.blocking { Files.deleteIfExists(path); () } }
      _ <- IO { entries = next }
    yield env
  }

  def importDatabase(name: String, file: String): IO[SqliteEnvironment] = serial {
    for
      _ <- IO(available(name))
      path <- IO.blocking {
        val input = Path.of(file)
        if !input.isAbsolute || !Files.isRegularFile(input) then
          throw InvalidSqlite("Import path must be an existing absolute database file on the server")
        val resolved = input.toRealPath()
        // Validate the file using a read-only connection, including live WAL data.
        Using.resource(SqliteExecutor.open(resolved, readOnly = true)) { connection =>
          Using.resource(connection.createStatement()) { statement =>
            Using.resource(statement.executeQuery("PRAGMA schema_version"))(_.next())
          }
        }
        resolved
      }
      env = SqliteEnvironment(name, path.toString, false)
      next = entries.updated(name, env)
      _ <- save(next)
      _ <- IO { entries = next }
    yield env
  }

  /** Remove only the binding: files and in-flight executions retain their independent lifetimes. */
  def delete(name: String): IO[Unit] = serial {
    for
      _ <- IO { if !entries.contains(name) then throw MissingEnvironment(name) }
      next = entries - name
      _ <- save(next)
      _ <- IO { entries = next }
    yield ()
  }

  def execute(env: String, sql: String, params: Vector[Json] = Vector.empty): IO[ExecuteResult] =
    for
      cfg <- config
      environment <- serial(IO(entries.getOrElse(env, throw MissingEnvironment(env))))
      res <- SqliteExecutor.execute(Path.of(environment.path), sql, params, cfg)
    yield res

  def batch(env: String, sql: String, params: Vector[Vector[Json]]): IO[BatchResult] =
    for
      cfg <- config
      environment <- serial(IO(entries.getOrElse(env, throw MissingEnvironment(env))))
      res <- SqliteExecutor.batch(Path.of(environment.path), sql, params, cfg)
    yield res

object SqliteService:
  val RegistryKey = "sqlite:environments"

  def resource(
      directory: Path = groot.core.config.ApplicationConfig.defaultHome.resolve("sqlite"),
      config: IO[SqliteConfig] = IO.pure(SqliteConfig()),
      kv: Option[KvService] = None
  ): Resource[IO, SqliteService] =
    val home = directory.toAbsolutePath.normalize()
    val kvStore = kv.getOrElse(KvService.forHome(home))
    for
      _ <- Resource.eval(IO.blocking(Files.createDirectories(home.resolve("databases"))))
      _ <- groot.core.config.FileLock.exclusive(home.resolve("serve.lock"), new IllegalStateException(s"A SQLite service already owns $home"))
      initial <- Resource.eval {
        kvStore.decodeJson[Vector[SqliteEnvironment]](RegistryKey).flatMap {
          case None => IO.pure(Map.empty[String, SqliteEnvironment])
          case Some(Right(values)) => IO.pure(values.map(e => e.name -> e).toMap)
          case Some(Left(err)) => IO.raiseError(InvalidSqlite(s"Cannot read $RegistryKey: $err"))
        }
      }
      mutex <- Resource.eval(Mutex[IO])
    yield new SqliteService(home, kvStore, initial, mutex, config)
