package groot.sqlite

import cats.effect.{IO, Resource}
import framework.http.ErrorBody
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import groot.{Configured, GrootHome, GrootModule}
import groot.core.config.ConfigRegistry
import groot.kv.KvService
import org.sqlite.SQLiteException

object SqliteModule extends GrootModule[(GrootHome, KvService), SqliteService], Configured["sqlite", SqliteConfig]:
  override def service(in: (GrootHome, KvService)): ConfigRegistry ?=> Resource[IO, SqliteService] =
    val (home, kv) = in
    SqliteService.resource(home.resolve("sqlite"), config = currentConfig, kv = Some(kv))

  override def routes(service: SqliteService): CommandsScope ?=> Unit = commands("sqlite") {
    description("Manage named SQLite databases and execute SQL on the server")
    exposeOn(cli, codemode, graaljs)
    val invalid = response.json[ErrorBody](400) { description("Invalid environment, database file, SQL or parameters") }
    val missing = response.json[ErrorBody](404) { description("Environment not found") }
    val conflict = response.json[ErrorBody](409) { description("Environment already exists or SQL constraint failed") }
    val busy = response.json[ErrorBody](503) { description("Database is busy or locked") }
    recover {
      case error: InvalidSqlite => invalid(ErrorBody("invalid_sqlite", error.getMessage))
      case error: MissingEnvironment => missing(ErrorBody("not_found", error.getMessage))
      case error: EnvironmentExists => conflict(ErrorBody("environment_exists", error.getMessage))
      case error: SQLiteException => (error.getResultCode.code & 0xff) match
        case 5 | 6 => busy(ErrorBody("sqlite_busy", error.getMessage))
        case 19 => conflict(ErrorBody("sqlite_constraint", error.getMessage))
        case _ => invalid(ErrorBody("sqlite_error", error.getMessage))
      case error: java.nio.file.InvalidPathException => invalid(ErrorBody("invalid_path", error.getMessage))
      case error: java.io.IOException => invalid(ErrorBody("database_io", error.getMessage))
    }

    commands("env") {
      description("Create and register database environments; deleting an environment preserves its file")
      command[Vector[SqliteEnvironment]]("list") {
        description("List registered environment names and database paths")
        handle { service.list }
      }
      command[SqliteEnvironment]("add") {
        description("Create an empty managed SQLite database and register its name")
        val name = param[String]("name", "Environment name") { minLength(1); maxLength(128) }
        handle { service.add(name.value) }
      }
      command[SqliteEnvironment]("import") {
        description("Register an existing SQLite file in place, including live WAL data")
        val name = param[String]("name", "Environment name") { minLength(1); maxLength(128) }
        val path = param[String]("path", "Absolute existing database path on the server") { minLength(1) }
        handle { service.importDatabase(name.value, path.value) }
      }
      command[Unit]("delete") {
        description("Remove an environment binding while retaining the database file")
        val name = param[String]("name", "Environment name") { minLength(1) }
        handle { service.delete(name.value) }
      }
    }

    command[ExecuteResult]("execute") {
      description("Execute SQL on one connection and return object rows and change count; supports ? parameters or multi-statement scripts")
      val req = body[ExecuteRequest]("Target environment, SQL statement or script, and optional positional ? parameters") { logSkip() }
      handle { service.execute(req.value.env, req.value.sql, req.value.params) }
    }

    command[BatchResult]("batch") {
      description("Execute one parameterized SQL statement across a batch of parameter rows atomically in a single transaction")
      val req = body[BatchRequest]("Target environment, single parameterized SQL statement, and positional ? parameter rows") { logSkip() }
      handle { service.batch(req.value.env, req.value.sql, req.value.params) }
    }
  }
