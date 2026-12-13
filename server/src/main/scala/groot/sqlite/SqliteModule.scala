package groot.sqlite

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import org.sqlite.SQLiteException

object SqliteModule extends GrootModule[SqliteService, SqliteConfig]("sqlite", SqliteConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, SqliteConfig]): Resource[IO, SqliteService] =
    SqliteService.resource(ctx.home.resolve("sqlite"), config = cfg.get, kv = Some(ctx.kv))

  override def routes(service: SqliteService): CommandsScope ?=> Unit = commands("sqlite") {
    description("Manage named SQLite databases and execute SQL on the server")
    exposeOn(cli, codemode, graaljs)
    errorResponses(
      400 -> "Invalid environment, database file or SQL",
      404 -> "Environment not found",
      409 -> "Environment already exists or SQL constraint failed",
      413 -> "SQL result exceeds the response limits",
      503 -> "Database is busy or locked"
    ) {
      case e: InvalidSqlite      => (400, "invalid_sqlite", e.getMessage)
      case e: MissingEnvironment => (404, "not_found", e.getMessage)
      case e: EnvironmentExists  => (409, "environment_exists", e.getMessage)
      case e: SqliteResultLimit  => (413, "result_limit", e.getMessage)
      case e: SQLiteException =>
        (e.getResultCode.code & 0xff) match
          case 5 | 6 => (503, "sqlite_busy", e.getMessage)
          case 19    => (409, "sqlite_constraint", e.getMessage)
          case 18    => (413, "result_limit", e.getMessage)
          case _     => (400, "sqlite_error", e.getMessage)
      case e: java.nio.file.InvalidPathException => (400, "invalid_path", e.getMessage)
      case e: java.io.IOException                => (400, "database_io", e.getMessage)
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
      description("Execute SQL statements on one connection and return each result; transactions can be explicit")
      val env = param[String]("env", "Registered environment name") { minLength(1) }
      val sql = param[String]("sql", "SQL statement or script; rows are positional, blobs use base64, large integers use decimal strings") { minLength(1); logSkip() }
      handle { service.execute(env.value, sql.value) }
    }
  }
