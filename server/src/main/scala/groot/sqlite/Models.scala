package groot.sqlite

import framework.model.JsonModel
import framework.validation.*
import io.circe.Json

final case class SqliteConfig(
    @positive busyTimeoutMs: Int = 5000
) derives JsonModel, Validator

case class SqliteEnvironment(name: String, path: String, managed: Boolean) derives JsonModel

final case class ExecuteRequest(
    @nonBlank env: String,
    @nonBlank sql: String,
    params: Vector[Json] = Vector.empty
) derives JsonModel, Validator

final case class BatchRequest(
    @nonBlank env: String,
    @nonBlank sql: String,
    params: Vector[Vector[Json]]
) derives JsonModel, Validator

case class ExecuteResult(rows: Vector[Map[String, Json]], changes: Long) derives JsonModel
case class BatchResult(changes: Long) derives JsonModel

case class InvalidSqlite(message: String) extends RuntimeException(message)
case class MissingEnvironment(name: String) extends RuntimeException(s"No SQLite environment named $name")
case class EnvironmentExists(name: String) extends RuntimeException(s"SQLite environment already exists: $name")
