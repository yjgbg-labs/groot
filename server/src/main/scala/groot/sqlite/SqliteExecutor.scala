package groot.sqlite

import cats.effect.{IO, Resource}
import io.circe.Json
import java.sql.{DriverManager, PreparedStatement, ResultSet, Types}
import java.nio.file.Path
import java.util.Base64
import java.util.concurrent.atomic.AtomicBoolean
import org.sqlite.{ProgressHandler, SQLiteConfig, SQLiteConnection, SQLiteOpenMode}
import scala.collection.immutable.VectorMap
import scala.util.Using

private[sqlite] object SqliteExecutor:
  /** URI encoding preserves literal ?, # and Unicode in filenames; missing databases are never created. */
  def open(path: Path, readOnly: Boolean = false, busyTimeoutMs: Int = 5000): SQLiteConnection =
    Class.forName("org.sqlite.JDBC")
    val config = new SQLiteConfig
    config.setReadOnly(readOnly)
    config.resetOpenMode(SQLiteOpenMode.CREATE)
    config.setBusyTimeout(busyTimeoutMs)
    config.enforceForeignKeys(true)
    DriverManager.getConnection(s"jdbc:sqlite:${path.toUri.toASCIIString}", config.toProperties).asInstanceOf[SQLiteConnection]

  private def withConnection[A](path: Path, cfg: SqliteConfig)(work: (SQLiteConnection, AtomicBoolean) => A): IO[A] =
    Resource.fromAutoCloseable(IO.blocking(open(path, busyTimeoutMs = cfg.busyTimeoutMs))).use { connection =>
      // A cancelled observer interrupts the native worker and waits for it before closing the connection.
      IO.uncancelable { poll =>
        val cancelled = new AtomicBoolean(false)
        for
          _ <- IO.blocking {
            ProgressHandler.setHandler(connection, 1000, new ProgressHandler {
              protected def progress(): Int = if cancelled.get() then 1 else 0
            })
          }
          worker <- IO.blocking(work(connection, cancelled))
            .guarantee(IO.blocking(ProgressHandler.clearHandler(connection))).attempt.start
          result <- poll(worker.joinWithNever).onCancel(
            IO { cancelled.set(true); connection.getDatabase.interrupt() } *> worker.join.void)
          value <- IO.fromEither(result)
        yield value
      }
    }

  def execute(path: Path, sql: String, params: Vector[Json] = Vector.empty, cfg: SqliteConfig = SqliteConfig()): IO[ExecuteResult] = IO.defer {
    val statements = SqlStatements.split(sql)
    if params.nonEmpty && statements.size != 1 then
      throw InvalidSqlite("Parameterized sqlite.execute accepts exactly one SQL statement; use sqlite.batch for batch writes")
    withConnection(path, cfg) { (connection, cancelled) =>
      if params.nonEmpty then runParameterized(connection, statements.head, params, cancelled)
      else runScript(connection, statements, cancelled)
    }
  }

  def batch(path: Path, sql: String, batchParams: Vector[Vector[Json]], cfg: SqliteConfig = SqliteConfig()): IO[BatchResult] = IO.defer {
    val statements = SqlStatements.split(sql)
    if statements.size != 1 then
      throw InvalidSqlite("sqlite.batch accepts exactly one SQL statement")
    withConnection(path, cfg) { (connection, cancelled) =>
      runBatch(connection, statements.head, batchParams, cancelled)
    }
  }

  private def checkCancelled(cancelled: AtomicBoolean): Unit =
    if cancelled.get() then throw new InterruptedException("SQLite execution cancelled")

  private def runScript(connection: SQLiteConnection, statements: Vector[String], cancelled: AtomicBoolean): ExecuteResult =
    var totalChanges = 0L
    var lastRows = Vector.empty[Map[String, Json]]
    statements.foreach { stmtSql =>
      checkCancelled(cancelled)
      Using.resource(connection.createStatement()) { statement =>
        val before = connection.getDatabase.total_changes()
        if statement.execute(stmtSql) then
          Using.resource(statement.getResultSet) { rs =>
            lastRows = readRows(rs, cancelled)
          }
        totalChanges += (connection.getDatabase.total_changes() - before)
      }
    }
    ExecuteResult(lastRows, totalChanges)

  private def runParameterized(
      connection: SQLiteConnection,
      sql: String,
      params: Vector[Json],
      cancelled: AtomicBoolean
  ): ExecuteResult =
    checkCancelled(cancelled)
    Using.resource(connection.prepareStatement(sql)) { ps =>
      bindParams(ps, params)
      val before = connection.getDatabase.total_changes()
      val rows =
        if ps.execute() then Using.resource(ps.getResultSet)(rs => readRows(rs, cancelled))
        else Vector.empty[Map[String, Json]]
      val changes = connection.getDatabase.total_changes() - before
      ExecuteResult(rows, changes)
    }

  private def runBatch(
      connection: SQLiteConnection,
      sql: String,
      batchParams: Vector[Vector[Json]],
      cancelled: AtomicBoolean
  ): BatchResult =
    checkCancelled(cancelled)
    if batchParams.isEmpty then
      // Validate statement syntax even on empty batch
      Using.resource(connection.prepareStatement(sql))(_ => ())
      BatchResult(0L)
    else
      Using.resource(connection.createStatement())(_.execute("BEGIN IMMEDIATE"))
      var committed = false
      try
        val before = connection.getDatabase.total_changes()
        Using.resource(connection.prepareStatement(sql)) { ps =>
          val expected = ps.getParameterMetaData.getParameterCount
          batchParams.foreach { rowParams =>
            checkCancelled(cancelled)
            ps.clearParameters()
            bindParamsWithExpected(ps, rowParams, expected)
            if ps.execute() then Using.resource(ps.getResultSet)(_ => ())
          }
        }
        val changes = connection.getDatabase.total_changes() - before
        Using.resource(connection.createStatement())(_.execute("COMMIT"))
        committed = true
        BatchResult(changes)
      finally
        if !committed then
          try Using.resource(connection.createStatement())(_.execute("ROLLBACK"))
          catch case _: Throwable => ()

  private def bindParams(ps: PreparedStatement, params: Vector[Json]): Unit =
    val expected = ps.getParameterMetaData.getParameterCount
    bindParamsWithExpected(ps, params, expected)

  private def bindParamsWithExpected(ps: PreparedStatement, params: Vector[Json], expected: Int): Unit =
    if params.size != expected then
      throw InvalidSqlite(s"Expected $expected SQL parameters, got ${params.size}")
    var i = 0
    while i < expected do
      val idx = i + 1
      val value = params(i)
      if value.isNull then ps.setNull(idx, Types.NULL)
      else
        value.asBoolean match
          case Some(b) => ps.setInt(idx, if b then 1 else 0)
          case None =>
            value.asNumber match
              case Some(num) =>
                num.toLong match
                  case Some(l) => ps.setLong(idx, l)
                  case None =>
                    if num.toBigDecimal.exists(_.isWhole) then
                      throw InvalidSqlite(s"SQL integer parameter at index $idx exceeds 64-bit range")
                    val d = num.toDouble
                    if !d.isFinite then throw InvalidSqlite(s"Non-finite numeric SQL parameter at index $idx")
                    ps.setDouble(idx, d)
              case None =>
                value.asString match
                  case Some(s) => ps.setString(idx, s)
                  case None =>
                    value.asObject match
                      case Some(obj) if obj.size == 1 && obj.contains("base64") =>
                        val b64 = obj("base64").flatMap(_.asString).getOrElse(
                          throw InvalidSqlite(s"Invalid base64 BLOB object at parameter index $idx")
                        )
                        val bytes =
                          try Base64.getDecoder.decode(b64)
                          catch case _: IllegalArgumentException =>
                            throw InvalidSqlite(s"Invalid base64 encoding at parameter index $idx")
                        ps.setBytes(idx, bytes)
                      case _ =>
                        throw InvalidSqlite(s"Unsupported SQL parameter at index $idx: arrays/objects must be serialized as JSON strings")
      i += 1

  private def readRows(result: ResultSet, cancelled: AtomicBoolean): Vector[Map[String, Json]] =
    val metadata = result.getMetaData
    val colCount = metadata.getColumnCount
    val columns = (1 to colCount).map(metadata.getColumnLabel).toArray
    val rows = Vector.newBuilder[Map[String, Json]]
    while result.next() do
      checkCancelled(cancelled)
      var builder = VectorMap.empty[String, Json]
      var c = 0
      while c < colCount do
        builder = builder.updated(columns(c), cell(result, c + 1))
        c += 1
      rows += builder
    rows.result()

  private def cell(rows: ResultSet, index: Int): Json = rows.getObject(index) match
    case null => Json.Null
    case value: java.lang.Integer => Json.fromInt(value.intValue())
    case value: java.lang.Long =>
      val number = value.longValue()
      if number >= -9007199254740991L && number <= 9007199254740991L then Json.fromLong(number)
      else Json.fromString(number.toString)
    case value: java.lang.Double =>
      if value.isNaN then Json.Null
      else if value.isInfinite then Json.fromString(value.toString)
      else Json.fromDoubleOrNull(value.doubleValue())
    case value: Array[Byte] => Json.obj("base64" -> Json.fromString(Base64.getEncoder.encodeToString(value)))
    case value: String => Json.fromString(value)
    case other => throw new IllegalStateException(s"Unsupported SQLite value: ${other.getClass.getName}")
