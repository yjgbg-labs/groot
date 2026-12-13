package groot.core.graaljs

import cats.effect.{IO, Resource}
import framework.model.JsonModel
import io.circe.Json
import io.circe.parser.parse
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardOpenOption}
import java.security.MessageDigest
import java.sql.{Connection, DriverManager, PreparedStatement, ResultSet, Types}
import java.util.HexFormat
import scala.util.Using
import scala.util.control.NonFatal

/**
 * Normalized v2 SQLite store (`PRAGMA user_version = 2`):
 * - `sources(sha256 PRIMARY KEY, content)` deduplicates repeated JavaScript sources.
 * - `tasks` stores typed relational columns and optional JSON return values without legacy JSON blobs.
 */
private[graaljs] final class GraalStore(val directory: Path, connection: Connection):
  private val resourceModel = JsonModel[Map[String, Double]]
  private def sql[A](f: Connection => A): IO[A] = IO.blocking(connection.synchronized(f(connection)))

  private def encodeResource(values: Map[String, Double]): String =
    resourceModel.encoder(values).noSpaces

  private def decodeResource(text: String): Map[String, Double] =
    parse(text).flatMap(resourceModel.decoder.decodeJson).fold(throw _, identity)

  private def readTask(rows: ResultSet): GraalTask =
    val id = rows.getString(1)
    val state = rows.getString(2)
    val cpuLimitMs = rows.getLong(3)
    val timeoutMs = rows.getLong(4)
    val memoryLimitBytes = rows.getLong(5)
    val createdAt = rows.getString(6)
    val startedAt = Option(rows.getString(7))
    val finishedAt = Option(rows.getString(8))
    val rawCpu = rows.getDouble(9)
    val cpuTimeMs = if rows.wasNull() then None else Some(rawCpu)
    val elapsedTimeMs = rows.getDouble(10)
    val rawRun = rows.getDouble(11)
    val runTimeMs = if rows.wasNull() then None else Some(rawRun)
    val errCode = Option(rows.getString(12))
    val errMsg = Option(rows.getString(13))
    val error = for c <- errCode; m <- errMsg yield TaskError(c, m)
    val resource = decodeResource(rows.getString(14))
    val hasResult = rows.getInt(15) != 0
    GraalTask(
      id = id,
      state = state,
      cpuLimitMs = cpuLimitMs,
      timeoutMs = timeoutMs,
      memoryLimitBytes = memoryLimitBytes,
      createdAt = createdAt,
      startedAt = startedAt,
      finishedAt = finishedAt,
      cpuTimeMs = cpuTimeMs,
      elapsedTimeMs = elapsedTimeMs,
      runTimeMs = runTimeMs,
      error = error,
      resource = resource,
      hasResult = hasResult
    )

  private def setOptionalString(st: PreparedStatement, index: Int, value: Option[String]): Unit =
    value match
      case Some(v) => st.setString(index, v)
      case None    => st.setNull(index, Types.VARCHAR)

  private def setOptionalDouble(st: PreparedStatement, index: Int, value: Option[Double]): Unit =
    value match
      case Some(v) => st.setDouble(index, v)
      case None    => st.setNull(index, Types.REAL)

  def insert(task: GraalTask, source: String): IO[Unit] = sql { db =>
    val hash = GraalStore.sha256Hex(source)
    val prevAuto = db.getAutoCommit
    db.setAutoCommit(false)
    try
      Using.resource(db.prepareStatement("INSERT INTO sources(sha256, content) VALUES (?, ?) ON CONFLICT(sha256) DO NOTHING")) { st =>
        st.setString(1, hash)
        st.setString(2, source)
        st.executeUpdate()
      }
      Using.resource(db.prepareStatement(
        """INSERT INTO tasks(
          |  id, state, source_sha256, cpu_limit_ms, timeout_ms, memory_limit_bytes,
          |  created_at, started_at, finished_at, cpu_time_ms, elapsed_time_ms, run_time_ms,
          |  error_code, error_message, resource_json, has_result, result_json
          |) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 0, NULL)""".stripMargin
      )) { st =>
        st.setString(1, task.id)
        st.setString(2, task.state)
        st.setString(3, hash)
        st.setLong(4, task.cpuLimitMs)
        st.setLong(5, task.timeoutMs)
        st.setLong(6, task.memoryLimitBytes)
        st.setString(7, task.createdAt)
        setOptionalString(st, 8, task.startedAt)
        setOptionalString(st, 9, task.finishedAt)
        setOptionalDouble(st, 10, task.cpuTimeMs)
        st.setDouble(11, task.elapsedTimeMs)
        setOptionalDouble(st, 12, task.runTimeMs)
        setOptionalString(st, 13, task.error.map(_.code))
        setOptionalString(st, 14, task.error.map(_.message))
        st.setString(15, encodeResource(task.resource))
        st.executeUpdate()
      }
      db.commit()
    catch
      case error: Throwable =>
        try db.rollback()
        catch case NonFatal(_) => ()
        throw error
    finally
      db.setAutoCommit(prevAuto)
  }

  def save(task: GraalTask): IO[Unit] = sql { db =>
    Using.resource(db.prepareStatement(
      """UPDATE tasks SET
        |  state = ?, started_at = ?, finished_at = ?,
        |  cpu_time_ms = ?, elapsed_time_ms = ?, run_time_ms = ?,
        |  error_code = ?, error_message = ?
        |WHERE id = ?""".stripMargin
    )) { st =>
      st.setString(1, task.state)
      setOptionalString(st, 2, task.startedAt)
      setOptionalString(st, 3, task.finishedAt)
      setOptionalDouble(st, 4, task.cpuTimeMs)
      st.setDouble(5, task.elapsedTimeMs)
      setOptionalDouble(st, 6, task.runTimeMs)
      setOptionalString(st, 7, task.error.map(_.code))
      setOptionalString(st, 8, task.error.map(_.message))
      st.setString(9, task.id)
      if st.executeUpdate() != 1 then throw MissingGraalTask(task.id)
    }
  }

  def saveTerminal(task: GraalTask, result: Option[Json]): IO[Unit] = sql { db =>
    Using.resource(db.prepareStatement(
      """UPDATE tasks SET
        |  state = ?, started_at = ?, finished_at = ?,
        |  cpu_time_ms = ?, elapsed_time_ms = ?, run_time_ms = ?,
        |  error_code = ?, error_message = ?,
        |  has_result = ?, result_json = ?
        |WHERE id = ?""".stripMargin
    )) { st =>
      st.setString(1, task.state)
      setOptionalString(st, 2, task.startedAt)
      setOptionalString(st, 3, task.finishedAt)
      setOptionalDouble(st, 4, task.cpuTimeMs)
      st.setDouble(5, task.elapsedTimeMs)
      setOptionalDouble(st, 6, task.runTimeMs)
      setOptionalString(st, 7, task.error.map(_.code))
      setOptionalString(st, 8, task.error.map(_.message))
      result match
        case Some(json) =>
          st.setInt(9, 1)
          st.setString(10, json.noSpaces)
        case None =>
          st.setInt(9, 0)
          st.setNull(10, Types.VARCHAR)
      st.setString(11, task.id)
      if st.executeUpdate() != 1 then throw MissingGraalTask(task.id)
    }
  }

  private val selectTaskColumns =
    """SELECT id, state, cpu_limit_ms, timeout_ms, memory_limit_bytes,
      |       created_at, started_at, finished_at, cpu_time_ms, elapsed_time_ms, run_time_ms,
      |       error_code, error_message, resource_json, has_result""".stripMargin

  def get(id: String): IO[GraalTask] = sql { db =>
    Using.resource(db.prepareStatement(s"$selectTaskColumns FROM tasks WHERE id = ?")) { st =>
      st.setString(1, id)
      Using.resource(st.executeQuery()) { rows =>
        if !rows.next() then throw MissingGraalTask(id)
        readTask(rows)
      }
    }
  }

  def getWithResult(id: String): IO[(GraalTask, Option[Json])] = sql { db =>
    Using.resource(db.prepareStatement(s"$selectTaskColumns, result_json FROM tasks WHERE id = ?")) { st =>
      st.setString(1, id)
      Using.resource(st.executeQuery()) { rows =>
        if !rows.next() then throw MissingGraalTask(id)
        val task = readTask(rows)
        val rawResult = Option(rows.getString(16))
        val parsed = rawResult.map(text => parse(text).fold(throw _, identity))
        (task, parsed)
      }
    }
  }

  def source(id: String): IO[String] = sql { db =>
    Using.resource(db.prepareStatement(
      """SELECT s.content
        |FROM tasks t
        |JOIN sources s ON s.sha256 = t.source_sha256
        |WHERE t.id = ?""".stripMargin
    )) { st =>
      st.setString(1, id)
      Using.resource(st.executeQuery()) { rows =>
        if !rows.next() then throw MissingGraalTask(id)
        rows.getString(1)
      }
    }
  }

  def active: IO[List[GraalTask]] = sql { db =>
    Using.resource(db.createStatement()) { st =>
      Using.resource(st.executeQuery(
        s"$selectTaskColumns FROM tasks WHERE state IN ('queued', 'running', 'cancelling') ORDER BY seq"
      )) { rows =>
        val result = List.newBuilder[GraalTask]
        while rows.next() do result += readTask(rows)
        result.result()
      }
    }
  }

private[graaljs] object GraalStore:
  val schemaVersion = 2

  def defaultHome: Path = groot.core.config.ApplicationConfig.defaultHome.resolve("graaljs")

  def sha256Hex(text: String): String =
    HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(text.getBytes(UTF_8)))

  private def createV2Tables(st: java.sql.Statement, createIndexes: Boolean): Unit =
    st.execute(
      """CREATE TABLE IF NOT EXISTS sources (
        |  sha256 TEXT PRIMARY KEY,
        |  content TEXT NOT NULL
        |) WITHOUT ROWID""".stripMargin
    )
    st.execute(
      """CREATE TABLE IF NOT EXISTS tasks (
        |  seq INTEGER PRIMARY KEY AUTOINCREMENT,
        |  id TEXT NOT NULL UNIQUE,
        |  state TEXT NOT NULL,
        |  source_sha256 TEXT NOT NULL REFERENCES sources(sha256),
        |  cpu_limit_ms INTEGER NOT NULL,
        |  timeout_ms INTEGER NOT NULL,
        |  memory_limit_bytes INTEGER NOT NULL,
        |  created_at TEXT NOT NULL,
        |  started_at TEXT,
        |  finished_at TEXT,
        |  cpu_time_ms REAL,
        |  elapsed_time_ms REAL NOT NULL,
        |  run_time_ms REAL,
        |  error_code TEXT,
        |  error_message TEXT,
        |  resource_json TEXT NOT NULL,
        |  has_result INTEGER NOT NULL CHECK (has_result IN (0, 1)),
        |  result_json TEXT,
        |  CHECK ((has_result = 0 AND result_json IS NULL) OR (has_result = 1 AND result_json IS NOT NULL)),
        |  CHECK ((error_code IS NULL AND error_message IS NULL) OR (error_code IS NOT NULL AND error_message IS NOT NULL))
        |)""".stripMargin
    )
    if createIndexes then
      st.execute("CREATE INDEX IF NOT EXISTS tasks_state_seq ON tasks(state, seq)")
    ()

  private def configureRuntimePragmas(conn: Connection): Unit =
    Using.resource(conn.createStatement()) { st =>
      st.execute("PRAGMA busy_timeout = 5000")
      st.execute("PRAGMA journal_mode = WAL")
      st.execute("PRAGMA synchronous = FULL")
      st.execute("PRAGMA foreign_keys = ON")
      ()
    }

  private def open(directory: Path): Connection =
    Class.forName("org.sqlite.JDBC")
    val dbPath = directory.resolve("tasks.sqlite3").toAbsolutePath
    val conn = DriverManager.getConnection(s"jdbc:sqlite:$dbPath")
    try
      val version = Using.resource(conn.createStatement()) { st =>
        st.execute("PRAGMA busy_timeout = 5000")
        Using.resource(st.executeQuery("PRAGMA user_version")) { row => row.next(); row.getInt(1) }
      }
      require(version == 0 || version == schemaVersion, s"Unsupported GraalJS database version: $version")
      configureRuntimePragmas(conn)
      if version == 0 then
        Using.resource(conn.createStatement()) { st =>
          createV2Tables(st, createIndexes = true)
          st.execute(s"PRAGMA user_version = $schemaVersion")
        }
      conn
    catch
      case error: Throwable =>
        try if !conn.isClosed then conn.close()
        catch case NonFatal(_) => ()
        throw error

  def resource(directory: Path): Resource[IO, GraalStore] =
    for
      _ <- Resource.make(IO.blocking {
        Files.createDirectories(directory)
        val channel = FileChannel.open(directory.resolve("serve.lock"), StandardOpenOption.CREATE, StandardOpenOption.WRITE)
        try
          if channel.tryLock() == null then throw new IllegalStateException(s"A GraalJS manager already owns $directory")
          channel
        catch
          case error: Throwable => channel.close(); throw error
      })(channel => IO.blocking(channel.close()))
      connection <- Resource.fromAutoCloseable(IO.blocking(open(directory)))
    yield new GraalStore(directory, connection)
