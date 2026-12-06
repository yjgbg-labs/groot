package groot.graaljs

import cats.effect.{IO, Resource}
import framework.model.JsonModel
import io.circe.Json
import io.circe.parser.parse
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import java.security.MessageDigest
import java.sql.{Connection, DriverManager, PreparedStatement, ResultSet, Types}
import java.util.{HexFormat, LinkedHashMap, Map as JMap, UUID}
import scala.jdk.CollectionConverters.*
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

  def defaultHome: Path = groot.schedule.Store.defaultHome.resolve("graaljs")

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

  private def cleanupLegacyLogDirs(graalDir: Path): Unit =
    def stageForDelete(dir: Path): Option[Path] =
      if Files.exists(dir) then
        val staged = dir.resolveSibling(s".${dir.getFileName}.deleting.${UUID.randomUUID().toString.take(8)}")
        try
          Files.move(dir, staged, StandardCopyOption.ATOMIC_MOVE)
          Some(staged)
        catch
          case NonFatal(_) => Some(dir)
      else None

    val targets = List.newBuilder[Path]
    stageForDelete(graalDir.resolve("logs")).foreach(targets += _)
    Option(graalDir.getParent).foreach { root =>
      stageForDelete(root.resolve("schedule").resolve("logs")).foreach(targets += _)
      if Files.isDirectory(root) then
        Using.resource(Files.list(graalDir)) { stream =>
          stream.iterator().asScala
            .filter(_.getFileName.toString.startsWith(".logs.deleting."))
            .foreach(targets += _)
        }
    }
    val pending = targets.result().distinct
    if pending.nonEmpty then
      Thread.ofPlatform().daemon().name("groot-legacy-logs-cleanup").start(() => {
        pending.foreach { root =>
          try
            if Files.exists(root) then
              Using.resource(Files.walk(root)) { walk =>
                walk.iterator().asScala.foreach { p =>
                  if !Files.isDirectory(p) then Files.deleteIfExists(p)
                }
              }
              Using.resource(Files.walk(root)) { walk =>
                walk.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
              }
          catch case NonFatal(_) => ()
        }
      })

  private def migrateV1ToV2(directory: Path, dbPath: Path, v1Conn: Connection): Connection =
    val stagingPath = directory.resolve("tasks.sqlite3.v2.migrating")
    List(stagingPath, Path.of(s"$stagingPath-wal"), Path.of(s"$stagingPath-shm")).foreach(Files.deleteIfExists)
    scribe.info(s"Starting full GraalJS SQLite v1 -> v2 migration for $dbPath")
    val startedNs = System.nanoTime()
    var migratedRows = 0L
    val insertedHashes = new java.util.HashSet[String]()
    val lruHashes = new LinkedHashMap[String, String](1024, 0.75f, true):
      override def removeEldestEntry(eldest: JMap.Entry[String, String]): Boolean = size() > 2048

    def hashSource(src: String): String =
      val cached = lruHashes.get(src)
      if cached != null then cached
      else
        val computed = sha256Hex(src)
        lruHashes.put(src, computed)
        computed

    var succeeded = false
    try
      Using.resource(DriverManager.getConnection(s"jdbc:sqlite:${stagingPath.toAbsolutePath}")) { v2Conn =>
        Using.resource(v2Conn.createStatement()) { st =>
          st.execute("PRAGMA journal_mode = OFF")
          st.execute("PRAGMA synchronous = OFF")
          st.execute("PRAGMA temp_store = MEMORY")
          st.execute("PRAGMA cache_size = -131072")
          st.execute("PRAGMA foreign_keys = OFF")
          createV2Tables(st, createIndexes = false)
        }
        v2Conn.setAutoCommit(false)

        Using.resources(
          v1Conn.createStatement(),
          v2Conn.prepareStatement("INSERT INTO sources(sha256, content) VALUES (?, ?)"),
          v2Conn.prepareStatement(
            """INSERT INTO tasks(
              |  seq, id, state, source_sha256, cpu_limit_ms, timeout_ms, memory_limit_bytes,
              |  created_at, started_at, finished_at, cpu_time_ms, elapsed_time_ms, run_time_ms,
              |  error_code, error_message, resource_json, has_result, result_json
              |) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 0, NULL)""".stripMargin
          )
        ) { (readStmt, insertSource, insertTask) =>
          readStmt.setFetchSize(5000)
          Using.resource(readStmt.executeQuery(
            """SELECT
              |  seq,
              |  id,
              |  state,
              |  source,
              |  CAST(COALESCE(json_extract(task_json, '$.cpuLimitMs'), 1000) AS INTEGER),
              |  CAST(COALESCE(json_extract(task_json, '$.timeoutMs'), 30000) AS INTEGER),
              |  CAST(COALESCE(json_extract(task_json, '$.memoryLimitBytes'), 4194304) AS INTEGER),
              |  COALESCE(json_extract(task_json, '$.createdAt'), '1970-01-01T00:00:00Z'),
              |  json_extract(task_json, '$.startedAt'),
              |  json_extract(task_json, '$.finishedAt'),
              |  CAST(json_extract(task_json, '$.cpuTimeMs') AS REAL),
              |  CAST(COALESCE(json_extract(task_json, '$.elapsedTimeMs'), 0.0) AS REAL),
              |  CAST(json_extract(task_json, '$.runTimeMs') AS REAL),
              |  json_extract(task_json, '$.error.code'),
              |  json_extract(task_json, '$.error.message'),
              |  CASE WHEN json_type(task_json, '$.resource') = 'object' THEN json_extract(task_json, '$.resource') ELSE '{}' END
              |FROM tasks
              |ORDER BY seq ASC""".stripMargin
          )) { rs =>
            var batchCount = 0
            while rs.next() do
              val seq = rs.getLong(1)
              val id = rs.getString(2)
              val state = rs.getString(3)
              val source = Option(rs.getString(4)).getOrElse("")
              val hash = hashSource(source)
              if insertedHashes.add(hash) then
                insertSource.setString(1, hash)
                insertSource.setString(2, source)
                insertSource.addBatch()

              insertTask.setLong(1, seq)
              insertTask.setString(2, id)
              insertTask.setString(3, state)
              insertTask.setString(4, hash)
              insertTask.setLong(5, rs.getLong(5))
              insertTask.setLong(6, rs.getLong(6))
              insertTask.setLong(7, rs.getLong(7))
              insertTask.setString(8, rs.getString(8))

              val startedAt = rs.getString(9)
              if startedAt != null then insertTask.setString(9, startedAt) else insertTask.setNull(9, Types.VARCHAR)

              val finishedAt = rs.getString(10)
              if finishedAt != null then insertTask.setString(10, finishedAt) else insertTask.setNull(10, Types.VARCHAR)

              val cpuMs = rs.getDouble(11)
              if !rs.wasNull() then insertTask.setDouble(11, cpuMs) else insertTask.setNull(11, Types.REAL)

              insertTask.setDouble(12, rs.getDouble(12))

              val runMs = rs.getDouble(13)
              if !rs.wasNull() then insertTask.setDouble(13, runMs) else insertTask.setNull(13, Types.REAL)

              val rawErrCode = Option(rs.getString(14))
              val rawErrMsg = Option(rs.getString(15))
              if rawErrCode.isDefined || rawErrMsg.isDefined then
                insertTask.setString(14, rawErrCode.getOrElse("unknown_error"))
                insertTask.setString(15, rawErrMsg.getOrElse(""))
              else
                insertTask.setNull(14, Types.VARCHAR)
                insertTask.setNull(15, Types.VARCHAR)

              insertTask.setString(16, Option(rs.getString(16)).filter(_.nonEmpty).getOrElse("{}"))
              insertTask.addBatch()

              migratedRows += 1
              batchCount += 1
              if batchCount >= 5000 then
                insertSource.executeBatch()
                insertTask.executeBatch()
                batchCount = 0
                if migratedRows % 250000L == 0L then
                  scribe.info(s"GraalJS SQLite v1 -> v2 migration progress: $migratedRows rows (${insertedHashes.size()} unique sources)")

            if batchCount > 0 then
              insertSource.executeBatch()
              insertTask.executeBatch()
          }
        }

        Using.resource(v2Conn.createStatement()) { st =>
          st.execute("CREATE INDEX tasks_state_seq ON tasks(state, seq)")
          val v2Count = Using.resource(st.executeQuery("SELECT count(*) FROM tasks")) { r => r.next(); r.getLong(1) }
          require(v2Count == migratedRows, s"Migration row count mismatch: expected $migratedRows, got $v2Count")
          val fkIssues = Using.resource(st.executeQuery("PRAGMA foreign_key_check")) { r => r.next() }
          require(!fkIssues, "Migration failed PRAGMA foreign_key_check")
        }
        v2Conn.commit()
        v2Conn.setAutoCommit(true)
        Using.resource(v2Conn.createStatement()) { st =>
          st.execute(s"PRAGMA user_version = $schemaVersion")
        }
      }

      v1Conn.close()
      Files.deleteIfExists(Path.of(s"$dbPath-wal"))
      Files.deleteIfExists(Path.of(s"$dbPath-shm"))
      Files.move(stagingPath, dbPath, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      succeeded = true
      val elapsedSec = (System.nanoTime() - startedNs).toDouble / 1_000_000_000d
      scribe.info(f"Completed GraalJS SQLite v1 -> v2 migration: $migratedRows tasks -> ${insertedHashes.size()} unique sources in $elapsedSec%.2fs")
      val freshConn = DriverManager.getConnection(s"jdbc:sqlite:${dbPath.toAbsolutePath}")
      configureRuntimePragmas(freshConn)
      freshConn
    finally
      if !succeeded then
        List(stagingPath, Path.of(s"$stagingPath-wal"), Path.of(s"$stagingPath-shm")).foreach { p =>
          try Files.deleteIfExists(p)
          catch case NonFatal(_) => ()
        }

  private def openAndMigrate(directory: Path): Connection =
    Class.forName("org.sqlite.JDBC")
    val dbPath = directory.resolve("tasks.sqlite3").toAbsolutePath
    val initialConn = DriverManager.getConnection(s"jdbc:sqlite:$dbPath")
    try
      val version = Using.resource(initialConn.createStatement()) { st =>
        st.execute("PRAGMA busy_timeout = 5000")
        Using.resource(st.executeQuery("PRAGMA user_version")) { row => row.next(); row.getInt(1) }
      }
      require(version >= 0 && version <= schemaVersion, s"Unsupported GraalJS database version: $version")
      val activeConn =
        if version == 0 then
          configureRuntimePragmas(initialConn)
          Using.resource(initialConn.createStatement()) { st =>
            createV2Tables(st, createIndexes = true)
            st.execute(s"PRAGMA user_version = $schemaVersion")
          }
          initialConn
        else if version == 1 then
          migrateV1ToV2(directory, dbPath, initialConn)
        else
          configureRuntimePragmas(initialConn)
          initialConn
      cleanupLegacyLogDirs(directory)
      activeConn
    catch
      case error: Throwable =>
        try if !initialConn.isClosed then initialConn.close()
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
      connection <- Resource.fromAutoCloseable(IO.blocking(openAndMigrate(directory)))
    yield new GraalStore(directory, connection)
