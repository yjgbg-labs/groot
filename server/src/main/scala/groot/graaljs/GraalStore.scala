package groot.graaljs

import cats.effect.{IO, Resource}
import framework.model.JsonModel
import io.circe.Json
import io.circe.parser.parse
import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardOpenOption}
import java.sql.{Connection, DriverManager, Types}
import scala.util.Using

/** SQLite owns task metadata, source snapshots and structured JSON return values. */
private[graaljs] final class GraalStore(val directory: Path, connection: Connection):
  private val model = JsonModel[GraalTask]
  private def sql[A](f: Connection => A): IO[A] = IO.blocking(connection.synchronized(f(connection)))
  private def decode(text: String): GraalTask =
    parse(text).flatMap(model.decoder.decodeJson).fold(throw _, identity)

  def insert(task: GraalTask, source: String): IO[Unit] = sql { db =>
    Using.resource(db.prepareStatement("INSERT INTO tasks(id, state, task_json, source, result_json) VALUES (?, ?, ?, ?, NULL)")) { statement =>
      statement.setString(1, task.id)
      statement.setString(2, task.state)
      statement.setString(3, model.encoder(task).noSpaces)
      statement.setString(4, source)
      statement.executeUpdate()
      ()
    }
  }

  def save(task: GraalTask): IO[Unit] = sql { db =>
    Using.resource(db.prepareStatement("UPDATE tasks SET state = ?, task_json = ? WHERE id = ?")) { statement =>
      statement.setString(1, task.state)
      statement.setString(2, model.encoder(task).noSpaces)
      statement.setString(3, task.id)
      if statement.executeUpdate() != 1 then throw MissingGraalTask(task.id)
    }
  }

  def saveTerminal(task: GraalTask, result: Option[Json]): IO[Unit] = sql { db =>
    Using.resource(db.prepareStatement("UPDATE tasks SET state = ?, task_json = ?, result_json = ? WHERE id = ?")) { statement =>
      statement.setString(1, task.state)
      statement.setString(2, model.encoder(task).noSpaces)
      result match
        case Some(json) => statement.setString(3, json.noSpaces)
        case None       => statement.setNull(3, Types.VARCHAR)
      statement.setString(4, task.id)
      if statement.executeUpdate() != 1 then throw MissingGraalTask(task.id)
    }
  }

  def get(id: String): IO[GraalTask] = sql { db =>
    Using.resource(db.prepareStatement("SELECT task_json FROM tasks WHERE id = ?")) { statement =>
      statement.setString(1, id)
      Using.resource(statement.executeQuery()) { rows =>
        if !rows.next() then throw MissingGraalTask(id)
        decode(rows.getString(1))
      }
    }
  }

  def getWithResult(id: String): IO[(GraalTask, Option[Json])] = sql { db =>
    Using.resource(db.prepareStatement("SELECT task_json, result_json FROM tasks WHERE id = ?")) { statement =>
      statement.setString(1, id)
      Using.resource(statement.executeQuery()) { rows =>
        if !rows.next() then throw MissingGraalTask(id)
        val task = decode(rows.getString(1))
        val rawResult = Option(rows.getString(2))
        val parsed = rawResult.map(text => parse(text).fold(throw _, identity))
        (task, parsed)
      }
    }
  }

  def source(id: String): IO[String] = sql { db =>
    Using.resource(db.prepareStatement("SELECT source FROM tasks WHERE id = ?")) { statement =>
      statement.setString(1, id)
      Using.resource(statement.executeQuery()) { rows =>
        if !rows.next() then throw MissingGraalTask(id)
        rows.getString(1)
      }
    }
  }

  def active: IO[List[GraalTask]] = sql { db =>
    Using.resource(db.createStatement()) { statement =>
      Using.resource(statement.executeQuery("SELECT task_json FROM tasks WHERE state IN ('queued', 'running', 'cancelling') ORDER BY seq")) { rows =>
        val result = List.newBuilder[GraalTask]
        while rows.next() do result += decode(rows.getString(1))
        result.result()
      }
    }
  }

private[graaljs] object GraalStore:
  def defaultHome: Path = groot.schedule.Store.defaultHome.resolve("graaljs")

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
      connection <- Resource.fromAutoCloseable(IO.blocking {
        Class.forName("org.sqlite.JDBC")
        DriverManager.getConnection(s"jdbc:sqlite:${directory.resolve("tasks.sqlite3").toAbsolutePath}")
      })
      _ <- Resource.eval(IO.blocking {
        Using.resource(connection.createStatement()) { statement =>
          statement.execute("PRAGMA busy_timeout=5000")
          statement.execute("PRAGMA journal_mode=WAL")
          statement.execute("PRAGMA synchronous=FULL")
          val version = Using.resource(statement.executeQuery("PRAGMA user_version")) { row => row.next(); row.getInt(1) }
          require(version <= 2, s"Unsupported GraalJS database version: $version")
          if version == 0 then
            statement.execute("""CREATE TABLE IF NOT EXISTS tasks (
              seq INTEGER PRIMARY KEY AUTOINCREMENT,
              id TEXT NOT NULL UNIQUE,
              state TEXT NOT NULL,
              task_json TEXT NOT NULL,
              source TEXT NOT NULL,
              result_json TEXT
            )""")
            statement.execute("CREATE INDEX IF NOT EXISTS tasks_state_seq ON tasks(state, seq)")
            statement.execute("PRAGMA user_version=2")
          else if version == 1 then
            val hasResultCol = Using.resource(statement.executeQuery("PRAGMA table_info(tasks)")) { rows =>
              var found = false
              while rows.next() do if rows.getString("name") == "result_json" then found = true
              found
            }
            if !hasResultCol then statement.execute("ALTER TABLE tasks ADD COLUMN result_json TEXT")
            statement.execute("PRAGMA user_version=2")
          ()
        }
      })
    yield new GraalStore(directory, connection)
