package groot.vod

import cats.effect.{IO, Ref}
import cats.effect.std.Mutex
import groot.sqlite.{EnvironmentExists, SqliteService}
import java.nio.file.{Files, Path}
import java.sql.{Connection, DriverManager, Types}
import java.time.Instant
import org.sqlite.{SQLiteConfig, SQLiteOpenMode}
import scala.util.Using

private[vod] final case class ParsedCategory(
    typeId: Int,
    typePid: Int,
    typeName: String
)

private[vod] final case class ParsedVideo(
    vodId: Long,
    typeId: Int,
    vodName: String,
    vodYear: Option[String],
    vodDoubanId: Long,
    vodRemarks: Option[String],
    vodTime: String,
    metaJson: String,
    playM3u8: Option[String]
)

private[vod] final case class StoredCursor(
    source: String,
    remoteTotal: Option[Long],
    backfillPage: Option[Int],
    categoriesSyncedAt: Option[Long],
    lastSyncAt: Option[Long],
    lastVodTime: Option[String],
    lastError: Option[String]
)

private[vod] final case class DbSnapshot(
    databasePath: Path,
    databaseBytes: Long,
    totalVideos: Long,
    totalCategories: Int,
    videoCountsBySource: Map[String, Long],
    categoryCountsBySource: Map[String, Int],
    cursorsBySource: Map[String, StoredCursor]
)

private[vod] final class VodStore private (
    sqlite: SqliteService,
    writeMutex: Mutex[IO],
    initializedPathsRef: Ref[IO, Set[Path]]
):
  private def openConnection(path: Path, readOnly: Boolean = false): Connection =
    Class.forName("org.sqlite.JDBC")
    val cfg = new SQLiteConfig
    cfg.setReadOnly(readOnly)
    cfg.resetOpenMode(SQLiteOpenMode.CREATE)
    cfg.setBusyTimeout(10000)
    cfg.enforceForeignKeys(true)
    DriverManager.getConnection(s"jdbc:sqlite:${path.toUri.toASCIIString}", cfg.toProperties)

  def resolveDbPath(envNameRaw: String): IO[Path] =
    val envName = envNameRaw.trim
    for
      existing <- sqlite.list
      env <- existing.find(_.name == envName) match
        case Some(found) => IO.pure(found)
        case None =>
          sqlite.add(envName).recoverWith {
            case _: EnvironmentExists =>
              sqlite.list.flatMap { refreshed =>
                refreshed.find(_.name == envName) match
                  case Some(found) => IO.pure(found)
                  case None        => IO.raiseError(VodFailure("vod_unavailable", s"Failed to resolve SQLite env '$envName'"))
              }
          }
      path = Path.of(env.path)
      alreadyInit <- initializedPathsRef.get.map(_.contains(path))
      _ <- if alreadyInit then IO.unit else initSchema(path)
    yield path

  private def initSchema(path: Path): IO[Unit] =
    writeMutex.lock.surround {
      initializedPathsRef.get.flatMap { done =>
        if done.contains(path) then IO.unit
        else
          IO.blocking {
            Using.resource(openConnection(path)) { conn =>
              Using.resource(conn.createStatement()) { st =>
                st.execute("PRAGMA journal_mode = WAL")
                st.execute("PRAGMA synchronous = NORMAL")
                st.execute(
                  """CREATE TABLE IF NOT EXISTS sync_cursors (
                    |  source               TEXT PRIMARY KEY,
                    |  remote_total         INTEGER,
                    |  backfill_page        INTEGER,
                    |  categories_synced_at INTEGER,
                    |  last_sync_at         INTEGER,
                    |  last_vod_time        TEXT,
                    |  last_error           TEXT
                    |)""".stripMargin
                )
                st.execute(
                  """CREATE TABLE IF NOT EXISTS raw_categories (
                    |  source     TEXT NOT NULL,
                    |  type_id    INTEGER NOT NULL,
                    |  type_pid   INTEGER NOT NULL DEFAULT 0,
                    |  type_name  TEXT NOT NULL,
                    |  synced_at  INTEGER NOT NULL,
                    |  PRIMARY KEY (source, type_id)
                    |)""".stripMargin
                )
                st.execute(
                  """CREATE TABLE IF NOT EXISTS raw_videos (
                    |  source        TEXT NOT NULL,
                    |  vod_id        INTEGER NOT NULL,
                    |  type_id       INTEGER NOT NULL,
                    |  vod_name      TEXT NOT NULL,
                    |  vod_year      TEXT,
                    |  vod_douban_id INTEGER NOT NULL DEFAULT 0,
                    |  vod_remarks   TEXT,
                    |  vod_time      TEXT NOT NULL,
                    |  meta_json     TEXT NOT NULL,
                    |  play_m3u8     TEXT,
                    |  synced_at     INTEGER NOT NULL,
                    |  PRIMARY KEY (source, vod_id)
                    |)""".stripMargin
                )
                st.execute("CREATE INDEX IF NOT EXISTS idx_raw_videos_time ON raw_videos(source, vod_time)")
                st.execute("CREATE INDEX IF NOT EXISTS idx_raw_videos_type ON raw_videos(source, type_id)")
                st.execute(
                  "CREATE INDEX IF NOT EXISTS idx_raw_videos_douban ON raw_videos(vod_douban_id) WHERE vod_douban_id > 0"
                )
              }
            }
          } *> initializedPathsRef.update(_ + path)
      }
    }

  def readCursor(envName: String, source: String): IO[Option[StoredCursor]] =
    resolveDbPath(envName).flatMap { path =>
      IO.blocking {
        Using.resource(openConnection(path, readOnly = true)) { conn =>
          Using.resource(
            conn.prepareStatement(
              """SELECT source, remote_total, backfill_page, categories_synced_at, last_sync_at, last_vod_time, last_error
                |FROM sync_cursors WHERE source = ?""".stripMargin
            )
          ) { ps =>
            ps.setString(1, source)
            Using.resource(ps.executeQuery()) { rs =>
              if rs.next() then Some(decodeCursorRow(rs))
              else None
            }
          }
        }
      }
    }

  def snapshot(envName: String): IO[DbSnapshot] =
    resolveDbPath(envName).flatMap { path =>
      IO.blocking {
        val dbBytes =
          Vector("", "-wal", "-shm")
            .map(suffix => Path.of(path.toString + suffix))
            .filter(Files.isRegularFile(_))
            .map(Files.size)
            .sum

        Using.resource(openConnection(path, readOnly = true)) { conn =>
          val videoCounts = Map.newBuilder[String, Long]
          var totalVideos = 0L
          Using.resource(conn.createStatement()) { st =>
            Using.resource(st.executeQuery("SELECT source, COUNT(*) FROM raw_videos GROUP BY source")) { rs =>
              while rs.next() do
                val src = rs.getString(1)
                val cnt = rs.getLong(2)
                videoCounts += src -> cnt
                totalVideos += cnt
            }
          }

          val catCounts = Map.newBuilder[String, Int]
          var totalCats = 0
          Using.resource(conn.createStatement()) { st =>
            Using.resource(st.executeQuery("SELECT source, COUNT(*) FROM raw_categories GROUP BY source")) { rs =>
              while rs.next() do
                val src = rs.getString(1)
                val cnt = rs.getInt(2)
                catCounts += src -> cnt
                totalCats += cnt
            }
          }

          val cursors = Map.newBuilder[String, StoredCursor]
          Using.resource(conn.createStatement()) { st =>
            Using.resource(
              st.executeQuery(
                "SELECT source, remote_total, backfill_page, categories_synced_at, last_sync_at, last_vod_time, last_error FROM sync_cursors"
              )
            ) { rs =>
              while rs.next() do
                val cur = decodeCursorRow(rs)
                cursors += cur.source -> cur
            }
          }

          DbSnapshot(
            databasePath = path,
            databaseBytes = dbBytes,
            totalVideos = totalVideos,
            totalCategories = totalCats,
            videoCountsBySource = videoCounts.result(),
            categoryCountsBySource = catCounts.result(),
            cursorsBySource = cursors.result()
          )
        }
      }
    }

  def listCategories(envName: String, sourceFilter: Option[String]): IO[Vector[VodCategoryItem]] =
    resolveDbPath(envName).flatMap { path =>
      IO.blocking {
        Using.resource(openConnection(path, readOnly = true)) { conn =>
          val sql = sourceFilter match
            case Some(_) =>
              """SELECT c.source, c.type_id, c.type_pid, c.type_name, COALESCE(v.cnt, 0) AS video_cnt, c.synced_at
                |FROM raw_categories c
                |LEFT JOIN (
                |  SELECT source, type_id, COUNT(*) AS cnt FROM raw_videos WHERE source = ? GROUP BY source, type_id
                |) v ON c.source = v.source AND c.type_id = v.type_id
                |WHERE c.source = ?
                |ORDER BY c.source, c.type_pid, c.type_id""".stripMargin
            case None =>
              """SELECT c.source, c.type_id, c.type_pid, c.type_name, COALESCE(v.cnt, 0) AS video_cnt, c.synced_at
                |FROM raw_categories c
                |LEFT JOIN (
                |  SELECT source, type_id, COUNT(*) AS cnt FROM raw_videos GROUP BY source, type_id
                |) v ON c.source = v.source AND c.type_id = v.type_id
                |ORDER BY c.source, c.type_pid, c.type_id""".stripMargin

          Using.resource(conn.prepareStatement(sql)) { ps =>
            sourceFilter.foreach { s =>
              ps.setString(1, s)
              ps.setString(2, s)
            }
            Using.resource(ps.executeQuery()) { rs =>
              val out = Vector.newBuilder[VodCategoryItem]
              while rs.next() do
                out += VodCategoryItem(
                  source = rs.getString(1),
                  typeId = rs.getInt(2),
                  typePid = rs.getInt(3),
                  typeName = rs.getString(4),
                  videoCount = rs.getLong(5),
                  syncedAt = Instant.ofEpochSecond(rs.getLong(6)).toString
                )
              out.result()
            }
          }
        }
      }
    }

  def saveCategoriesAndInitCursor(
      envName: String,
      source: String,
      categories: Vector[ParsedCategory],
      remoteTotalOpt: Option[Long],
      pageCountOpt: Option[Int],
      nowEpochSec: Long
  ): IO[Int] =
    resolveDbPath(envName).flatMap { path =>
      writeMutex.lock.surround {
        IO.blocking {
          Using.resource(openConnection(path)) { conn =>
            conn.setAutoCommit(false)
            try
              if categories.nonEmpty then
                Using.resource(
                  conn.prepareStatement(
                    """INSERT INTO raw_categories (source, type_id, type_pid, type_name, synced_at)
                      |VALUES (?, ?, ?, ?, ?)
                      |ON CONFLICT(source, type_id) DO UPDATE SET
                      |  type_pid  = excluded.type_pid,
                      |  type_name = excluded.type_name,
                      |  synced_at = excluded.synced_at""".stripMargin
                  )
                ) { ps =>
                  categories.foreach { cat =>
                    ps.setString(1, source)
                    ps.setInt(2, cat.typeId)
                    ps.setInt(3, cat.typePid)
                    ps.setString(4, cat.typeName)
                    ps.setLong(5, nowEpochSec)
                    ps.addBatch()
                  }
                  ps.executeBatch()
                }

              val initBackfillOpt = pageCountOpt.map(pc => math.max(0, pc))
              Using.resource(
                conn.prepareStatement(
                  """INSERT INTO sync_cursors (source, remote_total, backfill_page, categories_synced_at)
                    |VALUES (?, ?, ?, ?)
                    |ON CONFLICT(source) DO UPDATE SET
                    |  remote_total         = COALESCE(excluded.remote_total, sync_cursors.remote_total),
                    |  backfill_page        = COALESCE(sync_cursors.backfill_page, excluded.backfill_page),
                    |  categories_synced_at = excluded.categories_synced_at""".stripMargin
                )
              ) { ps =>
                ps.setString(1, source)
                remoteTotalOpt match
                  case Some(rt) => ps.setLong(2, rt)
                  case None     => ps.setNull(2, Types.INTEGER)
                initBackfillOpt match
                  case Some(bp) => ps.setInt(3, bp)
                  case None     => ps.setNull(3, Types.INTEGER)
                ps.setLong(4, nowEpochSec)
                ps.executeUpdate()
              }

              conn.commit()
              categories.size
            catch
              case e: Throwable =>
                try conn.rollback()
                catch case _: Throwable => ()
                throw e
          }
        }
      }
    }

  def saveVideosAndAdvanceCursor(
      envName: String,
      source: String,
      videos: Vector[ParsedVideo],
      remoteTotalOpt: Option[Long],
      nextBackfillPageOpt: Option[Int],
      updateLastSyncAt: Boolean,
      latestVodTimeOpt: Option[String],
      clearError: Boolean,
      nowEpochSec: Long
  ): IO[Int] =
    resolveDbPath(envName).flatMap { path =>
      writeMutex.lock.surround {
        IO.blocking {
          Using.resource(openConnection(path)) { conn =>
            conn.setAutoCommit(false)
            try
              if videos.nonEmpty then
                Using.resource(
                  conn.prepareStatement(
                    """INSERT INTO raw_videos (
                      |  source, vod_id, type_id, vod_name, vod_year, vod_douban_id,
                      |  vod_remarks, vod_time, meta_json, play_m3u8, synced_at
                      |) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                      |ON CONFLICT(source, vod_id) DO UPDATE SET
                      |  type_id       = excluded.type_id,
                      |  vod_name      = excluded.vod_name,
                      |  vod_year      = excluded.vod_year,
                      |  vod_douban_id = CASE WHEN excluded.vod_douban_id > 0 THEN excluded.vod_douban_id ELSE raw_videos.vod_douban_id END,
                      |  vod_remarks   = excluded.vod_remarks,
                      |  vod_time      = excluded.vod_time,
                      |  meta_json     = excluded.meta_json,
                      |  play_m3u8     = COALESCE(excluded.play_m3u8, raw_videos.play_m3u8),
                      |  synced_at     = excluded.synced_at""".stripMargin
                  )
                ) { ps =>
                  videos.foreach { v =>
                    ps.setString(1, source)
                    ps.setLong(2, v.vodId)
                    ps.setInt(3, v.typeId)
                    ps.setString(4, v.vodName)
                    v.vodYear match
                      case Some(yr) => ps.setString(5, yr)
                      case None     => ps.setNull(5, Types.VARCHAR)
                    ps.setLong(6, v.vodDoubanId)
                    v.vodRemarks match
                      case Some(rem) => ps.setString(7, rem)
                      case None      => ps.setNull(7, Types.VARCHAR)
                    ps.setString(8, v.vodTime)
                    ps.setString(9, v.metaJson)
                    v.playM3u8 match
                      case Some(m3u8) => ps.setString(10, m3u8)
                      case None       => ps.setNull(10, Types.VARCHAR)
                    ps.setLong(11, nowEpochSec)
                    ps.addBatch()
                  }
                  ps.executeBatch()
                }

              Using.resource(
                conn.prepareStatement(
                  """INSERT INTO sync_cursors (
                    |  source, remote_total, backfill_page, last_sync_at, last_vod_time, last_error
                    |) VALUES (?, ?, ?, ?, ?, NULL)
                    |ON CONFLICT(source) DO UPDATE SET
                    |  remote_total  = COALESCE(excluded.remote_total, sync_cursors.remote_total),
                    |  backfill_page = COALESCE(excluded.backfill_page, sync_cursors.backfill_page),
                    |  last_sync_at  = COALESCE(excluded.last_sync_at, sync_cursors.last_sync_at),
                    |  last_vod_time = CASE
                    |    WHEN excluded.last_vod_time IS NULL THEN sync_cursors.last_vod_time
                    |    WHEN sync_cursors.last_vod_time IS NULL THEN excluded.last_vod_time
                    |    WHEN excluded.last_vod_time > sync_cursors.last_vod_time THEN excluded.last_vod_time
                    |    ELSE sync_cursors.last_vod_time
                    |  END,
                    |  last_error    = CASE WHEN ? = 1 THEN NULL ELSE sync_cursors.last_error END""".stripMargin
                )
              ) { ps =>
                ps.setString(1, source)
                remoteTotalOpt match
                  case Some(rt) => ps.setLong(2, rt)
                  case None     => ps.setNull(2, Types.INTEGER)
                nextBackfillPageOpt match
                  case Some(bp) => ps.setInt(3, bp)
                  case None     => ps.setNull(3, Types.INTEGER)
                if updateLastSyncAt then ps.setLong(4, nowEpochSec)
                else ps.setNull(4, Types.INTEGER)
                latestVodTimeOpt match
                  case Some(vt) => ps.setString(5, vt)
                  case None     => ps.setNull(5, Types.VARCHAR)
                ps.setInt(6, if clearError then 1 else 0)
                ps.executeUpdate()
              }

              conn.commit()
              videos.size
            catch
              case e: Throwable =>
                try conn.rollback()
                catch case _: Throwable => ()
                throw e
          }
        }
      }
    }

  def recordError(envName: String, source: String, errorMsg: String): IO[Unit] =
    resolveDbPath(envName).flatMap { path =>
      writeMutex.lock.surround {
        IO.blocking {
          Using.resource(openConnection(path)) { conn =>
            Using.resource(
              conn.prepareStatement(
                """INSERT INTO sync_cursors (source, last_error)
                  |VALUES (?, ?)
                  |ON CONFLICT(source) DO UPDATE SET last_error = excluded.last_error""".stripMargin
              )
            ) { ps =>
              ps.setString(1, source)
              ps.setString(2, errorMsg.take(1024))
              ps.executeUpdate()
            }
          }
        }.void
      }
    }

  private def decodeCursorRow(rs: java.sql.ResultSet): StoredCursor =
    val rt = rs.getLong(2)
    val rtOpt = if rs.wasNull() then None else Some(rt)
    val bp = rs.getInt(3)
    val bpOpt = if rs.wasNull() then None else Some(bp)
    val cs = rs.getLong(4)
    val csOpt = if rs.wasNull() then None else Some(cs)
    val ls = rs.getLong(5)
    val lsOpt = if rs.wasNull() then None else Some(ls)
    StoredCursor(
      source = rs.getString(1),
      remoteTotal = rtOpt,
      backfillPage = bpOpt,
      categoriesSyncedAt = csOpt,
      lastSyncAt = lsOpt,
      lastVodTime = Option(rs.getString(6)).map(_.trim).filter(_.nonEmpty),
      lastError = Option(rs.getString(7)).map(_.trim).filter(_.nonEmpty)
    )

private[vod] object VodStore:
  def create(sqlite: SqliteService): IO[VodStore] =
    for
      mutex <- Mutex[IO]
      inited <- Ref.of[IO, Set[Path]](Set.empty)
    yield new VodStore(sqlite, mutex, inited)
