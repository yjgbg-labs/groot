package groot.core.kv

import cats.effect.{IO, Resource}
import framework.model.JsonModel
import io.circe.parser.parse
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption, StandardOpenOption}
import java.nio.file.attribute.{BasicFileAttributes, PosixFilePermissions}
import java.util.concurrent.{ConcurrentHashMap, TimeUnit}
import java.util.concurrent.locks.ReentrantLock
import scala.collection.immutable
import scala.util.Using

/** Shared across modules and GraalJS tasks; backed by an in-memory sorted cache and atomic 0600 JSONL rewrites. */
final class KvService private (defaultDir: Path, config: IO[KvConfig]):
  private def withStore[A](action: (Path, KvService.PathStore) => A): IO[A] =
    for
      cfg <- config
      target = KvService.resolveFile(defaultDir, cfg.file)
      store = KvService.storeFor(target)
      result <- IO.uncancelable(_ =>
        IO.blocking {
          store.lock.lock()
          try action(target, store)
          finally store.lock.unlock()
        }
      )
    yield result

  def set(key: String, value: String): IO[Unit] =
    if value.getBytes(UTF_8).length > KvService.maxValueBytes then
      IO.raiseError(KvLimit("Value exceeds 1 MiB of UTF-8"))
    else
      withStore { (target, store) =>
        KvService.validateKey(key)
        val entries = KvService.loadOrRefresh(target, store)
        if store.stamp.isEmpty || !entries.get(key).contains(value) then
          KvService.commit(target, store, entries.updated(key, value))
      }

  def get(key: String): IO[Option[String]] =
    withStore { (target, store) =>
      KvService.validateKey(key)
      KvService.loadOrRefresh(target, store).get(key)
    }

  def list(prefix: String = ""): IO[Map[String, String]] =
    withStore { (target, store) =>
      KvService.validatePrefix(prefix)
      val entries = KvService.loadOrRefresh(target, store)
      if prefix.isEmpty then entries
      else entries.rangeFrom(prefix).takeWhile(_._1.startsWith(prefix))
    }

  def clear(key: String): IO[Boolean] =
    withStore { (target, store) =>
      KvService.validateKey(key)
      val entries = KvService.loadOrRefresh(target, store)
      if entries.contains(key) then
        KvService.commit(target, store, entries - key)
        true
      else false
    }

  def decodeJson[A: JsonModel](key: String): IO[Option[Either[String, A]]] =
    get(key).map(_.map { raw =>
      parse(raw).flatMap(JsonModel[A].decoder.decodeJson).left.map(_.getMessage)
    })

  def getJsonOr[A: JsonModel](key: String, default: => A): IO[A] =
    decodeJson[A](key).map {
      case Some(Right(value)) => value
      case _                  => default
    }

  def putJson[A: JsonModel](key: String, value: A): IO[Unit] =
    set(key, JsonModel[A].encoder(value).noSpaces)

object KvService:
  val maxKeyChars = 256
  val maxValueBytes = 1024 * 1024

  private final case class FileStamp(fileKey: Option[AnyRef], mtimeNs: Long, size: Long)

  private final class PathStore:
    val lock = new ReentrantLock()
    var loaded: Boolean = false
    var stamp: Option[FileStamp] = None
    var entries: immutable.TreeMap[String, String] = immutable.TreeMap.empty

  private val pathStores = new ConcurrentHashMap[Path, PathStore]()
  private val ownerReadWrite = PosixFilePermissions.fromString("rw-------")

  private def storeFor(target: Path): PathStore =
    pathStores.computeIfAbsent(target.toAbsolutePath.normalize(), _ => new PathStore())

  private def validateKey(key: String): Unit =
    if key.isEmpty || key.contains('\u0000') || key.codePointCount(0, key.length) > maxKeyChars then
      throw InvalidKv(s"Key must contain 1 to $maxKeyChars characters without NUL bytes")

  private def validatePrefix(prefix: String): Unit =
    if prefix.contains('\u0000') || prefix.codePointCount(0, prefix.length) > maxKeyChars then
      throw InvalidKv(s"Prefix must contain at most $maxKeyChars characters without NUL bytes")

  private[kv] def resolveFile(defaultDir: Path, configured: String): Path =
    val base = defaultDir.toAbsolutePath.normalize()
    val trimmed = configured.trim
    val target = if trimmed.isEmpty then base.resolve("kv.jsonl") else base.resolve(trimmed)
    target.toAbsolutePath.normalize()

  private def ensureOwnerOnly(path: Path): Unit =
    try Files.setPosixFilePermissions(path, ownerReadWrite)
    catch case _: UnsupportedOperationException => ()

  private def readStamp(target: Path): Option[FileStamp] =
    try
      val attrs = Files.readAttributes(target, classOf[BasicFileAttributes])
      if attrs.isDirectory then throw KvStorageError(s"KV store path is a directory: $target")
      Some(FileStamp(Option(attrs.fileKey()), attrs.lastModifiedTime().to(TimeUnit.NANOSECONDS), attrs.size()))
    catch
      case _: NoSuchFileException => None

  private def loadOrRefresh(target: Path, store: PathStore): immutable.TreeMap[String, String] =
    val curStamp = readStamp(target)
    if store.loaded && store.stamp == curStamp then store.entries
    else
      curStamp match
        case None =>
          store.entries = immutable.TreeMap.empty
          store.stamp = None
          store.loaded = true
          store.entries
        case Some(_) =>
          ensureOwnerOnly(target)
          val loaded = readEntriesFromDisk(target)
          store.entries = loaded
          store.stamp = readStamp(target)
          store.loaded = true
          loaded

  private def readEntriesFromDisk(target: Path): immutable.TreeMap[String, String] =
    val builder = immutable.TreeMap.newBuilder[String, String]
    Using.resource(Files.newBufferedReader(target, UTF_8)) { reader =>
      var lineNumber = 0
      var line = reader.readLine()
      while line != null do
        lineNumber += 1
        if line.trim.nonEmpty then
          val entry = parse(line)
            .flatMap(JsonModel[KvWrite].decoder.decodeJson)
            .fold(err => throw KvStorageError(s"Invalid JSONL at $target:$lineNumber: ${err.getMessage}"), identity)
          builder += (entry.key -> entry.value)
        line = reader.readLine()
    }
    builder.result()

  private def commit(target: Path, store: PathStore, next: immutable.TreeMap[String, String]): Unit =
    if Files.isDirectory(target) then
      throw KvStorageError(s"KV store path is a directory: $target")
    val dir = Option(target.toAbsolutePath.normalize().getParent)
      .getOrElse(throw KvStorageError(s"KV store path has no parent directory: $target"))
    Files.createDirectories(dir)
    val temporary = Files.createTempFile(dir, ".kv-", ".tmp")
    try
      ensureOwnerOnly(temporary)
      Using.resource(Files.newBufferedWriter(temporary, UTF_8, StandardOpenOption.TRUNCATE_EXISTING)) { writer =>
        next.foreach { (k, v) =>
          writer.write(JsonModel[KvWrite].encoder(KvWrite(k, v)).noSpaces)
          writer.write('\n')
        }
      }
      Files.move(temporary, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      ensureOwnerOnly(target)
      store.entries = next
      store.stamp = readStamp(target)
      store.loaded = true
    finally
      Files.deleteIfExists(temporary)
      ()

  def forHome(
      defaultDir: Path = groot.core.config.ApplicationConfig.defaultHome,
      config: IO[KvConfig] = IO.pure(KvConfig())
  ): KvService =
    new KvService(defaultDir.toAbsolutePath.normalize(), config)

  def resource(
      defaultDir: Path = groot.core.config.ApplicationConfig.defaultHome,
      config: IO[KvConfig] = IO.pure(KvConfig())
  ): Resource[IO, KvService] =
    Resource.pure(forHome(defaultDir, config))
