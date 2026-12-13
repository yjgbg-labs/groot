package groot.fs

import cats.effect.{IO, Resource}
import framework.rpc.CommandsScope
import framework.rpcDsl.*
import fs2.concurrent.Signal
import groot.{GrootModule, ServerContext}
import io.circe.Json
import java.nio.charset.CharacterCodingException
import java.nio.file.*

object FsModule extends GrootModule[FsService, FsConfig]("fs", FsConfig()):
  override def service(ctx: ServerContext, cfg: Signal[IO, FsConfig]): Resource[IO, FsService] =
    Resource.pure(new FsService(cfg.get))

  private def enumCodec[A: JsonModel]: ParamCodec[A] = ParamCodec.scalar { value =>
    JsonModel[A].decoder.decodeJson(Json.fromString(value)).left.map(_.message)
  }
  private given ParamCodec[FileEncoding] = enumCodec[FileEncoding]
  private given ParamCodec[WriteMode] = enumCodec[WriteMode]

  override def routes(service: FsService): CommandsScope ?=> Unit = commands("fs") {
    description("Read and manage files on the server using absolute paths")
    exposeOn(graaljs)
    errorResponses(
      400 -> "Invalid path, encoding or file content",
      403 -> "Filesystem permission denied",
      404 -> "File or directory not found",
      409 -> "Existing target, incompatible file type, nonempty directory or unsupported move",
      413 -> "File content or directory listing exceeds its limit",
      500 -> "Filesystem IO failed"
    ) {
      case e: InvalidFs                      => (400, "invalid_fs", e.getMessage)
      case e: InvalidPathException           => (400, "invalid_path", e.getMessage)
      case _: CharacterCodingException       => (400, "invalid_utf8", "File content is not valid UTF-8")
      case e: AccessDeniedException          => (403, "permission_denied", e.getMessage)
      case e: SecurityException              => (403, "permission_denied", e.getMessage)
      case e: NoSuchFileException            => (404, "not_found", e.getMessage)
      case e: FileAlreadyExistsException     => (409, "already_exists", e.getMessage)
      case e: DirectoryNotEmptyException     => (409, "directory_not_empty", e.getMessage)
      case e: NotDirectoryException          => (409, "not_directory", e.getMessage)
      case e: FileSystemLoopException        => (409, "symlink_loop", e.getMessage)
      case e: AtomicMoveNotSupportedException => (409, "atomic_move_unsupported", e.getMessage)
      case e: FsConflict                     => (409, e.code, e.getMessage)
      case e: FsLimit                        => (413, "fs_limit", e.getMessage)
      case e: java.io.IOException            => (500, "io_error", e.getMessage)
    }

    command[FileContent]("read") {
      description("Read a regular file up to 1 MiB; UTF-8 is strict and base64 preserves binary bytes")
      val path = param[String]("path", "Absolute file path; follows symlinks") { minLength(1) }
      val encoding = param[FileEncoding]("encoding", "Content encoding") { default(FileEncoding.utf8) }
      handle { service.read(path.value, encoding.value) }
    }
    command[WriteResult]("write") {
      description("Write up to 1 MiB; replace is atomic, create is exclusive, append adds bytes; reject target symlinks")
      val path = param[String]("path", "Absolute file path; parent directory must exist") { minLength(1) }
      val encoding = param[FileEncoding]("encoding", "UTF-8 text or base64-encoded binary") { default(FileEncoding.utf8) }
      val mode = param[WriteMode]("mode", "replace, create or append") { default(WriteMode.replace) }
      val content = body.text("File content in the selected encoding; empty content is allowed")
      handle { service.write(path.value, content.value, encoding.value, mode.value) }
    }
    command[FileStat]("stat") {
      description("Read entry type, byte size, modification time and symbolic-link target without following the final link")
      val path = param[String]("path", "Absolute file or directory path") { minLength(1) }
      handle { service.stat(path.value) }
    }
    command[Vector[DirectoryEntry]]("list") {
      description("List at most 1000 direct entries, sorted by name; report symlinks without following them")
      val path = param[String]("path", "Absolute directory path; final entry must be a directory, not a symlink") { minLength(1) }
      handle { service.list(path.value) }
    }
    command[Unit]("mkdir") {
      description("Create a directory; recursive also creates parents and accepts an existing directory")
      val path = param[String]("path", "Absolute directory path") { minLength(1) }
      val recursive = param[Boolean]("recursive", "Create missing parents") { default(false) }
      handle { service.mkdir(path.value, recursive.value) }
    }
    command[Unit]("copy") {
      description("Stream a file copy on the server; follow source symlinks, reject target symlinks, atomically replace when overwriting")
      val from = param[String]("from", "Absolute source file path") { minLength(1) }
      val to = param[String]("to", "Absolute destination file path; parent must exist") { minLength(1) }
      val overwrite = param[Boolean]("overwrite", "Replace an existing regular file") { default(false) }
      handle { service.copy(from.value, to.value, overwrite.value) }
    }
    command[Unit]("move") {
      description("Move or rename an entry on the same filesystem; symlinks are moved as entries")
      val from = param[String]("from", "Absolute source path") { minLength(1) }
      val to = param[String]("to", "Absolute destination path; parent must exist") { minLength(1) }
      val overwrite = param[Boolean]("overwrite", "Replace an existing destination") { default(false) }
      handle { service.move(from.value, to.value, overwrite.value) }
    }
    command[Unit]("remove") {
      description("Remove an entry; recursive removes directory contents without following symlinks")
      val path = param[String]("path", "Absolute entry path") { minLength(1) }
      val recursive = param[Boolean]("recursive", "Remove a directory and all of its contents") { default(false) }
      handle { service.remove(path.value, recursive.value) }
    }
  }
