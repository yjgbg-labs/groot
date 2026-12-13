package groot.core.config

import cats.effect.{IO, Resource}
import java.nio.channels.FileChannel
import java.nio.file.{Files, Path, StandardOpenOption}

object FileLock:
  def exclusive(lockFile: Path, onLocked: => Throwable): Resource[IO, Unit] =
    Resource.make(IO.blocking {
      Option(lockFile.getParent).foreach(Files.createDirectories(_))
      val channel = FileChannel.open(lockFile, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      try
        if channel.tryLock() == null then throw onLocked
        channel
      catch
        case error: Throwable =>
          channel.close()
          throw error
    })(channel => IO.blocking(channel.close())).map(_ => ())
