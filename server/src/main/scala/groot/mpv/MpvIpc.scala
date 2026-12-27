package groot.mpv

import cats.effect.IO
import groot.BlockingStreamPool
import io.circe.Json
import io.circe.parser.parse
import java.io.{BufferedReader, InputStreamReader}
import java.net.{StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.ByteBuffer
import java.nio.channels.{Channels, SocketChannel}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, ConcurrentHashMap}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong}
import java.util.concurrent.locks.ReentrantLock
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

private[mpv] final class MpvIpcClient private (
    instanceName: String,
    val socketPath: Path,
    channel: SocketChannel,
    onEvent: MpvInstanceEvent => Unit
):
  private val writeLock = new ReentrantLock()
  private val nextReqId = new AtomicLong(100L)
  private val closed = new AtomicBoolean(false)
  private val pending = new ConcurrentHashMap[Long, CompletableFuture[Json]]()

  @volatile var resetStartOnLoad: Boolean = false
  @volatile var pendingSubFile: Option[String] = None

  def isOpen: Boolean = !closed.get() && channel.isOpen

  private def startReaderLoop(streams: BlockingStreamPool): Unit =
    val _ = streams.submit(s"mpv-ipc-$instanceName") {
      try
        val reader = new BufferedReader(new InputStreamReader(Channels.newInputStream(channel), UTF_8))
        var line = reader.readLine()
        while line != null && !closed.get() do
          val trimmed = line.trim
          if trimmed.nonEmpty then handleLine(trimmed)
          line = reader.readLine()
      catch case _: Throwable => ()
      finally close()
    }

  private def handleLine(rawLine: String): Unit =
    parse(rawLine) match
      case Right(json) =>
        val cursor = json.hcursor
        cursor.get[Long]("request_id").toOption match
          case Some(reqId) =>
            val fut = pending.remove(reqId)
            if fut != null then fut.complete(json)
          case None =>
            cursor.get[String]("event").toOption.foreach {
              case "property-change" =>
                val propName = cursor.get[String]("name").getOrElse("")
                val data = cursor.get[Json]("data").getOrElse(Json.Null)
                if propName.nonEmpty then
                  onEvent(MpvInstanceEvent.PropertyChanged(instanceName, propName, data))
              case "file-loaded" =>
                if resetStartOnLoad then
                  resetStartOnLoad = false
                  sendFireAndForget(Vector(Json.fromString("set_property"), Json.fromString("start"), Json.fromString("none")))
                pendingSubFile.foreach { sub =>
                  pendingSubFile = None
                  sendFireAndForget(Vector(Json.fromString("sub-add"), Json.fromString(sub), Json.fromString("select")))
                }
                onEvent(MpvInstanceEvent.FileLoaded(instanceName))
              case "end-file" =>
                val reason = cursor.get[String]("reason").getOrElse("unknown")
                val err = cursor.get[String]("file_error").toOption
                onEvent(MpvInstanceEvent.EndFile(instanceName, reason, err))
              case _ => ()
            }
      case Left(_) => ()

  def sendFireAndForget(command: Vector[Json]): Unit =
    if isOpen then
      val payload = (Json.obj("command" -> Json.fromValues(command)).noSpaces + "\n").getBytes(UTF_8)
      writeLock.lock()
      try
        val buf = ByteBuffer.wrap(payload)
        while buf.hasRemaining do channel.write(buf)
      catch case _: Throwable => close()
      finally writeLock.unlock()

  def request(command: Vector[Json], timeout: FiniteDuration): IO[Json] =
    if !isOpen then
      IO.raiseError(MpvFailure("mpv_ipc_error", s"mpv IPC socket for '$instanceName' is closed"))
    else
      IO.defer {
        val id = nextReqId.incrementAndGet()
        val fut = new CompletableFuture[Json]()
        pending.put(id, fut)
        val writeIO = IO.blocking {
          val payload = (
            Json.obj(
              "command" -> Json.fromValues(command),
              "request_id" -> Json.fromLong(id)
            ).noSpaces + "\n"
          ).getBytes(UTF_8)
          writeLock.lock()
          try
            if !isOpen then throw MpvFailure("mpv_ipc_error", s"mpv IPC socket for '$instanceName' is closed")
            val buf = ByteBuffer.wrap(payload)
            while buf.hasRemaining do channel.write(buf)
          finally writeLock.unlock()
        }
        (writeIO *> IO.fromCompletableFuture(IO.pure(fut)))
          .timeoutTo(
            timeout,
            IO {
              pending.remove(id)
            } *> IO.raiseError(MpvFailure("mpv_timeout", s"mpv IPC command timed out after $timeout on '$instanceName'"))
          )
          .onError { _ =>
            IO { val _ = pending.remove(id) }
          }
      }

  def commandChecked(command: Vector[Json], timeout: FiniteDuration): IO[Json] =
    request(command, timeout).flatMap { json =>
      val err = json.hcursor.get[String]("error").getOrElse("success")
      if err == "success" then IO.pure(json.hcursor.get[Json]("data").getOrElse(Json.Null))
      else
        val summary = command.headOption.flatMap(_.asString).getOrElse("command")
        IO.raiseError(MpvFailure("mpv_ipc_error", s"mpv '$summary' returned error: $err"))
    }

  def observeDefaultProperties(): Unit =
    val props = Vector(
      "time-pos",
      "duration",
      "pause",
      "core-idle",
      "volume",
      "mute",
      "speed",
      "media-title",
      "path",
      "playlist-pos",
      "playlist-count"
    )
    props.zipWithIndex.foreach { (prop, idx) =>
      sendFireAndForget(
        Vector(
          Json.fromString("observe_property"),
          Json.fromInt(idx + 1),
          Json.fromString(prop)
        )
      )
    }

  def close(): Unit =
    if closed.compareAndSet(false, true) then
      try channel.close() catch case _: Throwable => ()
      val err = MpvFailure("mpv_ipc_error", s"mpv IPC connection for '$instanceName' closed")
      pending.values().asScala.foreach(_.completeExceptionally(err))
      pending.clear()

private[mpv] object MpvIpcClient:
  def connect(
      instanceName: String,
      socketPath: Path,
      onExit: IO[Unit],
      timeout: FiniteDuration,
      streams: BlockingStreamPool,
      onEvent: MpvInstanceEvent => Unit
  ): IO[MpvIpcClient] =
    def tryOpen: IO[SocketChannel] = IO.blocking {
      if !Files.exists(socketPath) then
        throw new java.net.ConnectException(s"Socket not ready: $socketPath")
      val ch = SocketChannel.open(StandardProtocolFamily.UNIX)
      try
        ch.configureBlocking(true)
        ch.connect(UnixDomainSocketAddress.of(socketPath))
        ch
      catch
        case e: Throwable =>
          try ch.close() catch case _: Throwable => ()
          throw e
    }

    def retryConnect: IO[SocketChannel] =
      tryOpen.handleErrorWith { _ =>
        IO.sleep(30.millis) *> retryConnect
      }

    IO.race(onExit, retryConnect.timeout(timeout)).flatMap {
      case Left(_) =>
        IO.raiseError(MpvFailure("mpv_start_failed", s"mpv instance '$instanceName' exited before opening IPC socket"))
      case Right(ch) =>
        IO.blocking {
          val client = new MpvIpcClient(instanceName, socketPath, ch, onEvent)
          client.startReaderLoop(streams)
          client.observeDefaultProperties()
          client
        }
    }.adaptError {
      case _: scala.concurrent.TimeoutException =>
        MpvFailure("mpv_timeout", s"Timed out waiting $timeout for mpv IPC socket '$socketPath'")
    }
