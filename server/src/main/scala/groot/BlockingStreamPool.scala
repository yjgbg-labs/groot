package groot

import cats.effect.{IO, Resource}
import java.util.concurrent.{Future, SynchronousQueue, ThreadFactory, ThreadPoolExecutor, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

/** Bounded cached daemon platform-thread pool (`0..maxThreads`, `60s` idle keep-alive) dedicated to
  * non-epoll OS device and pipe readers (e.g. Linux `/dev/input/event*` character devices, child
  * process `stdout/stderr` pipes, and blocking Unix domain `InputStream` loops) so they never pin
  * carrier threads in the JDK `VirtualThread` scheduler.
  */
final class BlockingStreamPool private (underlying: ThreadPoolExecutor):
  def submit(streamName: String)(body: => Unit): Future[?] =
    underlying.submit(
      new Runnable:
        override def run(): Unit =
          val t = Thread.currentThread()
          val idleName = t.getName
          t.setName(s"groot-stream:$streamName")
          try body
          finally t.setName(idleName)
    )

  def activeCount: Int = underlying.getActiveCount
  def poolSize: Int = underlying.getPoolSize

  private[groot] def shutdownNow(): Unit =
    val _ = underlying.shutdownNow()

object BlockingStreamPool:
  val DefaultMaxThreads = 256
  val DefaultKeepAliveSeconds = 60L

  def create(
      maxThreads: Int = DefaultMaxThreads,
      keepAliveSeconds: Long = DefaultKeepAliveSeconds
  ): BlockingStreamPool =
    require(maxThreads >= 1, s"maxThreads must be >= 1 (got $maxThreads)")
    require(keepAliveSeconds >= 0L, s"keepAliveSeconds must be >= 0 (got $keepAliveSeconds)")
    val seq = new AtomicInteger(0)
    val factory: ThreadFactory = (r: Runnable) =>
      Thread.ofPlatform().daemon(true).name(s"groot-stream-idle-${seq.getAndIncrement()}").unstarted(r)
    val executor = new ThreadPoolExecutor(
      0,
      maxThreads,
      keepAliveSeconds,
      TimeUnit.SECONDS,
      new SynchronousQueue[Runnable](),
      factory
    )
    new BlockingStreamPool(executor)

  /** Fallback shared pool for standalone unit tests constructing services outside `Main`. */
  lazy val shared: BlockingStreamPool = create()

  def resource(
      maxThreads: Int = DefaultMaxThreads,
      keepAliveSeconds: Long = DefaultKeepAliveSeconds
  ): Resource[IO, BlockingStreamPool] =
    Resource.make(IO(create(maxThreads, keepAliveSeconds)))(pool => IO.blocking(pool.shutdownNow()))
