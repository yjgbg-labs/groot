package groot

import cats.effect.IO
import java.util.concurrent.{CountDownLatch, RejectedExecutionException, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import munit.CatsEffectSuite

class BlockingStreamPoolSuite extends CatsEffectSuite:

  test("BlockingStreamPool runs on daemon platform threads, sets dynamic stream names, reuses warm threads, enforces cap and interrupts on release") {
    val interrupted = new AtomicBoolean(false)
    val startedBlock = new CountDownLatch(1)

    BlockingStreamPool.resource(maxThreads = 2, keepAliveSeconds = 60L).use { pool =>
      IO.blocking {
        val observedVirtual = new AtomicBoolean(true)
        val observedName = new AtomicReference[String]("")
        val firstThreadId = new AtomicReference[Long](-1L)

        val f1 = pool.submit("gamepad-event14") {
          val t = Thread.currentThread()
          observedVirtual.set(t.isVirtual)
          observedName.set(t.getName)
          firstThreadId.set(t.threadId())
        }
        f1.get(5, TimeUnit.SECONDS)
        assertEquals(observedVirtual.get(), false)
        assertEquals(observedName.get(), "groot-stream:gamepad-event14")
        assertEquals(pool.poolSize, 1)

        // Reuse the warm idle thread from SynchronousQueue within keepAlive window
        val secondThreadId = new AtomicReference[Long](-2L)
        val f2 = pool.submit("mpv-ipc-cast") {
          secondThreadId.set(Thread.currentThread().threadId())
        }
        f2.get(5, TimeUnit.SECONDS)
        assertEquals(secondThreadId.get(), firstThreadId.get())
        assertEquals(pool.poolSize, 1)

        // Saturate both slots and verify maxThreads=2 cap rejects a 3rd concurrent stream
        val holdLatch = new CountDownLatch(1)
        val _ = pool.submit("slot-1") {
          startedBlock.countDown()
          try holdLatch.await()
          catch case _: InterruptedException => interrupted.set(true)
        }
        assert(startedBlock.await(5, TimeUnit.SECONDS))
        val slot2Started = new CountDownLatch(1)
        val _ = pool.submit("slot-2") {
          slot2Started.countDown()
          try holdLatch.await()
          catch case _: InterruptedException => interrupted.set(true)
        }
        assert(slot2Started.await(5, TimeUnit.SECONDS))

        intercept[RejectedExecutionException] {
          pool.submit("overflow-3")(())
        }
      }
    }.flatMap { _ =>
      IO.blocking {
        // Wait briefly for shutdownNow() interrupt delivery
        var tries = 0
        while !interrupted.get() && tries < 50 do
          Thread.sleep(10)
          tries += 1
        assert(interrupted.get(), "Expected blocked stream threads interrupted on pool release")
      }
    }
  }
