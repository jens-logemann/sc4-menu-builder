package ch.jevans.sc4menu.util

import ch.jevans.sc4menu.util.ParallelTasks

import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*

class ParallelTasksSuite extends munit.FunSuite:
  test("parallel map preserves input order while progress follows completion order") {
    val progress = ConcurrentLinkedQueue[(Int, Int)]()

    val result =
      ParallelTasks.mapOrderedWithProgress(Vector(4, 3, 2, 1), parallelism = 2) { item =>
        Thread.sleep(item.toLong * 5L)
        item * 10
      } { (done, value) =>
        progress.add(done -> value)
        ()
      }

    assertEquals(result, Vector(40, 30, 20, 10))
    assertEquals(progress.asScala.map(_._1).toVector, Vector(1, 2, 3, 4))
    assertEquals(progress.asScala.map(_._2).toSet, Set(40, 30, 20, 10))
  }

  test("parallel map limits concurrently running tasks to the requested parallelism") {
    val active = AtomicInteger(0)
    val maxActive = AtomicInteger(0)

    val result =
      ParallelTasks.mapOrdered((1 to 40).toVector, parallelism = 3) { item =>
        val now = active.incrementAndGet()
        maxActive.updateAndGet(previous => math.max(previous, now))
        try
          Thread.sleep(2L)
          item
        finally active.decrementAndGet()
      }

    assertEquals(result, (1 to 40).toVector)
    assert(maxActive.get() <= 3)
  }

  test("parallel map propagates task failures") {
    val error =
      intercept[IllegalStateException] {
        ParallelTasks.mapOrdered((1 to 20).toVector, parallelism = 4) { item =>
          if item == 7 then throw IllegalStateException("boom")
          item
        }
      }

    assertEquals(error.getMessage, "boom")
  }

  for mode <- Vector("task", "callback", "caller", "join-interrupt") do
    test(s"$mode waits for resistant siblings before returning") {
      val entered = CountDownLatch(1)
      val interrupted = CountDownLatch(1)
      val release = CountDownLatch(1)
      val returned = CountDownLatch(1)
      val observed = AtomicReference[Throwable]()
      val flag = AtomicBoolean(false)
      val mutation = AtomicInteger(0)
      val claims = AtomicInteger(0)
      val failure = IllegalStateException(mode)
      val owner = Thread.ofPlatform().unstarted(() => {
        try
          ParallelTasks.mapOrderedWithProgress(Vector(0, 1, 2, 3), 2) { item =>
            claims.incrementAndGet()
            if item == 0 then
              entered.countDown()
              var waiting = true
              while waiting do
                try
                  release.await()
                  waiting = false
                catch case _: InterruptedException => interrupted.countDown()
              mutation.incrementAndGet()
              item
            else
              entered.await()
              if item >= 2 then
                var waiting = true
                while waiting do
                  try
                    release.await()
                    waiting = false
                  catch case _: InterruptedException => ()
                item
              else if mode == "task" then throw failure
              else if mode == "caller" then
                release.await()
                item
              else item
          } { (_, _) =>
            if mode == "callback" || mode == "join-interrupt" then throw failure
          }
        catch case error: Throwable => observed.set(error)
        finally
          flag.set(Thread.currentThread().isInterrupted)
          returned.countDown()
      })
      owner.start()
      try
        assert(entered.await(5, TimeUnit.SECONDS))
        if mode == "caller" then owner.interrupt()
        assert(interrupted.await(5, TimeUnit.SECONDS))
        if mode == "join-interrupt" then owner.interrupt()
        assert(!returned.await(100, TimeUnit.MILLISECONDS), s"$mode returned before physical sibling exit")
      finally
        release.countDown()
        owner.join(5000)
      assert(!owner.isAlive)
      if mode == "caller" then assert(observed.get().isInstanceOf[InterruptedException])
      else assert(observed.get() eq failure)
      assertEquals(flag.get(), mode == "caller" || mode == "join-interrupt")
      assertEquals(mutation.get(), 1)
      if mode == "callback" || mode == "caller" || mode == "join-interrupt" then assert(claims.get() <= 3)
  }

  test("an interrupted failing worker still reports its original error") {
    val failure = IllegalArgumentException("interrupted worker")
    val returned = CountDownLatch(1)
    val observed = AtomicReference[Throwable]()
    val owner = Thread.ofPlatform().unstarted(() => {
      try ParallelTasks.mapOrdered(Vector(0, 1), 2) { item =>
        if item == 0 then
          Thread.currentThread().interrupt()
          throw failure
        item
      }
      catch case error: Throwable => observed.set(error)
      finally returned.countDown()
    })
    owner.start()
    val settled = returned.await(1, TimeUnit.SECONDS)
    if !settled then owner.interrupt()
    owner.join(5000)
    assert(!owner.isAlive)
    assert(settled, "Worker error was lost because completion publication was interrupted")
    assert(observed.get() eq failure)
  }
