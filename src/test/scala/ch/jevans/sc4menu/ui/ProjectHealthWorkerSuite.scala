package ch.jevans.sc4menu.ui

import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, ExecutionException, TimeUnit}
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class ProjectHealthWorkerSuite extends munit.FunSuite:
  for fails <- Vector(false, true) do
    test(s"closed completed Health cannot publish/fail/restore (failure=$fails)") {
      withFixture { f =>
        val done = SwingDispatch.onEdtAndWait {
          val old = f.start(() => if fails then throw IllegalStateException("closed") else "old")
          if fails then intercept[ExecutionException](old.get(5, TimeUnit.SECONDS)) else old.get(5, TimeUnit.SECONDS)
          f.open = false
          f.owner.retire()
          f.observe(old)
        }
        await(done)
        assert(f.events.isEmpty)
        SwingDispatch.onEdtAndWait(assert(!f.busy.isActive))
      }
    }

  test("failure from obsolete Health cannot report or restore load-owned button") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val old = f.start(() => throw IllegalStateException("old"))
        intercept[ExecutionException](old.get(5, TimeUnit.SECONDS))
        f.current = false
        f.restoreAllowed = false
        f.observe(old)
      }
      await(done)
      assert(f.events.isEmpty)
    }
  }

  test("retired old success cannot clear a replacement or restore its button") {
    withFixture { f =>
      val release = CountDownLatch(1)
      try
        val done = SwingDispatch.onEdtAndWait {
          val old = f.start(() => "old")
          old.get(5, TimeUnit.SECONDS)
          f.owner.retire()
          f.events.clear() // Retirement may release the old button before replacement acquires it.
          f.start(() => { release.await(); "new" })
          f.observe(old)
        }
        await(done)
        assert(f.events.isEmpty)
        SwingDispatch.onEdtAndWait(assert(!f.owner.isIdle && f.busy.isActive))
      finally release.countDown()
    }
  }

  test("duplicate and closed admissions do not acquire busy or run planner") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      try
        val first = SwingDispatch.onEdtAndWait(f.start(() => { entered.countDown(); release.await(); "first" }))
        await(entered)
        SwingDispatch.onEdtAndWait {
          assert(!f.admit(() => "duplicate"))
          f.owner.retire()
          f.open = false
          assert(!f.admit(() => "closed"))
        }
      finally release.countDown()
    }
  }

  test("publication reentrancy cannot restore after retiring into a load") {
    withFixture { f =>
      f.publishAction = (_, _) => {
        f.events.add("publish")
        f.restoreAllowed = false
        f.owner.retire()
      }
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(() => "current")))
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("publish"))
    }
  }

  test("current success builds off EDT and restores after publication") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(() => { require(!SwingUtilities.isEventDispatchThread); "current" })))
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("publish:current", "restore"))
      SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
    }
  }

  test("preview supersession rejects result but releases Health-owned button") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val old = f.start(() => "old")
        old.get(5, TimeUnit.SECONDS)
        f.current = false
        f.observe(old)
      }
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("restore"))
    }
  }

  test("current failure restores after error presentation and releases owned busy") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(() => throw IllegalStateException("current failure"))))
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("failure", "restore"))
      SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
    }
  }

  test("running close releases busy immediately and lets planner finish uncancelled") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val finished = CountDownLatch(1)
      val worker = SwingDispatch.onEdtAndWait(f.start(() => {
        entered.countDown()
        release.await()
        finished.countDown()
        "old"
      }))
      await(entered)
      try
        SwingDispatch.onEdtAndWait {
          f.open = false
          f.owner.retire()
          assert(f.owner.isIdle && !f.busy.isActive)
          assert(!worker.isCancelled)
        }
      finally release.countDown()
      await(finished)
      await(f.observe(worker))
      assert(f.events.isEmpty)
    }
  }

  test("load/fence button ownership suppresses restoration for a successful Health result") {
    withFixture { f =>
      val done = SwingDispatch.onEdtAndWait {
        val worker = f.start(() => "current")
        worker.get(5, TimeUnit.SECONDS)
        f.restoreAllowed = false
        f.observe(worker)
      }
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("publish:current"))
      SwingDispatch.onEdtAndWait(assert(!f.busy.isActive))
    }
  }

  test("error modal retirement suppresses later completion without cancelling planner") {
    withFixture { f =>
      f.failureAction = _ => {
        f.events.add("failure")
        f.restoreAllowed = false
        f.owner.retire()
      }
      val done = SwingDispatch.onEdtAndWait(f.observe(f.start(() => throw IllegalStateException("error"))))
      await(done)
      assertEquals(f.events.asScala.toVector, Vector("failure"))
    }
  }

  test("button restoration reentrantly starting replacement retains its ownership") {
    withFixture { f =>
      val release = CountDownLatch(1)
      try
        f.restoreAction = () => {
          f.events.add("restore")
          f.restoreAction = () => ()
          f.start(() => { release.await(); "new" })
        }
        val done = SwingDispatch.onEdtAndWait(f.observe(f.start(() => "old")))
        await(done)
        assertEquals(f.events.asScala.toVector, Vector("publish:old", "restore"))
        SwingDispatch.onEdtAndWait(assert(!f.owner.isIdle && f.busy.isActive))
      finally release.countDown()
    }
  }

  test("lifecycle mutation requires EDT") {
    withFixture { f =>
      intercept[IllegalArgumentException](f.owner.retire())
      intercept[IllegalArgumentException](f.admit(() => "wrong thread"))
    }
  }

  test("acquisition callback retirement and replacement must not retire the replacement") {
    withFixture { f =>
      val release = CountDownLatch(1)
      var replacement: SwingWorker[String, Unit] = null
      val oldBuilds = java.util.concurrent.atomic.AtomicInteger()
      try
        SwingDispatch.onEdtAndWait {
          f.acquireAction = () => {
            f.acquireAction = () => ()
            f.owner.retire()
            f.events.clear()
            replacement = f.start(() => { release.await(); "new" })
          }
          assert(f.admit(() => { oldBuilds.incrementAndGet(); "old" }))
          assert(!f.owner.isIdle && f.busy.isActive)
        }
      finally release.countDown()
      await(f.observe(replacement))
      assertEquals(oldBuilds.get(), 0)
      assertEquals(f.events.asScala.toVector, Vector("publish:new", "restore"))
    }
  }

  test("acquisition failure releases ownership and busy before propagating") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.acquireAction = () => throw IllegalStateException("acquisition failed")
        intercept[IllegalStateException](f.admit(() => "unused"))
        assert(f.owner.isIdle && !f.busy.isActive)
      }
      assertEquals(f.events.asScala.toVector, Vector("restore"))
    }
  }

  private class Fixture:
    var open = true
    var current = true
    var restoreAllowed = true
    val events = CopyOnWriteArrayList[String]()
    var publishAction: (String, () => Boolean) => Unit = (result, _) => events.add(s"publish:$result")
    var acquireAction: () => Unit = () => ()
    var failureAction: Throwable => Unit = _ => events.add("failure")
    var restoreAction: () => Unit = () => events.add("restore")
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val busy = MainWindowBusySlot(_ => {
      val operation = new MainWindowBusyOperation(null, 0L)
      val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      closed.setAccessible(true)
      closed.setBoolean(operation, true)
      operation
    })
    val owner = ProjectHealthWorker[String](busy, logger, () => open)
    val observations = java.util.IdentityHashMap[SwingWorker[String, Unit], CountDownLatch]()
    def admit(build: () => String): Boolean =
      owner.start(build, () => current, () => restoreAllowed,
        () => acquireAction(),
        (result, guard) => { require(SwingUtilities.isEventDispatchThread); publishAction(result, guard) },
        error => failureAction(error),
        () => restoreAction())
    def start(build: () => String): SwingWorker[String, Unit] =
      val release = CountDownLatch(1)
      require(admit(() => { release.await(); build() }))
      val field = owner.getClass.getDeclaredFields.find(_.getName.endsWith("activeSlot")).get
      field.setAccessible(true)
      val worker = field.get(owner).asInstanceOf[Option[Product]].get.productElement(0).asInstanceOf[SwingWorker[String, Unit]]
      val done = CountDownLatch(1)
      worker.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      observations.put(worker, done)
      release.countDown()
      worker
    def observe(worker: SwingWorker[String, Unit]): CountDownLatch = observations.get(worker)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally SwingDispatch.onEdtAndWait {
      f.open = false
      f.owner.retire()
      f.busy.cancel()
    }

  private def await(latch: CountDownLatch): Unit =
    assert(latch.await(5, TimeUnit.SECONDS), "Health completion did not dispatch")
