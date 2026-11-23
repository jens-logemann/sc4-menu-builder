package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, ExecutionException, TimeUnit}
import java.util.logging.Logger
import javax.swing.SwingWorker

class CacheMaintenanceWorkerSuite extends munit.FunSuite:
  test("closed admission does not confirm or build") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.open = false
      assert(!f.start())
      assertEquals(f.confirmed, 0)
    }
  }

  test("close during confirmation prevents admitted filesystem work") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.confirm = () => { f.open = false; f.owner.retire(); true }
      assert(!f.start())
      assert(f.owner.isIdle && !f.busy.isActive)
    }
  }

  test("confirmation admission prevents a nested duplicate") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.confirm = () => { f.confirm = () => false; assert(!f.start()); false }
      assert(!f.start())
      assert(f.owner.isIdle)
      assertEquals(f.confirmed, 1)
    }
  }

  for failure <- Vector(false, true) do
    test(s"completed prune after close cannot present (failure=$failure)") {
      val f = Fixture()
      val done = SwingDispatch.onEdtAndWait {
        assert(f.start(() => if failure then throw IllegalStateException("old") else "old"))
        val w = f.worker
        if failure then intercept[ExecutionException](w.get(5, TimeUnit.SECONDS)) else w.get(5, TimeUnit.SECONDS)
        f.open = false
        f.owner.retire()
        assert(!f.busy.isActive)
        f.observe(w)
      }
      await(done)
      assertEquals(f.presented, Vector.empty)
    }

  test("retired running prune retains physical admission and completes uncancelled") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val done = SwingDispatch.onEdtAndWait {
      assert(f.start(() => { entered.countDown(); release.await(); "old" }))
      f.observe(f.worker)
    }
    await(entered)
    try SwingDispatch.onEdtAndWait {
      val w = f.worker
      f.owner.retire()
      assert(!f.owner.isIdle && !f.busy.isActive && !w.isCancelled)
      assert(!f.start())
    }
    finally release.countDown()
    await(done)
    assertEquals(f.presented, Vector.empty)
    SwingDispatch.onEdtAndWait(assert(f.owner.isIdle))
  }

  test("presentation failure still releases busy if failure dialog also throws") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.success = _ => throw IllegalStateException("presentation")
      f.failure = _ => throw IllegalStateException("error dialog")
      // Run completion directly to inspect its finally even when callback errors escape.
      assert(f.start())
      val w = f.worker
      w.get(5, TimeUnit.SECONDS)
      val done = w.getClass.getDeclaredMethod("done")
      done.setAccessible(true)
      try
        intercept[java.lang.reflect.InvocationTargetException](done.invoke(w))
        assert(f.owner.isIdle && !f.busy.isActive)
      finally
        f.success = identity
        f.failure = _ => "failure"
        f.open = false
        f.owner.retire()
    }
  }

  test("current success and failure present on EDT and release physical admission") {
    for fails <- Vector(false, true) do
      val f = Fixture()
      val done = SwingDispatch.onEdtAndWait {
        assert(f.start(() => { require(!javax.swing.SwingUtilities.isEventDispatchThread); if fails then throw IllegalStateException("current") else "current" }))
        f.observe(f.worker)
      }
      await(done)
      assertEquals(f.presented, Vector(if fails then "failure" else "current"))
      SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
  }

  test("cancelled and throwing confirmation release only their reservation") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.confirm = () => false
      assert(!f.start() && f.owner.isIdle && !f.busy.isActive)
      f.confirm = () => throw IllegalStateException("confirmation")
      intercept[IllegalStateException](f.start())
      assert(f.owner.isIdle && !f.busy.isActive)
    }
  }

  test("retired confirmation retains shared admission until its modal returns") {
    val f = Fixture()
    val done = SwingDispatch.onEdtAndWait {
      f.confirm = () => {
        f.owner.retire()
        f.confirm = () => true
        assert(!f.start(() => "nested"))
        true
      }
      assert(!f.start(() => "old"))
      assert(f.owner.isIdle && !f.busy.isActive)
      assert(f.start(() => "new"))
      f.observe(f.worker)
    }
    await(done)
    assertEquals(f.presented, Vector("new"))
  }

  for fails <- Vector(false, true) do
    test(s"completion modal retains admission and retirement releases captured busy (failure=$fails)") {
      val f = Fixture()
      var rejected = false
      def modal(): String =
        rejected = !f.start()
        f.owner.retire()
        "terminal"
      f.success = _ => modal()
      f.failure = _ => modal()
      val done = SwingDispatch.onEdtAndWait {
        assert(f.start(() => if fails then throw IllegalStateException("current") else "current"))
        f.observe(f.worker)
      }
      await(done)
      assert(rejected)
      SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
    }

  test("lifecycle mutations require EDT") {
    val f = Fixture()
    intercept[IllegalArgumentException](f.owner.retire())
    intercept[IllegalArgumentException](f.start())
  }

  private class Fixture:
    var open = true
    var confirmed = 0
    var presented = Vector.empty[String]
    var confirm: () => Boolean = () => true
    var success: String => String = value => { require(javax.swing.SwingUtilities.isEventDispatchThread); presented :+= value; value }
    var failure: Throwable => String = _ => { presented :+= "failure"; "failure" }
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val busy = MainWindowBusySlot(_ => {
      val operation = new MainWindowBusyOperation(null, 0L)
      val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      field.setAccessible(true)
      field.setBoolean(operation, true)
      operation
    })
    val owner = CacheMaintenanceWorker[String](busy, logger, () => open)
    def start(build: () => String = () => "current"): Boolean =
      owner.start(() => { confirmed += 1; confirm() }, "pruning", build, value => success(value), error => failure(error))
    def worker: SwingWorker[String, String] =
      val field = owner.getClass.getDeclaredFields.find(_.getName.endsWith("worker")).get
      field.setAccessible(true)
      field.get(owner).asInstanceOf[Option[SwingWorker[String, String]]].get
    def observe(w: SwingWorker[String, String]): CountDownLatch =
      val done = CountDownLatch(1)
      w.addPropertyChangeListener(event => if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      done

  private def await(latch: CountDownLatch): Unit =
    assert(latch.await(5, TimeUnit.SECONDS), "Prune completion did not dispatch")
