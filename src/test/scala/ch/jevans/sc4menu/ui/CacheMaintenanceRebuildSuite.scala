package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.logging.Logger

class CacheMaintenanceRebuildSuite extends munit.FunSuite:
  private def slot() = MainWindowBusySlot(_ => {
    val op = new MainWindowBusyOperation(null, 0L)
    val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    field.setAccessible(true)
    field.setBoolean(op, true)
    op
  })

  for fails <- Vector(false, true) do
    test(s"newer workspace suppresses rebuild result/failure (failure=$fails)") {
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val completed = CountDownLatch(1)
      val busy = slot()
      val logger = Logger.getAnonymousLogger()
      logger.setUseParentHandlers(false)
      val owner = CacheMaintenanceWorker[String](busy, logger, () => true)
      var current = true
      var effects = Vector.empty[String]
      val worker = SwingDispatch.onEdtAndWait {
        assert(owner.startWithProgress(() => true, "rebuild", _ => {
          entered.countDown(); release.await()
          if fails then throw IllegalStateException("old") else "old"
        }, value => { effects :+= value; value }, _ => { effects :+= "failure"; "failure" }, () => current))
        val field = owner.getClass.getDeclaredFields.find(_.getName.endsWith("worker")).get
        field.setAccessible(true)
        val w = field.get(owner).asInstanceOf[Option[javax.swing.SwingWorker[String, String]]].get
        w.addPropertyChangeListener(event => if event.getPropertyName == "state" && event.getNewValue == javax.swing.SwingWorker.StateValue.DONE then completed.countDown())
        w
      }
      assert(entered.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait { current = false }
      release.countDown()
      assert(completed.await(5, TimeUnit.SECONDS))
      assertEquals(effects, Vector.empty)
      SwingDispatch.onEdtAndWait(assert(owner.isIdle && !busy.isActive))
    }

  for state <- Vector("current", "newer workspace", "closed") do
    test(s"queued rebuild progress uses latest chunk and live ownership ($state)") {
      var open = true
      var current = true
      var progress = Vector.empty[String]
      val owner = CacheMaintenanceWorker[String](slot(), Logger.getAnonymousLogger(), () => open)
      val completed = CountDownLatch(1)
      SwingDispatch.onEdtAndWait {
        assert(owner.startWithProgress(() => true, "rebuild", emit => {
          emit("one"); emit("two"); emit("three"); "result"
        }, identity, _ => "failure", () => current,
          (_, message) => { require(javax.swing.SwingUtilities.isEventDispatchThread); progress :+= message }))
        val field = owner.getClass.getDeclaredFields.find(_.getName.endsWith("worker")).get
        field.setAccessible(true)
        val w = field.get(owner).asInstanceOf[Option[javax.swing.SwingWorker[String, String]]].get
        w.get(5, TimeUnit.SECONDS) // Hold EDT while all chunks are accumulated.
        if state == "newer workspace" then current = false
        if state == "closed" then { open = false; owner.retire() }
        w.addPropertyChangeListener(event => if event.getPropertyName == "state" && event.getNewValue == javax.swing.SwingWorker.StateValue.DONE then completed.countDown())
      }
      assert(completed.await(5, TimeUnit.SECONDS))
      assertEquals(progress, if state == "current" then Vector("three") else Vector.empty)
    }

  test("prune and rebuild share confirmation/physical admission, including retired work") {
    val admission = CacheMaintenanceAdmission()
    val first = CacheMaintenanceWorker[String](slot(), Logger.getAnonymousLogger(), () => true, admission)
    val second = CacheMaintenanceWorker[String](slot(), Logger.getAnonymousLogger(), () => true, admission)
    val release = CountDownLatch(1)
    val done = CountDownLatch(1)
    try SwingDispatch.onEdtAndWait {
      assert(first.start(() => {
        assert(!second.start(() => true, "duplicate", () => "unused", identity, _ => "failure"))
        true
      }, "first", () => { release.await(); "first" }, identity, _ => "failure"))
      first.retire()
      assert(!second.start(() => true, "duplicate", () => "unused", identity, _ => "failure"))
      val field = first.getClass.getDeclaredFields.find(_.getName.endsWith("worker")).get
      field.setAccessible(true)
      val w = field.get(first).asInstanceOf[Option[javax.swing.SwingWorker[String, String]]].get
      w.addPropertyChangeListener(event => if event.getPropertyName == "state" && event.getNewValue == javax.swing.SwingWorker.StateValue.DONE then done.countDown())
    }
    finally release.countDown()
    assert(done.await(5, TimeUnit.SECONDS))
    SwingDispatch.onEdtAndWait {
      assert(second.start(() => false, "cancel", () => "unused", identity, _ => "failure") == false)
    }
  }
