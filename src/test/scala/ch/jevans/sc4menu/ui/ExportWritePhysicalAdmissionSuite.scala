package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.nio.file.Path
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.SwingWorker

class ExportWritePhysicalAdmissionSuite extends munit.FunSuite:
  private val root = Path.of("/tmp/sc4-export-physical-admission")
  private def closedOperation(): MainWindowBusyOperation =
    val operation = new MainWindowBusyOperation(null, 0L)
    val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    field.setAccessible(true)
    field.setBoolean(operation, true)
    operation
  private def await(latch: CountDownLatch): Unit = assert(latch.await(5, TimeUnit.SECONDS))

  test("queued and retired export retains physical admission through registration, releases before presentation") {
    val registry = new OutputWriteAdmission
    val lease = registry.reserveWrite(root.resolve("patch.dat")).toOption.get
    val enteredRegistration = CountDownLatch(1)
    val releaseRegistration = CountDownLatch(1)
    val done = CountDownLatch(1)
    var queued: SwingWorker[String, Unit] = null
    var buildWasOnEdt = true
    var completed = false
    var observedActiveCount = -1
    var presented = false
    val owner = ExportWriteWorker[String](MainWindowBusySlot(_ => closedOperation()), Logger.getAnonymousLogger(), () => true,
      execute = Some(next => queued = next))
    SwingDispatch.onEdtAndWait {
      owner.withAdmission(_ => owner.start("write", () =>
        buildWasOnEdt = javax.swing.SwingUtilities.isEventDispatchThread
        enteredRegistration.countDown()
        require(releaseRegistration.await(5, TimeUnit.SECONDS))
        "written",
        _ => { completed = true; observedActiveCount = registry.activeCount },
        (_, _, _) => presented = true, (_, _, _) => (), physicalAdmission = Some(lease)))
      queued.addPropertyChangeListener(event => if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      assert(registry.reserveMigration(Vector(root)).isLeft, "Queued worker is already admitted")
      owner.retire()
      assert(registry.reserveMigration(Vector(root)).isLeft, "UI retirement cannot revoke physical ownership")
    }
    val thread = new Thread(() => queued.run())
    thread.start()
    try
      await(enteredRegistration)
      assert(registry.reserveMigration(Vector(root)).isLeft, "Registration still belongs to the write")
      releaseRegistration.countDown()
      thread.join(5000)
      await(done)
      assert(completed)
      assert(!buildWasOnEdt, "Resource preparation and registration execute off EDT")
      assertEquals(observedActiveCount, 0)
      assert(!presented)
      val migration = registry.reserveMigration(Vector(root)).toOption.get
      migration.close()
    finally
      releaseRegistration.countDown()
      thread.join(5000)
  }

  for failure <- Vector("busy", "schedule", "queuedSchedule") do
    test(s"failed start releases lease and abandoned queued work cannot write ($failure)") {
      val registry = new OutputWriteAdmission
      val lease = registry.reserveWrite(root.resolve("patch.dat")).toOption.get
      var queued: SwingWorker[String, Unit] = null
      var builds = 0
      val busy = MainWindowBusySlot(_ => if failure == "busy" then throw IllegalStateException("busy") else closedOperation())
      val owner = ExportWriteWorker[String](busy, Logger.getAnonymousLogger(), () => true, execute = Some(next =>
        if failure == "queuedSchedule" then queued = next
        throw IllegalStateException("scheduler")))
      SwingDispatch.onEdtAndWait {
        intercept[IllegalStateException] {
          owner.withAdmission(_ => owner.start("write", () => { builds += 1; "written" }, _ => (), (_, _, _) => (), (_, _, _) => (), Some(lease)))
        }
        assert(owner.isIdle)
        assertEquals(registry.activeCount, 0)
      }
      if queued != null then
        queued.run()
        intercept[java.util.concurrent.ExecutionException](queued.get())
      assertEquals(builds, 0)
    }

  test("retirement during busy acquisition releases lease without executing") {
    val registry = new OutputWriteAdmission
    val lease = registry.reserveWrite(root.resolve("patch.dat")).toOption.get
    var owner: ExportWriteWorker[String] = null
    var builds = 0
    val busy = MainWindowBusySlot(_ => { owner.retire(); closedOperation() })
    owner = ExportWriteWorker[String](busy, Logger.getAnonymousLogger(), () => true)
    SwingDispatch.onEdtAndWait {
      owner.withAdmission(_ => owner.start("write", () => { builds += 1; "written" }, _ => (), (_, _, _) => (), (_, _, _) => (), Some(lease)))
      assert(owner.isIdle)
      assertEquals(registry.activeCount, 0)
    }
    assertEquals(builds, 0)
  }

  test("scheduler error after execution starts does not release running physical ownership") {
    val registry = new OutputWriteAdmission
    val lease = registry.reserveWrite(root.resolve("patch.dat")).toOption.get
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    var thread: Thread = null
    val owner = ExportWriteWorker[String](MainWindowBusySlot(_ => closedOperation()), Logger.getAnonymousLogger(), () => true,
      execute = Some(next =>
        thread = new Thread(() => next.run())
        thread.start()
        require(entered.await(5, TimeUnit.SECONDS))
        throw IllegalStateException("after dispatch")))
    try
      SwingDispatch.onEdtAndWait {
        intercept[IllegalStateException] {
          owner.withAdmission(_ => owner.start("write", () =>
            entered.countDown()
            require(release.await(5, TimeUnit.SECONDS))
            "written", _ => (), (_, _, _) => (), (_, _, _) => (), Some(lease)))
        }
      }
      assert(registry.reserveMigration(Vector(root)).isLeft)
      release.countDown()
      thread.join(5000)
      assert(!thread.isAlive)
      assertEquals(registry.activeCount, 0)
    finally
      release.countDown()
      if thread != null then thread.join(5000)
  }

  test("failed build releases physical ownership before completion observation") {
    val registry = new OutputWriteAdmission
    val lease = registry.reserveWrite(root.resolve("patch.dat")).toOption.get
    var queued: SwingWorker[String, Unit] = null
    val owner = ExportWriteWorker[String](MainWindowBusySlot(_ => closedOperation()), Logger.getAnonymousLogger(), () => true,
      execute = Some(next => queued = next))
    SwingDispatch.onEdtAndWait {
      owner.withAdmission(_ => owner.start("write", () => throw java.io.IOException("build"), _ => (), (_, _, _) => (), (_, _, _) => (), Some(lease)))
    }
    queued.run()
    intercept[java.util.concurrent.ExecutionException](queued.get())
    assertEquals(registry.activeCount, 0)
  }

  test("start without lifecycle admission releases its supplied physical lease") {
    val registry = new OutputWriteAdmission
    val lease = registry.reserveWrite(root.resolve("patch.dat")).toOption.get
    var builds = 0
    val owner = ExportWriteWorker[String](MainWindowBusySlot(_ => closedOperation()), Logger.getAnonymousLogger(), () => true)
    SwingDispatch.onEdtAndWait {
      owner.start("write", () => { builds += 1; "written" }, _ => (), (_, _, _) => (), (_, _, _) => (), Some(lease))
      assertEquals(registry.activeCount, 0)
      assert(owner.isIdle)
    }
    assertEquals(builds, 0)
  }
