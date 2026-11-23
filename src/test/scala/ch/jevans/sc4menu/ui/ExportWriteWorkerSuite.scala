package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, ExecutionException, TimeUnit}
import java.util.logging.Logger
import javax.swing.SwingWorker

class ExportWriteWorkerSuite extends munit.FunSuite:
  test("closed admission never enters modal action") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.open = false
      var entered = false
      f.owner.withAdmission(_ => entered = true)
      assert(!entered)
    }
  }

  test("modal reservation rejects nested normal or managed request and retires continuation") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      var nested = false
      f.owner.withAdmission { current =>
        assert(!f.owner.isIdle)
        f.owner.withAdmission(_ => nested = true)
        f.owner.retire()
        assert(!current())
      }
      assert(!nested && f.owner.isIdle)
    }
  }

  for fails <- Vector(false, true) do
    test(s"close before queued done suppresses UI but observes physical outcome ($fails)") {
      val f = Fixture()
      val done = SwingDispatch.onEdtAndWait {
        f.start(() => if fails then throw IllegalStateException("physical failure") else "written")
        val w = f.worker
        if fails then intercept[ExecutionException](w.get(5, TimeUnit.SECONDS)) else w.get(5, TimeUnit.SECONDS)
        val completion = f.observe(w)
        f.open = false
        f.owner.retire()
        completion
      }
      await(done)
      assertEquals(f.presented, Vector.empty)
      assertEquals(f.completed, if fails then Vector.empty else Vector("written"))
      SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
    }

  test("retirement retains uncancelled physical admission until completion") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val done = SwingDispatch.onEdtAndWait {
      f.start(() => { entered.countDown(); release.await(); "written" })
      f.observe(f.worker)
    }
    await(entered)
    try SwingDispatch.onEdtAndWait {
      f.owner.retire()
      assert(!f.owner.isIdle && !f.worker.isCancelled && !f.busy.isActive)
      var admitted = false
      f.owner.withAdmission(_ => admitted = true)
      assert(!admitted)
    }
    finally release.countDown()
    await(done)
    assertEquals(f.completed, Vector("written"))
    assertEquals(f.presented, Vector.empty)
  }

  test("reentrant retirement in completion revokes continuation") {
    val f = Fixture()
    f.result = (_, _, current) => { f.owner.retire(); if current() then f.presented :+= "dialog" }
    val done = SwingDispatch.onEdtAndWait { f.start(); f.observe(f.worker) }
    await(done)
    assertEquals(f.presented, Vector.empty)
    SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
  }

  test("current completion runs background once and presents on EDT, releasing busy") {
    val f = Fixture()
    var builds = 0
    f.result = (value, _, current) => {
      require(javax.swing.SwingUtilities.isEventDispatchThread && current())
      f.presented :+= value
      var nested = false
      f.owner.withAdmission(_ => nested = true)
      require(!nested)
    }
    val done = SwingDispatch.onEdtAndWait {
      f.start(() => { require(!javax.swing.SwingUtilities.isEventDispatchThread); builds += 1; "written" })
      f.observe(f.worker)
    }
    await(done)
    assertEquals(builds, 1)
    assertEquals(f.presented, Vector("written"))
    SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
  }

  test("current physical exception presents and releases busy") {
    val f = Fixture()
    val done = SwingDispatch.onEdtAndWait { f.start(() => throw IllegalStateException("physical")); f.observe(f.worker) }
    await(done)
    assertEquals(f.presented, Vector("failure"))
    SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
  }

  for phase <- Vector("observation", "presentation") do
    test(s"throwing completion callback releases captured busy and admission ($phase)") {
      val f = Fixture()
      if phase == "observation" then f.observeResult = _ => throw IllegalStateException("logging")
      else f.result = (_, _, _) => throw IllegalStateException("dialog")
      val done = SwingDispatch.onEdtAndWait { f.start(); f.observe(f.worker) }
      await(done)
      SwingDispatch.onEdtAndWait(assert(f.owner.isIdle && !f.busy.isActive))
    }

  test("cancelled and throwing modal actions release their reservation") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.owner.withAdmission(_ => ())
      assert(f.owner.isIdle)
      intercept[IllegalStateException](f.owner.withAdmission(_ => throw IllegalStateException("modal")))
      assert(f.owner.isIdle)
    }
  }

  test("busy acquisition retirement prevents physical launch and releases busy") {
    var owner: ExportWriteWorker[String] = null
    val busy = MainWindowBusySlot(_ => { owner.retire(); closedOperation() })
    owner = ExportWriteWorker[String](busy, Logger.getAnonymousLogger(), () => true)
    var builds = 0
    SwingDispatch.onEdtAndWait {
      owner.withAdmission(_ => owner.start("write", () => { builds += 1; "result" }, _ => (), (_, _, _) => (), (_, _, _) => ()))
      assert(owner.isIdle && !busy.isActive)
    }
    assertEquals(builds, 0)
  }

  test("busy acquisition and scheduling exceptions release admission") {
    for scheduling <- Vector(false, true) do
      val busy = MainWindowBusySlot(_ => if scheduling then closedOperation() else throw IllegalStateException("begin"))
      val owner = ExportWriteWorker[String](busy, Logger.getAnonymousLogger(), () => true,
        execute = Some(_ => throw IllegalStateException("execute")))
      SwingDispatch.onEdtAndWait {
        intercept[IllegalStateException](owner.withAdmission(_ => owner.start("write", () => "result", _ => (), (_, _, _) => (), (_, _, _) => ())))
        assert(owner.isIdle && !busy.isActive)
      }
  }

  test("failed physical result can queue repair after admission release; close suppresses it") {
    for close <- Vector(false, true) do
      val f = Fixture()
      val repairDone = CountDownLatch(1)
      var repaired = false
      f.result = (_, _, _) => {
        f.owner.continueAfterCompletion(() => { require(f.owner.isIdle); repaired = true })
        if close then f.owner.retire()
        javax.swing.SwingUtilities.invokeLater(() => repairDone.countDown())
      }
      val done = SwingDispatch.onEdtAndWait { f.start(); f.observe(f.worker) }
      await(done)
      await(repairDone)
      assertEquals(repaired, !close)
  }

  private def closedOperation(): MainWindowBusyOperation =
    val operation = new MainWindowBusyOperation(null, 0L)
    val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    field.setAccessible(true)
    field.setBoolean(operation, true)
    operation

  private class Fixture:
    var open = true
    var completed = Vector.empty[String]
    var presented = Vector.empty[String]
    var result: (String, MainWindowBusyOperation, () => Boolean) => Unit =
      (value, _, _) => presented :+= value
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    var observeResult: String => Unit = value => completed :+= value
    val busy = MainWindowBusySlot(_ => closedOperation())
    val owner = ExportWriteWorker[String](busy, logger, () => open)
    def start(build: () => String = () => "written"): Unit = owner.withAdmission { _ =>
      owner.start("writing", build, observeResult, result,
        (_, _, _) => presented :+= "failure")
    }
    def worker: SwingWorker[String, Unit] =
      val field = owner.getClass.getDeclaredFields.find(_.getName.endsWith("worker")).get
      field.setAccessible(true)
      field.get(owner).asInstanceOf[Option[SwingWorker[String, Unit]]].get
    def observe(w: SwingWorker[String, Unit]): CountDownLatch =
      val done = CountDownLatch(1)
      w.addPropertyChangeListener(event => if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      done

  private def await(latch: CountDownLatch): Unit =
    assert(latch.await(5, TimeUnit.SECONDS), "Writer completion did not dispatch")
