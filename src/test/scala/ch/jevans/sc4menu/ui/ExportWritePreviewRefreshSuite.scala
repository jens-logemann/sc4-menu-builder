package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuExportPlan

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicReference}
import javax.swing.{SwingUtilities, SwingWorker}

class ExportWritePreviewRefreshSuite extends munit.FunSuite:
  private val plan = MenuExportPlan(Vector.empty, Vector.empty)

  private def onEdt(body: => Unit): Unit = SwingUtilities.invokeAndWait(() => body)
  private def await(latch: CountDownLatch): Unit =
    val signalled = latch.await(5, TimeUnit.SECONDS)
    assert(signalled, "Timed out waiting for worker")

  test("blocked preview planner leaves EDT responsive and resumes exact published plan once on EDT") {
    val refresh = ExportWritePreviewRefresh()
    val started = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val eventProcessed = CountDownLatch(1)
    val writes = AtomicInteger()
    val written = AtomicReference[MenuExportPlan]()
    val completion = AtomicReference[() => Unit]()
    val workerFailure = AtomicReference[Throwable]()
    val plannerOnEdt = AtomicBoolean(true)
    val continuationOnEdt = AtomicBoolean(false)
    var scheduled = 0
    val schedule: (MainWindowBusyStage, () => Unit) => Unit = (stage, complete) =>
      scheduled += 1
      require(stage.thread == MainWindowBusyStageThread.Background)
      completion.set(complete)
      val worker = new SwingWorker[Unit, Unit]:
        override def doInBackground(): Unit = stage.run()
        override def done(): Unit =
          try
            get()
            complete()
          catch case error: Throwable => workerFailure.set(error)
          finally finished.countDown()
      worker.execute()
    def request(): Unit = refresh.request("preview", () => {
      plannerOnEdt.set(SwingUtilities.isEventDispatchThread)
      started.countDown()
      if !release.await(5, TimeUnit.SECONDS) then throw IllegalStateException("Planner release timed out")
      Some(plan)
    }, () => true, _ => true, published => {
      continuationOnEdt.set(SwingUtilities.isEventDispatchThread)
      written.set(published)
      writes.incrementAndGet()
    })(schedule)
    try
      onEdt(request())
      await(started)
      onEdt {
        request()
        eventProcessed.countDown()
      }
      await(eventProcessed)
      assertEquals(writes.get(), 0)
      assertEquals(scheduled, 1)
    finally release.countDown()
    await(finished)
    Option(workerFailure.get()).foreach(throw _)
    assert(!plannerOnEdt.get())
    assert(continuationOnEdt.get())
    assert(written.get() eq plan)
    assertEquals(writes.get(), 1)
    onEdt(completion.get()())
    assertEquals(writes.get(), 1)
    assert(!refresh.isPending)
  }

  test("changed request, rejected publication and incompatible projection never continue Write") {
    for mode <- Vector("changed", "unpublished", "incompatible") do
      val refresh = ExportWritePreviewRefresh()
      val current = AtomicBoolean(true)
      val writes = AtomicInteger()
      var stage: MainWindowBusyStage = null
      var complete: () => Unit = null
      onEdt {
        refresh.request("preview", () => Option.when(mode != "unpublished")(plan),
          () => current.get(), _ => mode != "incompatible", _ => writes.incrementAndGet()) { (s, c) =>
          stage = s
          complete = c
        }
      }
      stage.run()
      if mode == "changed" then current.set(false)
      onEdt(complete())
      assertEquals(writes.get(), 0, mode)
      assert(!refresh.isPending)
  }

  test("failed planner releases pending request and cannot complete a later request") {
    val refresh = ExportWritePreviewRefresh()
    var stage: MainWindowBusyStage = null
    var oldComplete: () => Unit = null
    onEdt {
      refresh.request("preview", () => throw IllegalStateException("broken planner"), () => true, _ => true,
        _ => fail("Failed planner must not write")) { (s, c) => stage = s; oldComplete = c }
    }
    intercept[IllegalStateException](stage.run())
    assert(!refresh.isPending)
    var nextComplete: () => Unit = null
    val writes = AtomicInteger()
    onEdt {
      refresh.request("preview", () => Some(plan), () => true, _ => true, _ => writes.incrementAndGet()) {
        (s, c) => stage = s; nextComplete = c
      }
      oldComplete()
      assert(refresh.isPending)
    }
    stage.run()
    onEdt(nextComplete())
    assertEquals(writes.get(), 1)
  }

  test("request invalidated before background work skips planning") {
    val refresh = ExportWritePreviewRefresh()
    val current = AtomicBoolean(true)
    var planned = false
    var stage: MainWindowBusyStage = null
    var complete: () => Unit = null
    onEdt {
      refresh.request("preview", () => { planned = true; Some(plan) }, () => current.get(), _ => true,
        _ => throw IllegalStateException("Stale request must not write")) { (s, c) => stage = s; complete = c }
    }
    current.set(false)
    stage.run()
    onEdt(complete())
    assert(!planned)
    assert(!refresh.isPending)
  }

  test("scheduling failure releases pending request") {
    val refresh = ExportWritePreviewRefresh()
    val failure = AtomicReference[Throwable]()
    onEdt {
      try refresh.request("preview", () => Some(plan), () => true, _ => true, _ => ()) {
        (_, _) => throw IllegalStateException("Cannot schedule")
      }
      catch case error: Throwable => failure.set(error)
    }
    assertEquals(Option(failure.get()).map(_.getMessage), Some("Cannot schedule"))
    assert(!refresh.isPending)
  }
end ExportWritePreviewRefreshSuite
