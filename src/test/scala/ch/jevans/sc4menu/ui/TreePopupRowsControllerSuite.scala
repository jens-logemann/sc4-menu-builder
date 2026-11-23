package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean
import javax.swing.SwingUtilities

class TreePopupRowsControllerSuite extends munit.FunSuite:
  test("blocked preparation leaves EDT responsive and publishes cache before showing") {
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val shown = CountDownLatch(1)
    val pulse = CountDownLatch(1)
    val background = AtomicBoolean(false)
    var events = Vector.empty[String]
    val owner = TreePopupRowsController(error => throw error)
    try
      onEdt {
        owner.request(MenuScopeRowsPreparation(None, _ => {
          background.set(!SwingUtilities.isEventDispatchThread)
          entered.countDown()
          release.await()
          MenuScopeRowsBuild(Vector.empty)
        }, () => true, _ => { events :+= "cache" }), () => true) { _ =>
          events :+= "show"
          shown.countDown()
        }
        SwingUtilities.invokeLater(() => pulse.countDown())
      }
      await(entered)
      await(pulse)
      assertEquals(shown.getCount, 1L)
      release.countDown()
      await(shown)
      onEdt { assertEquals(events, Vector("cache", "show")) }
      assert(background.get())
    finally release.countDown()
  }

  test("superseded, cancelled and stale preparation cannot publish after physical exit") {
    for mode <- Vector("superseded", "cancelled", "context", "host") do
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val exited = CountDownLatch(1)
      val current = AtomicBoolean(true)
      val host = AtomicBoolean(true)
      val stalePublished = AtomicBoolean(false)
      val currentPublished = AtomicBoolean(false)
      val owner = TreePopupRowsController(error => throw error)
      try
        onEdt {
          owner.request(MenuScopeRowsPreparation(None, _ => {
            entered.countDown()
            var waiting = true
            while waiting do
              try
                release.await()
                waiting = false
              catch case _: InterruptedException => ()
            exited.countDown()
            MenuScopeRowsBuild(Vector.empty)
          }, () => current.get(), _ => stalePublished.set(true)), () => host.get())(_ => stalePublished.set(true))
        }
        await(entered)
        onEdt {
          mode match
            case "superseded" => owner.request(MenuScopeRowsPreparation.ready(Vector.empty), () => true)(_ => currentPublished.set(true))
            case "cancelled" => owner.cancel()
            case "context" => current.set(false)
            case "host" => host.set(false)
        }
        release.countDown()
        await(exited)
        awaitIdle(owner)
        onEdt { assert(!stalePublished.get(), mode) }
        assertEquals(currentPublished.get(), mode == "superseded")
      finally release.countDown()
  }

  test("publication reentry cannot show the obsolete popup") {
    val owner = TreePopupRowsController(error => throw error)
    var events = Vector.empty[String]
    onEdt {
      val ready = MenuScopeRowsPreparation.ready(Vector.empty).copy(publish = _ => {
        events :+= "old-cache"
        owner.request(MenuScopeRowsPreparation.ready(Vector.empty), () => true)(_ => events :+= "new-show")
      })
      owner.request(ready, () => true)(_ => events :+= "old-show")
      assertEquals(events, Vector("old-cache", "new-show"))
    }
  }

  test("ready empty rows stay immediate and never invoke background build") {
    onEdt {
      val owner = TreePopupRowsController(error => throw error)
      var shown = false
      val ready = MenuScopeRowsPreparation.ready(Vector.empty).copy(build = _ => throw AssertionError("unexpected build"))
      owner.request(ready, () => true) { rows => assertEquals(rows.rows, Vector.empty); shown = true }
      assert(shown)
    }
  }

  test("background failure reports on EDT without cache or popup publication") {
    val failed = CountDownLatch(1)
    val owner = TreePopupRowsController(error => {
      assert(SwingUtilities.isEventDispatchThread)
      assertEquals(error.getMessage, "broken")
      failed.countDown()
    })
    onEdt {
      owner.request(MenuScopeRowsPreparation(None, _ => throw IllegalStateException("broken"), () => true,
        _ => throw AssertionError("cache published")), () => true)(_ => throw AssertionError("popup published"))
    }
    await(failed)
  }

  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Timed out waiting for controlled worker")

  private def awaitIdle(owner: TreePopupRowsController): Unit =
    val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
    var preparing = true
    while preparing && System.nanoTime() < deadline do
      onEdt { preparing = owner.isPreparing }
      if preparing then Thread.sleep(5L)
    assert(!preparing, "Popup completion did not settle")

  private def onEdt(body: => Unit): Unit =
    var failure: Option[Throwable] = None
    SwingUtilities.invokeAndWait(() => try body catch case error: Throwable => failure = Some(error))
    failure.foreach(throw _)
