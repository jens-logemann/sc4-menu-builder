package ch.jevans.sc4menu.ui

import java.util.concurrent.{CancellationException, CountDownLatch, ExecutionException, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import java.util.logging.{Handler, Level, LogRecord, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

class EntryRowsRefreshControllerSuite extends munit.FunSuite:
  private val rows = EntryTableRowsBuilder.Result(
    Vector.empty, Vector.empty, EntryFilterCounts.Empty, 0, "test", 0, 0,
    EntryTableRowsBuilder.BaseRows(Vector.empty, 0, "test")
  )
  private val result = EntryRowsRefreshController.Result(rows, None, usedPersistentSnapshot = true)

  test("build executes off EDT and current result publishes unchanged on EDT before readiness and completion") {
    val f = Fixture()
    val events = scala.collection.mutable.ArrayBuffer.empty[String]
    onEdt {
      val request = f.controller.beginRequest()
      f.controller.start(request, cancelled => {
        assert(!SwingUtilities.isEventDispatchThread)
        assert(!cancelled())
        result
      }, () => {
        assert(SwingUtilities.isEventDispatchThread)
        true
      }, completed => {
        assert(SwingUtilities.isEventDispatchThread)
        assert(completed eq result)
        assert(!f.controller.isIdle)
        assert(f.busy.isActive)
        events += "publish"
      })
      f.readyAction = () => {
        assert(f.controller.isIdle)
        events += "ready"
      }
      f.completionAction = () => {
        assert(!f.busy.isActive)
        events += "complete"
      }
    }
    await(f.completed)
    assertEquals(onEdt(events.toVector), Vector("publish", "ready", "complete"))
  }

  test("snapshot or scope rejection skips publication but releases current ownership and popup admission") {
    val f = Fixture()
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => result, () => false, _ => f.published.incrementAndGet())
    }
    await(f.completed)
    assertEquals(f.published.get(), 0)
    assertEquals(f.ready.get(), 1)
    assert(onEdt(f.controller.isIdle && !f.busy.isActive))
  }

  test("current context mismatch retries after releasing busy and preserves replacement completion") {
    val f = Fixture()
    val retries = AtomicInteger()
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => result, () => false, _ => fail("stale rows published"), Some(() => {
        assert(SwingUtilities.isEventDispatchThread)
        assert(f.controller.isIdle && !f.busy.isActive)
        retries.incrementAndGet()
        f.controller.start(f.controller.beginRequest(), _ => result, () => true, _ => f.published.incrementAndGet())
      }))
    }
    await(f.completed)
    assertEquals(retries.get(), 1)
    assertEquals(f.published.get(), 1)
    assertEquals(f.completionCount.get(), 1)
    assertEquals(f.ready.get(), 1)
  }

  test("pending filter popup waits for held replacement rows after context mismatch") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val shown = AtomicInteger()
    val popup = EntryFilterPopupRefresh(_ => shown.incrementAndGet())
    val anchor = new javax.swing.JPanel:
      override def isShowing: Boolean = true
    onEdt {
      f.readyAction = () => popup.rowsReady()
      popup.request(anchor, javax.swing.JPopupMenu()) {
        f.controller.start(f.controller.beginRequest(), _ => result, () => false, _ => fail("stale rows published"), Some(() => {
          f.controller.start(f.controller.beginRequest(), _ => {
            entered.countDown()
            release.await()
            result
          }, () => true, _ => f.published.incrementAndGet())
        }))
      }
    }
    try
      await(entered)
      onEdt { () }
      assertEquals(shown.get(), 0)
      assertEquals(f.ready.get(), 0)
    finally release.countDown()
    await(f.completed)
    onEdt { () }
    assertEquals(f.published.get(), 1)
    assertEquals(shown.get(), 1)
  }

  test("cancelled work never retries mismatched context") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val retries = AtomicInteger()
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => {
        entered.countDown()
        CountDownLatch(1).await()
        result
      }, () => false, _ => fail("cancelled rows published"), Some(() => retries.incrementAndGet()))
    }
    await(entered)
    onEdt(f.controller.cancelWorker())
    await(f.completed)
    assertEquals(retries.get(), 0)
  }

  test("cache-hit admission invalidates and cancels pending work without reopening its popup") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val interrupted = CountDownLatch(1)
    val observedCancellation = AtomicBoolean(false)
    onEdt {
      f.controller.start(f.controller.beginRequest(), cancelled => {
        entered.countDown()
        try CountDownLatch(1).await()
        catch case _: InterruptedException =>
          observedCancellation.set(cancelled())
          interrupted.countDown()
        result
      }, () => true, _ => f.published.incrementAndGet())
    }
    await(entered)
    onEdt(f.controller.beginRequest()) // Window may publish cached rows immediately after this call.
    await(interrupted)
    await(f.completed)
    assert(observedCancellation.get())
    assertEquals(f.published.get(), 0)
    assertEquals(f.ready.get(), 0)
    assertEquals(f.completionCount.get(), 0)
    assert(onEdt(f.controller.isIdle && !f.busy.isActive))
  }

  test("superseded completion cannot release the next request's worker or busy ownership") {
    val f = Fixture(completions = 2)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val secondEntered = CountDownLatch(1)
    val secondRelease = CountDownLatch(1)
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => {
        entered.countDown()
        release.await()
        result
      }, () => true, _ => fail("Superseded rows published"))
    }
    await(entered)
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => {
        secondEntered.countDown()
        secondRelease.await()
        result
      }, () => true, _ => f.published.incrementAndGet())
    }
    await(f.discarded)
    await(secondEntered)
    assert(onEdt(!f.controller.isIdle && f.busy.isActive))
    assertEquals(f.ready.get(), 0)
    secondRelease.countDown()
    release.countDown()
    await(f.completed)
    assertEquals(f.published.get(), 1)
    assertEquals(f.ready.get(), 1)
    assert(onEdt(f.controller.isIdle && !f.busy.isActive))
  }

  test("explicit cancellation releases current worker and completes readiness without publishing") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => {
        entered.countDown()
        CountDownLatch(1).await()
        result
      }, () => true, _ => f.published.incrementAndGet())
    }
    await(entered)
    onEdt(f.controller.cancelWorker())
    await(f.completed)
    assertEquals(f.published.get(), 0)
    assertEquals(f.ready.get(), 1)
    assert(onEdt(f.controller.isIdle && !f.busy.isActive))
  }

  test("build failure reports unavailable and still releases busy state and runs completion") {
    val f = Fixture()
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => throw IllegalStateException("synthetic failure"),
        () => true, _ => f.published.incrementAndGet())
    }
    await(f.completed)
    assertEquals(f.failures.get(), 1)
    assertEquals(f.published.get(), 0)
    assertEquals(f.ready.get(), 1)
    assert(onEdt(f.controller.isIdle && !f.busy.isActive))
  }

  test("builder-thrown cancellation retains wrapped failure status and releases ownership") {
    val f = Fixture()
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => throw CancellationException(),
        () => true, _ => f.published.incrementAndGet())
    }
    await(f.completed)
    // SwingWorker.get wraps a builder-thrown exception; retain the existing unavailable-status behavior.
    assertEquals(f.failures.get(), 1)
    assertEquals(f.ready.get(), 1)
    assert(onEdt(f.controller.isIdle && !f.busy.isActive))
  }

  test("forgotten completed rows cannot publish or reopen popup or resume prewarm") {
    val f = Fixture()
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => result, () => true, _ => f.published.incrementAndGet())
      completedBuild(f.controller)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }
    await(f.completed)
    assertEquals(f.published.get(), 0)
    assertEquals(f.ready.get(), 0)
    assertEquals(f.completionCount.get(), 0)
  }

  test("forgotten failed rows cannot overwrite reset status or run completion effects") {
    val f = Fixture()
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => throw IllegalStateException("old failure"), () => true, _ => ())
      completedBuild(f.controller)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }
    await(f.completed)
    assertEquals(f.failures.get(), 0)
    assertEquals(f.ready.get(), 0)
    assertEquals(f.completionCount.get(), 0)
  }

  test("forgotten completion retains replacement worker in the same request generation") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    onEdt {
      val request = f.controller.beginRequest()
      f.controller.start(request, _ => result, () => true, _ => f.published.incrementAndGet())
      completedBuild(f.controller)
      f.controller.forgetWorker()
      f.controller.start(request, _ => {
        entered.countDown()
        CountDownLatch(1).await()
        result
      }, () => true, _ => ())
    }
    await(entered)
    await(f.completed)
    try
      onEdt {
        assert(!f.controller.isIdle && f.busy.isActive)
        assertEquals(f.published.get(), 0)
        assertEquals(f.ready.get(), 0)
        assertEquals(f.completionCount.get(), 0)
      }
    finally onEdt {
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }
  }

  test("close rejects completed rows despite unchanged snapshot context") {
    val f = Fixture()
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => result, () => true, _ => f.published.incrementAndGet())
      completedBuild(f.controller)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }
    await(f.completed)
    assertEquals(f.published.get(), 0)
    assertEquals(f.ready.get(), 0)
    assertEquals(f.completionCount.get(), 0)
  }

  test("publication replacement followed by failure cannot affect new ownership") {
    val f = Fixture()
    val replaced = CountDownLatch(1)
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => result, () => true, _ => {
        f.controller.start(f.controller.beginRequest(), _ => {
          CountDownLatch(1).await()
          result
        }, () => true, _ => ())
        replaced.countDown()
        throw IllegalStateException("old publication failure")
      })
    }
    await(replaced)
    onEdt {
      assert(!f.controller.isIdle && f.busy.isActive)
      assertEquals(f.failures.get(), 0)
      assertEquals(f.ready.get(), 0)
      assertEquals(f.completionCount.get(), 0)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }
  }

  test("readiness admitting a cache-hit request suppresses old completion") {
    val f = Fixture()
    val ready = CountDownLatch(1)
    onEdt {
      f.readyAction = () => {
        f.controller.beginRequest()
        ready.countDown()
      }
      f.controller.start(f.controller.beginRequest(), _ => result, () => true, _ => ())
    }
    await(ready)
    onEdt {
      assert(f.controller.isIdle && !f.busy.isActive)
      assertEquals(f.completionCount.get(), 0)
    }
  }

  test("readiness failure still closes captured busy ownership") {
    val f = Fixture()
    onEdt {
      f.readyAction = () => throw IllegalStateException("readiness failure")
      f.controller.start(f.controller.beginRequest(), _ => result, () => true, _ => ())
    }
    await(f.completed)
    assert(onEdt(f.controller.isIdle && !f.busy.isActive))
  }

  test("idle admission is readable off EDT while lifecycle mutations require EDT") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    assert(f.controller.isIdle)
    onEdt {
      f.controller.start(f.controller.beginRequest(), _ => {
        entered.countDown()
        CountDownLatch(1).await()
        result
      }, () => true, _ => ())
    }
    await(entered)
    assert(!f.controller.isIdle)
    onEdt(f.controller.cancelWorker())
    await(f.completed)
    assert(f.controller.isIdle)
  }

  test("lifecycle rejects off-EDT mutations and stale request submission") {
    val f = Fixture()
    intercept[IllegalArgumentException](f.controller.beginRequest())
    onEdt {
      val old = f.controller.beginRequest()
      f.controller.beginRequest()
      intercept[IllegalArgumentException] {
        f.controller.start(old, _ => result, () => true, _ => ())
      }
      assert(f.controller.isIdle && !f.busy.isActive)
    }
  }

  private class Fixture(completions: Int = 1):
    val completed = CountDownLatch(completions)
    val published = AtomicInteger()
    val ready = AtomicInteger()
    val failures = AtomicInteger()
    val completionCount = AtomicInteger()
    val discarded = CountDownLatch(1)
    var readyAction: () => Unit = () => ()
    var completionAction: () => Unit = () => ()
    val busy = MainWindowBusySlot(_ => noOpBusyOperation())
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    logger.setLevel(Level.ALL)
    logger.addHandler(new Handler:
      override def publish(record: LogRecord): Unit =
        if record.getMessage == "Discarded stale entry row result" then
          discarded.countDown()
          completed.countDown()
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    val controller = EntryRowsRefreshController(busy, logger, _ => {
      assert(SwingUtilities.isEventDispatchThread)
      failures.incrementAndGet()
    }, () => {
      assert(SwingUtilities.isEventDispatchThread)
      ready.incrementAndGet()
      readyAction()
    }, () => {
      assert(SwingUtilities.isEventDispatchThread)
      completionCount.incrementAndGet()
      completionAction()
      completed.countDown()
    })

  private def completedBuild(controller: EntryRowsRefreshController): Unit =
    val field = controller.getClass.getDeclaredFields.find(_.getName.endsWith("activeWorker")).get
    field.setAccessible(true)
    val worker = field.get(controller).asInstanceOf[Option[SwingWorker[EntryRowsRefreshController.Result, Unit]]].get
    try worker.get(5, TimeUnit.SECONDS)
    catch case _: ExecutionException => ()

  private def onEdt[A](body: => A): A = SwingDispatch.onEdtAndWait(body)
  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Worker checkpoint timed out")

  private def noOpBusyOperation(): MainWindowBusyOperation =
    // Match existing headless controller fixtures; exercise real slot ownership without constructing a JFrame.
    val operation = new MainWindowBusyOperation(null, 0L)
    val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    closed.setAccessible(true)
    closed.setBoolean(operation, true)
    operation
