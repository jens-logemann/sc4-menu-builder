package ch.jevans.sc4menu.ui

import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, TimeUnit}
import java.util.logging.{Handler, Level, LogRecord, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class TreeFilterSummaryControllerSuite extends munit.FunSuite:
  test("forgotten completed result cannot publish old summary or run old completion effects") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.start(_ => "old")
      completedBuild(f.controller)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
    }
    await(f.observed)
    assert(f.published.isEmpty)
    assert(f.events.isEmpty)
  }

  test("close discards completed summary and completion effects") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.start(_ => "completed before close")
      completedBuild(f.controller)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }
    await(f.observed)
    assert(f.published.isEmpty)
    assert(f.events.isEmpty)
  }

  test("close discards completed mismatch without retry") {
    val f = Fixture()
    var retries = 0
    f.retryAction = () => { retries += 1 }
    SwingDispatch.onEdtAndWait {
      f.controller.start(f.busy.begin("summary"), _ => "old", _ => TreeFilterSummaryApplyResult.RetryLatestSummary("changed"))
      completedBuild(f.controller)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
    }
    await(f.observed)
    assertEquals(retries, 0)
    assert(f.events.isEmpty)
  }

  test("close discards running worker cancellation completion") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    f.startOnEdt(_ => {
      entered.countDown()
      CountDownLatch(1).await()
      "summary"
    })
    await(entered)
    SwingDispatch.onEdtAndWait {
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.busy.cancel()
      assert(f.events.isEmpty, "Close must not run worker completion effects")
    }
    await(f.observed)
    assert(f.events.isEmpty)
  }

  test("old completion retains replacement worker and its busy ownership") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    SwingDispatch.onEdtAndWait {
      f.start(_ => "old")
      completedBuild(f.controller)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
      f.start(_ => {
        entered.countDown()
        CountDownLatch(1).await()
        "new"
      })
    }
    await(entered)
    await(f.observed)
    try
      assert(f.published.isEmpty)
      SwingDispatch.onEdtAndWait {
        assert(f.controller.hasWorker)
        assert(f.busy.isActive)
      }
    finally SwingDispatch.onEdtAndWait {
      f.controller.cancelWorker()
      f.controller.forgetWorker()
    }
  }

  test("queued progress after cancellation and forget cannot change tree status") {
    val f = Fixture()
    val produced = CountDownLatch(1)
    SwingDispatch.onEdtAndWait {
      f.start(progress => {
        progress("old progress")
        produced.countDown()
        CountDownLatch(1).await()
        "old"
      })
      val ready = produced.await(5, TimeUnit.SECONDS)
      require(ready)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
    }
    await(f.progressObserved)
    assert(f.progress.isEmpty)
  }

  test("build stays background and exact result publishes on EDT before cleanup") {
    val f = Fixture()
    f.startOnEdt(_ => {
      require(!SwingUtilities.isEventDispatchThread)
      "summary"
    })
    await(f.observed)
    assertEquals(f.published.asScala.toVector, Vector("summary"))
    assertEquals(f.events.asScala.toVector, Vector("publish", "complete"))
    SwingDispatch.onEdtAndWait {
      assert(!f.controller.hasWorker)
      assert(!f.busy.isActive)
    }
  }

  test("progress delivers latest accumulated chunk on EDT before completion") {
    val f = Fixture()
    val produced = CountDownLatch(1)
    SwingDispatch.onEdtAndWait {
      f.start(progress => {
        progress("first")
        progress("latest")
        produced.countDown()
        "summary"
      })
      val ready = produced.await(5, TimeUnit.SECONDS)
      require(ready)
    }
    await(f.observed)
    assertEquals(f.progress.asScala.toVector, Vector("latest"))
  }

  test("current cancellation releases worker/busy and calls completion without publication") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    f.startOnEdt(_ => {
      entered.countDown()
      CountDownLatch(1).await()
      "summary"
    })
    await(entered)
    SwingDispatch.onEdtAndWait(f.controller.cancelWorker())
    await(f.observed)
    assert(f.published.isEmpty)
    assertEquals(f.events.asScala.toVector, Vector("complete"))
    SwingDispatch.onEdtAndWait(assert(!f.controller.hasWorker && !f.busy.isActive))
  }

  test("current failure invokes unavailable then cleanup and completion") {
    val f = Fixture()
    f.startOnEdt(_ => throw IllegalStateException("synthetic failure"))
    await(f.observed)
    assertEquals(f.events.asScala.toVector, Vector("failure", "complete"))
    SwingDispatch.onEdtAndWait(assert(!f.controller.hasWorker && !f.busy.isActive))
  }

  test("publication failure invokes failure and completes current ownership") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.controller.start(f.busy.begin("summary"), _ => "summary", _ => throw IllegalStateException("publication"))
    }
    await(f.observed)
    assertEquals(f.events.asScala.toVector, Vector("failure", "complete"))
  }

  test("publication admitting replacement cannot clear its worker or busy operation") {
    val f = Fixture()
    val published = CountDownLatch(1)
    SwingDispatch.onEdtAndWait {
      f.controller.start(f.busy.begin("old"), _ => "summary", _ => {
        f.controller.forgetWorker()
        f.start(_ => {
          CountDownLatch(1).await()
          "new"
        })
        published.countDown()
        TreeFilterSummaryApplyResult.RetryLatestSummary("old changed")
      })
    }
    await(published)
    SwingDispatch.onEdtAndWait {
      assert(f.controller.hasWorker && f.busy.isActive)
      assert(f.events.isEmpty)
      f.controller.cancelWorker()
      f.controller.forgetWorker()
    }
    await(f.observed)
  }

  test("admission is nonempty until done and lifecycle rejects off-EDT access") {
    val f = Fixture()
    assert(!f.controller.hasWorker)
    intercept[IllegalArgumentException](f.controller.cancelWorker())
    intercept[IllegalArgumentException](f.controller.forgetWorker())
    val operation = noOpBusyOperation()
    intercept[IllegalArgumentException](f.controller.start(operation, _ => fail("Off EDT build"), _ => TreeFilterSummaryApplyResult.Applied(None)))
    SwingDispatch.onEdtAndWait {
      f.start(_ => "summary")
      completedBuild(f.controller)
      assert(f.controller.hasWorker)
      intercept[IllegalArgumentException](f.controller.start(noOpBusyOperation(), _ => fail("Duplicate build"), _ => TreeFilterSummaryApplyResult.Applied(None)))
    }
    await(f.observed)
  }

  test("background prewarm admission reads worker ownership without requiring EDT") {
    val f = Fixture()
    f.startOnEdt(_ => {
      require(!SwingUtilities.isEventDispatchThread)
      require(f.controller.hasWorker, "Background cancellation checkpoint must observe admitted worker")
      "summary"
    })
    await(f.observed)
    assertEquals(f.published.asScala.toVector, Vector("summary"))
    assert(!f.controller.hasWorker)
    val field = f.controller.getClass.getDeclaredFields.find(_.getName.endsWith("activeWorker")).get
    assert(java.lang.reflect.Modifier.isVolatile(field.getModifiers))
  }

  test("draft mismatch retries fresh summary without another user event") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    val continueBuild = CountDownLatch(1)
    val freshPublished = CountDownLatch(1)
    var draft = "old"
    var builds = 0
    def ensureSummary(): Unit =
      if !f.controller.hasWorker then
        val captured = draft
        builds += 1
        f.controller.start(f.busy.begin("summary"), _ => {
          if captured == "old" then
            entered.countDown()
            continueBuild.await()
          captured
        }, result => {
          if result != draft then
            TreeFilterSummaryApplyResult.RetryLatestSummary("changed")
          else
            f.published.add(result)
            freshPublished.countDown()
            TreeFilterSummaryApplyResult.Applied(Some("ready"))
        })
    f.retryAction = () => {
      require(!f.controller.hasWorker && !f.busy.isActive)
      f.events.add("retry")
      ensureSummary()
    }
    SwingDispatch.onEdtAndWait(ensureSummary())
    await(entered)
    SwingDispatch.onEdtAndWait { draft = "new" }
    continueBuild.countDown()
    await(f.observed)
    await(freshPublished)
    assertEquals(f.published.asScala.toVector, Vector("new"))
    assertEquals(f.events.asScala.head, "retry")
    SwingDispatch.onEdtAndWait(assertEquals(builds, 2, "Mismatch must admit the fresh request without another event"))
  }

  test("retry can use cached latest summary without admitting another worker") {
    val f = Fixture()
    var retries = 0
    f.retryAction = () => {
      require(!f.controller.hasWorker && !f.busy.isActive)
      retries += 1
      f.published.add("cached latest")
    }
    SwingDispatch.onEdtAndWait {
      f.controller.start(f.busy.begin("summary"), _ => "old", _ => TreeFilterSummaryApplyResult.RetryLatestSummary("changed"))
    }
    await(f.observed)
    assertEquals(retries, 1)
    assertEquals(f.published.asScala.toVector, Vector("cached latest"))
    assert(!f.controller.hasWorker)
  }

  test("retry failure before admission reports failure and still completes") {
    val f = Fixture()
    f.retryAction = () => throw IllegalStateException("retry before admission")
    SwingDispatch.onEdtAndWait {
      f.controller.start(f.busy.begin("summary"), _ => "old", _ => TreeFilterSummaryApplyResult.RetryLatestSummary("changed"))
    }
    await(f.observed)
    assertEquals(f.events.asScala.toVector, Vector("failure", "complete"))
    SwingDispatch.onEdtAndWait(assert(!f.controller.hasWorker && !f.busy.isActive))
  }

  test("retry failure after admission preserves replacement worker and busy lifetime") {
    val f = Fixture()
    f.retryAction = () => {
      f.start(_ => {
        CountDownLatch(1).await()
        "latest"
      })
      throw IllegalStateException("retry after admission")
    }
    SwingDispatch.onEdtAndWait {
      f.controller.start(f.busy.begin("summary"), _ => "old", _ => TreeFilterSummaryApplyResult.RetryLatestSummary("changed"))
    }
    await(f.observed)
    SwingDispatch.onEdtAndWait {
      assert(f.controller.hasWorker && f.busy.isActive)
      assertEquals(f.events.asScala.toVector, Vector("complete"))
      f.controller.cancelWorker()
      f.controller.forgetWorker()
    }
  }

  private class Fixture:
    val observed = CountDownLatch(1)
    val progressObserved = CountDownLatch(1)
    var retryAction: () => Unit = () => fail("Unexpected retry")
    val published = CopyOnWriteArrayList[String]()
    val progress = CopyOnWriteArrayList[String]()
    val events = CopyOnWriteArrayList[String]()
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    logger.setLevel(Level.ALL)
    logger.addHandler(new Handler:
      override def publish(record: LogRecord): Unit =
        if record.getMessage == "Discarded stale tree filter summary result" then observed.countDown()
        if record.getMessage == "Discarded stale tree filter summary progress" then progressObserved.countDown()
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    val busy = MainWindowBusySlot(_ => noOpBusyOperation())
    val controller = TreeFilterSummaryController[String](busy, logger, message => {
      require(SwingUtilities.isEventDispatchThread)
      progress.add(message)
      progressObserved.countDown()
    }, () => events.add("failure"), () => retryAction(), () => {
      require(SwingUtilities.isEventDispatchThread)
      events.add("complete")
      observed.countDown()
    })
    def start(build: (String => Unit) => String): Unit =
      val operation = busy.begin("summary")
      controller.start(operation, build, result => {
        require(SwingUtilities.isEventDispatchThread)
        published.add(result)
        events.add("publish")
        TreeFilterSummaryApplyResult.Applied(Some("ready"))
      })
    def startOnEdt(build: (String => Unit) => String): Unit = SwingDispatch.onEdtAndWait(start(build))

  private def completedBuild(controller: TreeFilterSummaryController[String]): Unit =
    // Observe build completion while holding EDT, without allowing done to dispatch.
    val field = controller.getClass.getDeclaredFields.find(_.getName.endsWith("activeWorker")).get
    field.setAccessible(true)
    val worker = field.get(controller).asInstanceOf[Option[SwingWorker[String, String]]].get
    worker.get(5, TimeUnit.SECONDS)

  private def noOpBusyOperation(): MainWindowBusyOperation =
    val operation = new MainWindowBusyOperation(null, 0L)
    val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    closed.setAccessible(true)
    closed.setBoolean(operation, true)
    operation

  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Worker checkpoint timed out")
