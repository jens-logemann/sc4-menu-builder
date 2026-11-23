package ch.jevans.sc4menu.ui

import java.util.concurrent.{CopyOnWriteArrayList, CountDownLatch, TimeUnit}
import java.util.logging.{Handler, Level, LogRecord, Logger}
import javax.swing.SwingUtilities
import scala.jdk.CollectionConverters.*

class EntryBatchMoveProjectionControllerSuite extends munit.FunSuite:
  test("invalidated completed worker cannot repopulate cache or finish newer status") {
    val f = Fixture()
    SwingDispatch.onEdtAndWait {
      f.start(() => Vector.empty)
      awaitDoneOnEdt(f.controller)
      f.controller.cancel()
      f.published.clear()
      f.status = "loading"
    }
    await(f.observed)
    assert(f.published.isEmpty, "Invalidation must reject the queued completed result")
    assertEquals(f.status, "loading")
  }

  test("old completion cannot publish or finish replacement preparing status") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    SwingDispatch.onEdtAndWait {
      f.start(() => Vector.empty)
      awaitDoneOnEdt(f.controller)
      f.start(() => {
        entered.countDown()
        CountDownLatch(1).await()
        Vector.empty
      })
    }
    await(entered)
    await(f.observed)
    try
      assert(f.published.isEmpty, "Superseded projection must not replace cache state")
      assertEquals(f.status, "preparing")
      SwingDispatch.onEdtAndWait(assert(f.controller.isRunning))
    finally SwingDispatch.onEdtAndWait(f.controller.cancel())
  }

  test("cancelled old callback cannot overwrite loading status after invalidation") {
    val f = Fixture()
    val entered = CountDownLatch(1)
    f.startOnEdt(() => {
      entered.countDown()
      CountDownLatch(1).await()
      Vector.empty
    })
    await(entered)
    SwingDispatch.onEdtAndWait {
      f.controller.cancel()
      f.status = "loading"
    }
    await(f.observed)
    assertEquals(f.status, "loading")
    assert(f.published.isEmpty)
  }

  test("build is background and publication/finish are EDT with release before finish") {
    val f = Fixture()
    f.startOnEdt(() => {
      require(!SwingUtilities.isEventDispatchThread)
      Vector.empty
    })
    await(f.observed)
    assertEquals(f.published.size(), 1)
    assertEquals(f.events.asScala.toVector, Vector("start", "publish", "finish"))
    assertEquals(f.runningAtFinish.asScala.toVector, Vector(false))
  }

  test("current build failure logs original cause and finishes unavailable") {
    val f = Fixture()
    val error = IllegalStateException("synthetic failure")
    f.startOnEdt(() => throw error)
    await(f.observed)
    assert(f.published.isEmpty)
    assert(f.warnings.asScala.exists(_.getThrown eq error))
    assertEquals(f.runningAtFinish.asScala.toVector, Vector(false))
  }

  test("publication failure still releases ownership and finishes unavailable") {
    val f = Fixture()
    val error = IllegalStateException("synthetic publication failure")
    SwingDispatch.onEdtAndWait(f.controller.start(() => Vector.empty, () => (), _ => throw error, message => f.finish(message)))
    await(f.observed)
    assert(f.warnings.asScala.exists(_.getThrown eq error))
    assertEquals(f.runningAtFinish.asScala.toVector, Vector(false))
  }

  test("publication that admits replacement cannot finish the replacement status") {
    val f = Fixture()
    val published = CountDownLatch(1)
    var oldFinished = false
    SwingDispatch.onEdtAndWait(f.controller.start(() => Vector.empty, () => (), _ => {
      f.start(() => {
        CountDownLatch(1).await()
        Vector.empty
      })
      published.countDown()
    }, _ => oldFinished = true))
    await(published)
    SwingDispatch.onEdtAndWait {
      assert(!oldFinished)
      assertEquals(f.status, "preparing")
      assert(f.controller.isRunning)
      f.controller.cancel()
    }
    await(f.observed)
  }

  test("running duplicate and off-EDT lifecycle are rejected before callbacks") {
    val f = Fixture()
    intercept[IllegalArgumentException](f.controller.isRunning)
    intercept[IllegalArgumentException](f.controller.cancel())
    intercept[IllegalArgumentException](f.start(() => fail("Off EDT build")))
    val entered = CountDownLatch(1)
    f.startOnEdt(() => {
      entered.countDown()
      CountDownLatch(1).await()
      Vector.empty
    })
    await(entered)
    SwingDispatch.onEdtAndWait {
      intercept[IllegalArgumentException](f.start(() => fail("Duplicate build")))
      assertEquals(f.events.asScala.toVector, Vector("start"))
      f.controller.cancel()
    }
    await(f.observed)
  }

  private class Fixture:
    val observed = CountDownLatch(1)
    val events = CopyOnWriteArrayList[String]()
    val published = CopyOnWriteArrayList[Vector[EntryBatchMoveCandidate]]()
    val warnings = CopyOnWriteArrayList[LogRecord]()
    val runningAtFinish = CopyOnWriteArrayList[Boolean]()
    var status = "idle"
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    logger.setLevel(Level.ALL)
    logger.addHandler(new Handler:
      override def publish(record: LogRecord): Unit =
        if record.getLevel.intValue() >= Level.WARNING.intValue() then warnings.add(record)
        if record.getMessage == "Discarded stale batch-move source projection result" then observed.countDown()
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    val controller = EntryBatchMoveProjectionController(logger)
    def start(build: () => Vector[EntryBatchMoveCandidate]): Unit =
      controller.start(build, () => {
        require(SwingUtilities.isEventDispatchThread)
        events.add("start")
        status = "preparing"
      }, candidates => {
        require(SwingUtilities.isEventDispatchThread)
        published.add(candidates)
        events.add("publish")
      }, finish)
    def startOnEdt(build: () => Vector[EntryBatchMoveCandidate]): Unit = SwingDispatch.onEdtAndWait(start(build))
    def finish(message: String): Unit =
      require(SwingUtilities.isEventDispatchThread)
      runningAtFinish.add(controller.isRunning)
      status = message
      events.add("finish")
      observed.countDown()

  private def awaitDoneOnEdt(controller: EntryBatchMoveProjectionController): Unit =
    val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
    while controller.isRunning && System.nanoTime() < deadline do Thread.onSpinWait()
    assert(!controller.isRunning, "Build did not complete while EDT callback was held")

  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Worker checkpoint timed out")
