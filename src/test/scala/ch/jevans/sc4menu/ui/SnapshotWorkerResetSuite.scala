package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.logging.{Handler, Level, LogRecord, Logger}

class SnapshotWorkerResetSuite extends munit.FunSuite:
  private val sequences = Vector(
    SnapshotWorkerResetProfile.FullReload -> Vector("cancel:All", "busy", "prewarm", "manifestCancel", "forget:All", "manifestReset"),
    SnapshotWorkerResetProfile.GeneratedOutputDelta -> Vector("cancel:All", "rowSnapshot", "busy", "prewarm", "forget:All"),
    SnapshotWorkerResetProfile.LocaleResources -> Vector("cancel:EntryAnalysisAndRows", "rowSnapshot", "busy", "prewarm", "forget:EntryAnalysisAndRows")
  )

  sequences.foreach { case (profile, expected) =>
    test(s"$profile retains exact cancellation, cleanup and ownership-release order") {
      val host = RecordingHost()
      SwingDispatch.onEdtAndWait(SnapshotWorkerReset(host).reset(profile))
      assertEquals(host.events, expected)
    }
  }

  test("cancelled row worker loses UI completion after reset releases ownership") {
    val entered = CountDownLatch(1)
    val completed = CountDownLatch(1)
    val base = EntryTableRowsBuilder.BaseRows(Vector.empty, 0, "test")
    val rows = EntryTableRowsBuilder.Result(Vector.empty, Vector.empty, EntryFilterCounts.Empty, 0, "test", 0, 0, base)
    val busy = MainWindowBusySlot(_ => noOpBusyOperation())
    var prewarmCancelled = false
    var ownershipReleased = false
    var callbackObserved = false
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    logger.setLevel(Level.ALL)
    logger.addHandler(new Handler:
      override def publish(record: LogRecord): Unit =
        if record.getMessage == "Discarded stale entry row result" then completed.countDown()
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    val controller = EntryRowsRefreshController(busy, logger, _ => fail("Cancelled build failed"),
      () => (), () => {
        callbackObserved = true
        completed.countDown()
      })
    val host = new RecordingHost():
      override def cancelForeground(scope: SnapshotForegroundResetScope): Unit =
        super.cancelForeground(scope)
        controller.cancelWorker()
      override def cancelPluginPrewarm(): Unit =
        super.cancelPluginPrewarm()
        prewarmCancelled = true
      override def forgetForeground(scope: SnapshotForegroundResetScope): Unit =
        super.forgetForeground(scope)
        controller.forgetWorker()
        ownershipReleased = true
    SwingDispatch.onEdtAndWait {
      controller.start(controller.beginRequest(), _ => {
        entered.countDown()
        CountDownLatch(1).await()
        EntryRowsRefreshController.Result(rows, None, false)
      }, () => true, _ => fail("Cancelled rows published"))
    }
    await(entered)
    SwingDispatch.onEdtAndWait(SnapshotWorkerReset(host).reset(SnapshotWorkerResetProfile.LocaleResources))
    await(completed)
    assertEquals(host.events, sequences.last._2)
    SwingDispatch.onEdtAndWait {
      assert(!callbackObserved && prewarmCancelled && ownershipReleased)
      assert(controller.isIdle && !busy.isActive)
    }
  }

  test("synchronous cancellation callback can observe ownership before later reset phases") {
    var owned = true
    var prewarmCancelled = false
    var callbackObserved = false
    val host = new RecordingHost():
      override def cancelForeground(scope: SnapshotForegroundResetScope): Unit =
        super.cancelForeground(scope)
        // A cancellation host may reenter immediately; reset must not release ownership first.
        assert(owned && !prewarmCancelled)
        callbackObserved = true
      override def cancelPluginPrewarm(): Unit =
        assert(callbackObserved)
        super.cancelPluginPrewarm()
        prewarmCancelled = true
      override def forgetForeground(scope: SnapshotForegroundResetScope): Unit =
        assert(callbackObserved && prewarmCancelled)
        super.forgetForeground(scope)
        owned = false
    SwingDispatch.onEdtAndWait(SnapshotWorkerReset(host).reset(SnapshotWorkerResetProfile.FullReload))
    assert(!owned)
    assertEquals(host.events, sequences.head._2)
  }

  test("off-EDT reset rejects before performing any operation") {
    val host = RecordingHost()
    intercept[IllegalArgumentException](SnapshotWorkerReset(host).reset(SnapshotWorkerResetProfile.FullReload))
    assertEquals(host.events, Vector.empty)
  }

  private class RecordingHost extends SnapshotWorkerResetHost:
    var events = Vector.empty[String]
    override def cancelForeground(scope: SnapshotForegroundResetScope): Unit = events :+= s"cancel:$scope"
    override def cancelRowSnapshotPrewarm(): Unit = events :+= "rowSnapshot"
    override def finishBusy(): Unit = events :+= "busy"
    override def cancelPluginPrewarm(): Unit = events :+= "prewarm"
    override def cancelManifestValidation(): Unit = events :+= "manifestCancel"
    override def forgetForeground(scope: SnapshotForegroundResetScope): Unit = events :+= s"forget:$scope"
    override def resetManifestValidation(): Unit = events :+= "manifestReset"

  private def noOpBusyOperation(): MainWindowBusyOperation =
    val operation = new MainWindowBusyOperation(null, 0L)
    val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
    closed.setAccessible(true)
    closed.setBoolean(operation, true)
    operation

  private def await(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Worker checkpoint timed out")
