package ch.jevans.sc4menu.ui

import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}

class WorkspaceSnapshotPublicationSuite extends munit.FunSuite:
  private class Fixture extends WorkspaceSnapshotPublication.Host[String], WorkspaceSnapshotPublication.View:
    val transitions = WorkspaceTransitionState()
    val rebuild = CacheRebuildRefreshState()
    val owner = WorkspaceSnapshotPublication[String](transitions, rebuild, this)
    var events = Vector.empty[String]
    var open = true
    var afterRender: () => Unit = () => ()
    var failAt: Option[String] = None
    def phase(name: String): Unit =
      require(SwingUtilities.isEventDispatchThread)
      events :+= name
      if failAt.contains(name) then throw IllegalStateException(s"failed $name")
    def isOpen = open
    def installSnapshot(loaded: String): Unit = { require(loaded == "loaded"); phase("snapshot") }
    def installManagedProject(loaded: String): Unit = { require(events.last == "snapshot"); phase("project") }
    def installDisplayStores(loaded: String): Unit = { require(events.last == "project"); phase("stores") }
    def reportLoaded(loaded: String): Unit = { require(events.last == "stores"); phase("report") }
    var failWithdraw = false
    def withdrawWorkspace(): Unit =
      phase("withdraw")
      transitions.advanceGeneration() // As in the main window, so settlement must not depend on it.
      if failWithdraw then throw IllegalArgumentException("withdraw failed")
    def renderLoaded(loaded: String, generation: Long): Unit =
      require(generation == 0L && events.last == "report")
      phase("render")
      afterRender()
    def loadedStatus(loaded: String): String = { phase("status"); "ready" }
    def afterLoaded(loaded: String, message: String): Unit =
      require(loaded == "loaded" && message == "ready")
      phase("preview")
    def updateProgress(message: String): Unit = phase(s"progress:$message")
    def finishBusy(message: Option[String]): Unit = phase(s"finish:${message.getOrElse("none")}")
    def maintenanceAvailable(): Unit = phase("maintenance")
    def refreshRebuildBanner(): Unit = { require(!rebuild.isRequired); phase("banner") }
    def prepared: SnapshotLoadHost[String] = owner.prepare(0L, rebuild.reloadToken, this)

  private def fixture(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait(run(new Fixture))
  private val published = Vector("snapshot", "project", "stores", "report", "render", "banner", "status")

  test("accepted snapshot project and stores precede reporting rendering rebuild and live status") {
    fixture { f =>
      f.rebuild.rebuilt()
      val host = f.prepared
      require(host.publishLoaded("loaded") == "ready")
      require(f.events == published && !f.rebuild.isRequired)
    }
  }
  for turnover <- Vector("generation", "close") do
    test(s"render $turnover skips rebuild acknowledgement but retains original status order") {
      fixture { f =>
        f.rebuild.rebuilt()
        f.afterRender = () => if turnover == "close" then f.open = false else { f.transitions.advanceGeneration(); () }
        f.prepared.publishLoaded("loaded")
        require(f.rebuild.isRequired && !f.events.contains("banner"))
        require(f.events == published.filterNot(_ == "banner"))
      }
    }
  test("older accepted reload cannot acknowledge a newer cache rebuild") {
    fixture { f =>
      f.rebuild.rebuilt()
      val host = f.prepared
      f.rebuild.rebuilt()
      // Banner still refreshes to show the newer required state.
      val view = new WorkspaceSnapshotPublication.View:
        def updateProgress(message: String): Unit = ()
        def finishBusy(message: Option[String]): Unit = ()
        def maintenanceAvailable(): Unit = ()
        def refreshRebuildBanner(): Unit = f.phase("newer-banner")
      f.owner.prepare(0L, f.rebuild.reloadToken - 1L, view).publishLoaded("loaded")
      require(f.rebuild.isRequired && f.events.contains("newer-banner"))
      require(host.isCurrent)
    }
  }
  for current <- Vector(false, true) do
    test(s"captured busy completion precedes current-only maintenance (current=$current)") {
      fixture { f =>
        f.prepared.finish(current, Some("ready"))
        require(f.events == (if current then Vector("finish:ready", "maintenance") else Vector("finish:ready")))
      }
    }
  test("progress and post-load forward unchanged messages") {
    fixture { f =>
      val host = f.prepared
      host.updateProgress("building")
      host.afterLoaded("loaded", "ready")
      require(f.events == Vector("progress:building", "preview"))
    }
  }
  private val beforeDraft = Vector("snapshot", "project", "stores", "report")
  for failed <- beforeDraft do
    test(s"a load that fails at $failed withdraws the workspace and skips every later step") {
      fixture { f =>
        f.rebuild.rebuilt()
        f.failAt = Some(failed)
        val failure = try { f.prepared.publishLoaded("loaded"); "" } catch case error: IllegalStateException => error.getMessage
        assertEquals(failure, s"failed $failed")
        assertEquals(f.events, beforeDraft.take(beforeDraft.indexOf(failed) + 1) :+ "withdraw")
        assert(f.rebuild.isRequired)
      }
    }
  test("a failed withdrawal does not hide why the load failed") {
    fixture { f =>
      f.failAt = Some("stores")
      f.failWithdraw = true
      val failure = try { f.prepared.publishLoaded("loaded"); None } catch case error: IllegalStateException => Some(error)
      assertEquals(failure.map(_.getSuppressed.toVector.map(_.getMessage)), Some(Vector("withdraw failed")))
    }
  }
  test("a rendering failure keeps the workspace because its draft owner already decided") {
    fixture { f =>
      f.failAt = Some("render")
      val failure = try { f.prepared.publishLoaded("loaded"); false } catch case _: IllegalStateException => true
      assert(failure)
      assertEquals(f.events, beforeDraft :+ "render")
    }
  }
  test("the worker reports a partly failed load and never opens its preview") {
    val f = SwingDispatch.onEdtAndWait(new Fixture)
    val done = CountDownLatch(1)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val worker = SnapshotLoadWorker[String](logger, Some(value =>
      value.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      value.execute()))
    f.failAt = Some("project")
    SwingDispatch.onEdtAndWait { worker.load(_ => "loaded", f.prepared); () }
    assert(done.await(5, TimeUnit.SECONDS))
    SwingDispatch.onEdtAndWait(())
    assertEquals(f.events.take(3), Vector("snapshot", "project", "withdraw"))
    assert(f.events(3).startsWith("finish:") && f.events(3).contains("failed project"))
    assertEquals(f.events.drop(4), Vector("maintenance"))
  }
  test("publication preparation rejects background calls before any UI effects") {
    val f = SwingDispatch.onEdtAndWait(new Fixture)
    intercept[IllegalArgumentException](f.prepared)
    assertEquals(f.events, Vector.empty)
  }
  for stale <- Vector(false, true) do
    test(s"actual worker preserves publication finish and preview admission (stale=$stale)") {
      val f = SwingDispatch.onEdtAndWait(new Fixture)
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val done = CountDownLatch(1)
      val worker = SnapshotLoadWorker[String](Logger.getAnonymousLogger, Some(value =>
        value.addPropertyChangeListener(event =>
          if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
        value.execute()))
      try
        SwingDispatch.onEdtAndWait {
          f.rebuild.rebuilt()
          require(worker.load(_ =>
            require(!SwingUtilities.isEventDispatchThread)
            entered.countDown()
            require(release.await(5, TimeUnit.SECONDS))
            "loaded", f.prepared))
        }
        val started = entered.await(5, TimeUnit.SECONDS)
        assert(started)
        if stale then SwingDispatch.onEdtAndWait { f.transitions.advanceGeneration(); () }
        release.countDown()
        val finished = done.await(5, TimeUnit.SECONDS)
        assert(finished)
        assertEquals(f.events, if stale then Vector("finish:none") else published ++ Vector("finish:ready", "maintenance", "preview"))
        assertEquals(f.rebuild.isRequired, stale)
      finally release.countDown()
    }
