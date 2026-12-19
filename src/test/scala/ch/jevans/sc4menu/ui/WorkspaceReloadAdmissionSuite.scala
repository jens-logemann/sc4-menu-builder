package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.managed.{ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}
import java.awt.{Toolkit, SecondaryLoop}
import java.nio.file.{Files, Path}
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.{JLabel, SwingUtilities, SwingWorker}
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*

class WorkspaceReloadAdmissionSuite extends munit.FunSuite:
  private val initialDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add("menu",
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8)))
  private class Fixture(val root: Path) extends WorkspaceReloadAdmission.Host:
    val events = ConcurrentLinkedQueue[String]()
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val transitions = WorkspaceTransitionState()
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    var liveConfig = AppConfig.Default.copy(outputFolder = root.resolve("Output"), pluginsFolder = root.resolve("Plugins"),
      gameDataFolder = None, canonicalTreeSourceFolder = None, buttonOverlaySourceFolder = None)
    var liveSnapshot = Some(minimalSnapshot(liveConfig))
    var liveDraft = Some(initialDraft)
    var replaces = true
    var open = true
    var durable = true
    var hold = false
    var stores = 0
    var dispatched = false
    var failPreparation = false
    var failBusy = false
    var rejectDispatch = false
    var interruptDispatch = false
    var failMaintenance = false
    var throwAfterDispatch = false
    var dispatchLoop: Option[SecondaryLoop] = None
    var queuedWorker: Option[SwingWorker[ch.jevans.sc4menu.managed.ManagedProjectSaveOutcome, Unit]] = None
    var modalHook: () => Unit = () => ()
    var beforeStore: () => Unit = () => ()
    var afterStore: () => Unit = () => ()
    val session = ManagedProjectSession(() =>
      if failPreparation then throw IllegalStateException("preparation failed")
      liveConfig.outputFolder, store = (project, path, authority) =>
      stores += 1
      events.add("store")
      entered.countDown()
      dispatchLoop.foreach(loop => SwingUtilities.invokeLater(() => { loop.exit(); () }))
      if hold then require(release.await(5, TimeUnit.SECONDS))
      beforeStore()
      val result = if durable then ManagedProjectStore.saveIfCurrent(project, path, authority) else Left("controlled failure")
      afterStore()
      result)
    val autosave = ManagedProjectAutosaveController((d, reviews) => session.saveDraft(d, reviews), JLabel(), logger,
      debounceMillis = 60000, prepareSave = Some(d => session.prepareDraftSave(d)))
    val owner = WorkspaceReloadAdmission(transitions, session, autosave, logger, this,
      presentSettingsSave = (_, request, log) => ManagedWorkspaceChangeSave.await(request, log) { start =>
        modalHook()
        val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
        start(() => { loop.exit(); () })
        require(loop.enter())
      },
      execute = Some(worker =>
        queuedWorker = Some(worker)
        worker.addPropertyChangeListener(event =>
          if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then finished.countDown())
        if interruptDispatch then throw InterruptedException("dispatch interrupted")
        if rejectDispatch then throw IllegalStateException("dispatch rejected")
        if throwAfterDispatch then dispatchLoop = Some(Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop())
        worker.execute()
        dispatched = true
        if throwAfterDispatch then
          require(dispatchLoop.get.enter())
          throw IllegalStateException("dispatch reported failure after starting")))
    var isOpenHook: () => Unit = () => ()
    def isOpen = { isOpenHook(); open }
    def snapshot = liveSnapshot
    def config = liveConfig
    def editDraft = liveDraft
    def replacesSession = replaces
    def currentDraft(value: MenuBuilderSnapshot) = liveDraft.get
    def retireGeneratedOutput(): Unit = events.add("retire-generated")
    def beginSave(): MainWindowBusyOperation =
      events.add("save-ui")
      if failBusy then throw IllegalStateException("busy failed")
      val operation = new MainWindowBusyOperation(null, 0L)
      val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      closed.setAccessible(true)
      closed.setBoolean(operation, true)
      operation
    def maintenanceAvailable(): Unit =
      events.add("maintenance")
      if failMaintenance then throw IllegalStateException("maintenance failed")
    var failureText = Option.empty[String]
    def reportFailure(message: String): Unit = { failureText = Some(message); events.add("failure") }
    def clearReplacement(): Unit =
      require(transitions.isFenced && Files.exists(ManagedProjectStore.defaultPath(liveConfig.outputFolder)))
      events.add("clear-replacement")
      replaces = false
    var loadHook: () => Unit = () => ()
    def loadNow(forcePluginScan: Boolean): Unit = { events.add(s"load:$forcePluginScan"); loadHook() }
    def schedule(): Unit = autosave.schedule(initialDraft)
    def cleanup(): Unit =
      release.countDown()
      if dispatched then require(finished.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait(autosave.cancelPending())
      autosave.close()
  private def fixture(run: Fixture => Unit): Unit =
    val root = Files.createTempDirectory("workspace-reload-admission-")
    val f = SwingDispatch.onEdtAndWait(new Fixture(root))
    try run(f)
    finally
      f.cleanup()
      val paths = Files.walk(root)
      try paths.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally paths.close()
  private def await(latch: CountDownLatch): Unit =
    val ended = latch.await(5, TimeUnit.SECONDS)
    assert(ended)

  test("ordinary reload without replacement intent forwards after generated-output retirement") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.replaces = false; f.owner.load(true) }
      assertEquals(f.events.asScala.toVector, Vector("retire-generated", "load:true"))
      assertEquals(f.stores, 0)
    }
  }
  test("closed reload performs no retirement or load") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.open = false; f.owner.load(false) }
      assert(f.events.isEmpty)
    }
  }
  test("settings presenter shares fence with reload and preserves retirement-before-rejection") {
    fixture { f =>
      val result = SwingDispatch.onEdtAndWait {
        f.schedule()
        f.modalHook = () =>
          require(f.transitions.isFenced)
          f.owner.load(true)
          require(!f.events.contains("load:true"))
        f.owner.saveBeforeWorkspaceChange(null)
      }
      assertEquals(result, Right(true))
      assert(f.events.contains("retire-generated"))
      assert(!f.events.contains("save-ui"))
      SwingDispatch.onEdtAndWait { require(!f.transitions.isFenced) }
    }
  }
  test("held reload rejects overlapping settings save") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.hold = true; f.schedule(); f.owner.load(false) }
      await(f.entered)
      val rejected = SwingDispatch.onEdtAndWait(f.owner.saveBeforeWorkspaceChange(null))
      assert(rejected.isLeft)
      f.release.countDown()
      await(f.finished)
      assertEquals(f.stores, 1)
    }
  }
  for mode <- Vector("settings", "reload") do
    test(s"$mode origin mismatch cannot persist old draft to changed root") {
      fixture { f =>
        val result = SwingDispatch.onEdtAndWait {
          f.liveConfig = f.liveConfig.copy(outputFolder = f.root.resolve("Other"))
          if mode == "settings" then f.owner.saveBeforeWorkspaceChange(null)
          else { f.owner.load(false); Left("reload") }
        }
        assert(result.isLeft)
        assertEquals(f.stores, 0)
        assert(!f.dispatched)
        SwingDispatch.onEdtAndWait { require(!f.transitions.isFenced) }
        assert(!Files.exists(ManagedProjectStore.defaultPath(f.liveConfig.outputFolder)))
      }
    }
  test("settings broader origin rule remains distinct from output-and-plugins reload rule") {
    fixture { f =>
      val rejected = SwingDispatch.onEdtAndWait {
        f.liveConfig = f.liveConfig.copy(gameDataFolder = Some(f.root.resolve("Core")))
        f.owner.saveBeforeWorkspaceChange(null)
      }
      assert(rejected.isLeft)
      SwingDispatch.onEdtAndWait { f.schedule(); f.owner.load(true) }
      await(f.finished)
      assert(f.events.contains("load:true"))
    }
  }
  test("successful physical save clears replacement then reloads before fence release") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.schedule(); f.owner.load(true) }
      await(f.finished)
      val events = f.events.asScala.toVector
      assert(events.indexOf("store") < events.indexOf("clear-replacement"))
      assert(events.indexOf("clear-replacement") < events.indexOf("load:true"))
      assert(!f.replaces)
      SwingDispatch.onEdtAndWait { require(!f.transitions.isFenced) }
    }
  }
  test("failed save preserves replacement and pending draft without reload") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.durable = false; f.schedule(); f.owner.load(false) }
      await(f.finished)
      assert(f.replaces && f.events.contains("maintenance") && f.events.contains("failure"))
      assert(!f.events.asScala.exists(_.startsWith("load:")))
      val field = f.autosave.getClass.getDeclaredFields.find(_.getName.endsWith("pendingDraft")).get
      field.setAccessible(true)
      val pending = SwingDispatch.onEdtAndWait(field.get(f.autosave).asInstanceOf[Option[MenuEditDraft]])
      assertEquals(pending, Some(initialDraft))
    }
  }
  test("a reload save that reached the disk but could not be applied is not reported as failed") {
    fixture { f =>
      val error = IllegalStateException("publication failed")
      f.afterStore = () => f.isOpenHook = () => { f.isOpenHook = () => (); throw error }
      SwingDispatch.onEdtAndWait(f.owner.load(forcePluginScan = false))
      await(f.finished)
      SwingDispatch.onEdtAndWait(())
      assertEquals(f.failureText, Some(ManagedSaveFollowUpFailure.message(error)))
    }
  }
  test("a reload that fails to start after its save reports the saved draft") {
    fixture { f =>
      val error = IllegalStateException("load failed")
      f.loadHook = () => { f.events.clear(); throw error }
      SwingDispatch.onEdtAndWait(f.owner.load(forcePluginScan = false))
      await(f.finished)
      SwingDispatch.onEdtAndWait { require(!f.transitions.isFenced) }
      assertEquals(f.failureText, Some(ManagedSaveFollowUpFailure.message(error)))
      assertEquals(f.events.asScala.toVector, Vector("maintenance", "failure"))
    }
  }
  test("close after durable store prevents replacement clearing and reload") {
    fixture { f =>
      f.afterStore = () => SwingDispatch.onEdtAndWait { f.open = false }
      SwingDispatch.onEdtAndWait { f.schedule(); f.owner.load(false) }
      await(f.finished)
      assert(Files.exists(ManagedProjectStore.defaultPath(f.liveConfig.outputFolder)))
      assert(f.replaces && !f.events.contains("clear-replacement"))
      assert(!f.events.asScala.exists(_.startsWith("load:")))
    }
  }
  test("reporting observer turnover prevents reload after durable save") {
    fixture { f =>
      f.logger.addHandler(new Handler:
        def publish(record: LogRecord): Unit = if record.getMessage.startsWith("Saved managed project state") then f.open = false
        def flush(): Unit = ()
        def close(): Unit = ())
      SwingDispatch.onEdtAndWait { f.schedule(); f.owner.load(false) }
      await(f.finished)
      assert(f.replaces && !f.events.contains("clear-replacement"))
      assert(!f.events.asScala.exists(_.startsWith("load:")))
    }
  }
  test("obsolete physical completion leaves newer fence owned") {
    fixture { f =>
      SwingDispatch.onEdtAndWait { f.hold = true; f.schedule(); f.owner.load(false) }
      await(f.entered)
      val replacement = SwingDispatch.onEdtAndWait {
        val field = classOf[WorkspaceTransitionState].getDeclaredFields.find(_.getName.endsWith("activeFence")).get
        field.setAccessible(true)
        val old = field.get(f.transitions).asInstanceOf[Option[f.transitions.Fence]].get
        f.transitions.release(old)
        f.transitions.acquireFence()
      }
      f.release.countDown()
      await(f.finished)
      SwingDispatch.onEdtAndWait {
        require(f.transitions.owns(replacement))
        f.transitions.release(replacement)
      }
      assert(!f.events.contains("clear-replacement"))
    }
  }
  for phase <- Vector("preparation", "busy", "dispatch") do
    test(s"$phase failure releases queued reload admission and retains original intent") {
      fixture { f =>
        val failure = SwingDispatch.onEdtAndWait {
          f.schedule()
          f.failPreparation = phase == "preparation"
          f.failBusy = phase == "busy"
          f.rejectDispatch = phase == "dispatch"
          try { f.owner.load(false); None }
          catch case error: IllegalStateException => Some(error)
        }
        assert(failure.nonEmpty)
        val fenced = SwingDispatch.onEdtAndWait(f.transitions.isFenced)
        assert(!fenced, s"$phase left the workspace fenced")
        assert(f.replaces)
        assertEquals(f.stores, 0)
        assert(!f.events.asScala.exists(_.startsWith("load:")))
      }
    }
  test("rejected queued worker cannot later persist or release replacement transition") {
    fixture { f =>
      val replacement = SwingDispatch.onEdtAndWait {
        f.schedule()
        f.rejectDispatch = true
        try f.owner.load(false)
        catch case _: IllegalStateException => ()
        val newer = f.transitions.acquireFence()
        f.events.clear()
        f.queuedWorker.get.execute()
        f.dispatched = true
        newer
      }
      await(f.finished)
      assertEquals(f.stores, 0)
      assert(f.replaces)
      assert(!f.events.contains("maintenance"))
      SwingDispatch.onEdtAndWait {
        require(f.transitions.owns(replacement))
        f.transitions.release(replacement)
      }
    }
  }
  test("dispatch that starts physical work before throwing retains admission until physical exit") {
    fixture { f =>
      val failure = SwingDispatch.onEdtAndWait {
        f.schedule()
        f.hold = true
        f.throwAfterDispatch = true
        try { f.owner.load(false); None }
        catch case error: IllegalStateException => Some(error)
      }
      assert(failure.nonEmpty)
      val stillFenced = SwingDispatch.onEdtAndWait(f.transitions.isFenced)
      assert(stillFenced)
      assertEquals(f.finished.getCount, 1L)
      f.release.countDown()
      await(f.finished)
      val fenced = SwingDispatch.onEdtAndWait(f.transitions.isFenced)
      assert(!fenced)
      assert(f.replaces)
      assert(!f.events.asScala.exists(_.startsWith("load:")))
    }
  }
  test("interrupted dispatch releases queued ownership and preserves interruption") {
    fixture { f =>
      val observed = SwingDispatch.onEdtAndWait {
        f.schedule()
        f.interruptDispatch = true
        try
          f.owner.load(false)
          false
        catch case _: InterruptedException => Thread.currentThread().isInterrupted
        finally Thread.interrupted()
      }
      assert(observed)
      val fenced = SwingDispatch.onEdtAndWait(f.transitions.isFenced)
      assert(!fenced)
      assertEquals(f.stores, 0)
    }
  }
  test("cleanup failure releases admission and is suppressed on original preparation exception") {
    fixture { f =>
      val failure = SwingDispatch.onEdtAndWait {
        f.schedule()
        f.failPreparation = true
        f.failMaintenance = true
        try { f.owner.load(false); None }
        catch case error: IllegalStateException => Some(error)
      }
      assertEquals(failure.get.getMessage, "preparation failed")
      assertEquals(failure.get.getSuppressed.toVector.map(_.getMessage), Vector("maintenance failed"))
      val fenced = SwingDispatch.onEdtAndWait(f.transitions.isFenced)
      assert(!fenced)
    }
  }
  private def minimalSnapshot(config: AppConfig): MenuBuilderSnapshot =
    val scan = PluginScanResult(Vector.empty, Vector.empty)
    val dbpf = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(dbpf, TgiIndex.Empty, Vector.empty, dbpf, TgiIndex.Empty,
      Vector.empty, FloraCycleIndex.Empty, ch.jevans.sc4menu.cache.PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      ch.jevans.sc4menu.cache.PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0), Vector.empty, Duration.Zero)
    MenuBuilderSnapshot(config, scan, scan, dbpf, CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty), scan,
      PluginMenuMetadataSource.eager(metadata), dbpf, TgiIndex.Empty, Vector.empty,
      ButtonResourceResolution(Vector.empty, Vector.empty), ButtonIconResolution(Vector.empty, Vector.empty),
      MenuAssignmentIndex.Empty, None, MenuTopology.fromFacts(Vector.empty), Duration.Zero)
