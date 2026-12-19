package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.managed.{
  ManagedChangeRemovalResult,
  ManagedMenuProject,
  ManagedProjectLoad,
  ManagedProjectSession,
  ManagedProjectStore
}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonResourceResolution,
  CoreMenuIconResolution,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuTopology
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.ui.{DisplayResourceEditController, PulsingLabel}
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.{Files, Path}
import java.time.{Clock, Instant, ZoneOffset}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.Logger
import javax.swing.JFrame
import scala.concurrent.duration.Duration

class DisplayResourceEditControllerSuite extends munit.FunSuite:
  test("resource editor clear executes shared managed-removal callback with undo snapshot") {
    val root = Files.createTempDirectory("sc4-menu-display-clear")
    val timestamp = Instant.parse("2026-06-10T07:00:00Z")
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, targetTgi, Some("Small Fire Station"))
    val binding = DisplayResourceBinding(targetTgi)
    val edit = DisplayResourceEdit.Text(DisplayTextField.Name, "Small Fire Station Deluxe")
    val statusLabel = PulsingLabel("Ready")
    try
      val project =
        ManagedMenuProject.empty("project").withDisplayResourceEdit(
          target,
          binding,
          Vector(edit),
          sessionId = "session-current",
          timestamp = timestamp
        )
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val snapshot = snapshotFor(root)
      val resultRef = AtomicReference[ManagedChangeRemovalResult]()
      val messageRef = AtomicReference[String]()
      val latch = CountDownLatch(1)
      val controller = DisplayResourceEditController(
        owner = null.asInstanceOf[JFrame],
        managedProjects = session,
        currentSnapshot = () => Some(snapshot),
        currentDraft = _ => MenuEditDraft(MenuAssignmentIndex.Empty),
        draftReplacesManagedSession = () => false,
        cancelPendingAutosave = () => (),
        statusLabel = statusLabel,
        logger = Logger.getLogger("DisplayResourceEditControllerSuite")
      )

      controller.clear(
        target = target,
        successMessage = "Entry display edit cleared",
        emptyMessage = "No managed display edit",
        onCleared = (_, result, message) =>
          resultRef.set(result)
          messageRef.set(message)
          latch.countDown()
      )

      assert(latch.await(5, TimeUnit.SECONDS), "display resource clear callback was not invoked")
      val result = resultRef.get()
      assertEquals(messageRef.get(), "Entry display edit cleared")
      assertEquals(result.affectedChanges, 1)
      assertEquals(result.project.changes, Vector.empty)
      assert(result.previousProject.exists(_.changes.nonEmpty))
      assertEquals(session.current.map(_.project.changes), Some(Vector.empty))
      assert(Files.exists(ManagedProjectStore.defaultPath(root)))
    finally
      statusLabel.setBusy(false)
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("display save rejects a project replaced while draining autosave") {
    val root = Files.createTempDirectory("sc4-display-origin")
    val path = ManagedProjectStore.defaultPath(root)
    val initial = ManagedMenuProject.empty("initial")
    val replacement = ManagedMenuProject.empty("replacement")
    val session = ManagedProjectSession(() => root)
    session.set(ManagedProjectLoad(initial, path, true, Vector.empty))
    val replacementLoad = ManagedProjectLoad(replacement, path, true, Vector.empty)
    val complete = CountDownLatch(1)
    val success = AtomicReference[Boolean]()
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, TgiKey(TgiKey.ExemplarType, 1, 2), Some("Entry"))
    val status = PulsingLabel("Ready")
    try
      val snapshot = snapshotFor(root)
      val controller = DisplayResourceEditController(null, session, () => Some(snapshot),
        _ => MenuEditDraft(MenuAssignmentIndex.Empty), () => false,
        () => session.set(replacementLoad), status, Logger.getAnonymousLogger())
      SwingDispatch.onEdtAndWait {
        controller.save(DisplayResourceEditRequest(target, DisplayResourceBinding(target.targetTgi),
          Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited"))),
          saved => { success.set(saved); complete.countDown() }, () => ())
      }
      assert(complete.await(5, TimeUnit.SECONDS))
      assertEquals(success.get(), false)
      assert(session.current.exists(_ eq replacementLoad))
      assert(!Files.exists(path), "obsolete edit must not save into the replacement project")
    finally
      status.setBusy(false)
      Files.deleteIfExists(path)
      Files.delete(root)
  }

  private class SaveFixture:
    val root = Files.createTempDirectory("sc4-display-save")
    val path = ManagedProjectStore.defaultPath(root)
    val initial = ManagedMenuProject.empty("initial")
    assert(ManagedProjectStore.save(initial, path).isRight)
    val originalBytes = Files.readAllBytes(path).toVector
    var afterStore: () => Unit = () => ()
    var storeCalls = 0
    val session = ManagedProjectSession(() => root, store = (project, destination, authority) =>
      require(!javax.swing.SwingUtilities.isEventDispatchThread)
      storeCalls += 1
      val result = ManagedProjectStore.saveIfCurrent(project, destination, authority)
      afterStore()
      result)
    val initialLoad = ManagedProjectLoad(initial, path, true, Vector.empty)
    session.set(initialLoad)
    val snapshot = snapshotFor(root)
    var hostOpen = true
    var dispatchNow = true
    var throwDispatch = false
    var drain: () => Unit = () => ()
    var afterComplete: () => Unit = () => ()
    var completions = Vector.empty[Boolean]
    var refreshes = 0
    val done = CountDownLatch(1)
    var worker: javax.swing.SwingWorker[?, Unit] = null
    val status = PulsingLabel("Ready")
    val logger = Logger.getAnonymousLogger()
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, TgiKey(TgiKey.ExemplarType, 1, 2), Some("Entry"))
    def dispatch(value: javax.swing.SwingWorker[?, Unit]): Unit =
      worker = value
      value.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == javax.swing.SwingWorker.StateValue.DONE then done.countDown())
      if dispatchNow then value.execute()
      if throwDispatch then throw IllegalStateException("dispatch refused")
    val controller = DisplayResourceEditController(null, session, () => Some(snapshot),
      _ => MenuEditDraft(MenuAssignmentIndex.Empty), () => false, () => drain(), status, logger,
      captureIsCurrent = Some(() => () => hostOpen), executeSave = Some(dispatch), executeClear = Some(dispatch),
      showWarning = (_, message, _) =>
        if !allowWarning then throw AssertionError("unexpected warning")
        warnings :+= message,
      isOpen = () => windowOpen)
    var allowWarning = false
    var onRefresh: () => Unit = () => ()
    var windowOpen = true
    var warnings = Vector.empty[String]
    var onCleared: () => Unit = () => ()
    var clearResults = Vector.empty[ManagedChangeRemovalResult]
    def prepareClear(): ManagedProjectLoad =
      val project = initial.withDisplayResourceEdit(target, DisplayResourceBinding(target.targetTgi),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Old")), session.sessionId, Instant.now())
      assert(ManagedProjectStore.save(project, path).isRight)
      val load = ManagedProjectLoad(project, path, true, Vector.empty)
      session.set(load)
      load
    def startClear(): Unit = SwingDispatch.onEdtAndWait {
      controller.clear(target, "Cleared", "Empty", (_, result, _) => { clearResults :+= result; onCleared() })
    }
    def start(): Unit = SwingDispatch.onEdtAndWait {
      controller.save(DisplayResourceEditRequest(target, DisplayResourceBinding(target.targetTgi),
        Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited"))),
        saved => { completions :+= saved; afterComplete() }, () => { refreshes += 1; onRefresh() })
    }
    def await(): Unit =
      assert(done.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait(())
    def close(): Unit =
      status.setBusy(false)
      Files.deleteIfExists(path)
      Files.delete(root)
  private def saving(run: SaveFixture => Unit): Unit =
    val f = new SaveFixture
    try run(f)
    finally f.close()

  test("current display save persists and refreshes once after successful completion") {
    saving { f =>
      f.start(); f.await()
      assertEquals(f.completions, Vector(true))
      assertEquals(f.refreshes, 1)
      assertEquals(f.storeCalls, 1)
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
    }
  }
  for (step, closed) <- Vector("completion" -> false, "refresh" -> false, "refresh" -> true) do
    test(s"a failure during $step after a saved display edit is reported as saved (closed=$closed)") {
      saving { f =>
        val error = IllegalStateException(s"$step failed")
        val hook = () =>
          f.hostOpen = false
          if closed then f.windowOpen = false
          throw error
        f.allowWarning = true
        if step == "refresh" then f.onRefresh = hook else f.afterComplete = hook
        f.start(); f.await()
        val message = ManagedSaveFollowUpFailure.message(error)
        assertEquals(f.completions, Vector(true))
        assertEquals(f.warnings, Option.when(!closed)(message).toVector)
        assertEquals(f.status.getText == message, !closed)
        assert(ManagedProjectStore.load(f.path).toOption.exists(_.changes.nonEmpty))
      }
    }
  test("queued display save cannot drain or store after the window closes") {
    saving { f =>
      f.dispatchNow = false
      f.drain = () => throw AssertionError("obsolete drain")
      f.start()
      SwingDispatch.onEdtAndWait { f.hostOpen = false; f.worker.execute() }
      f.await()
      assertEquals(f.completions, Vector(false))
      assertEquals(f.storeCalls, 0)
      assertEquals(f.refreshes, 0)
      assertEquals(Files.readAllBytes(f.path).toVector, f.originalBytes)
    }
  }
  test("display save retains committed bytes without publication when its host retires after store") {
    saving { f =>
      f.afterStore = () => SwingDispatch.onEdtAndWait { f.hostOpen = false }
      f.start(); f.await()
      assertEquals(f.completions, Vector(false))
      assertEquals(f.refreshes, 0)
      assert(f.session.current.exists(_ eq f.initialLoad))
      assert(ManagedProjectStore.load(f.path).toOption.exists(_.changes.nonEmpty))
    }
  }
  test("display refresh is suppressed when completion changes the host") {
    saving { f =>
      f.afterComplete = () => f.hostOpen = false
      f.start(); f.await()
      assertEquals(f.completions, Vector(true))
      assertEquals(f.refreshes, 0)
    }
  }
  test("display deferred refresh rechecks authority inside the EDT continuation") {
    saving { f =>
      f.afterComplete = () => javax.swing.SwingUtilities.invokeLater(() => { f.hostOpen = false })
      f.start(); f.await()
      assertEquals(f.completions, Vector(true))
      assertEquals(f.refreshes, 0)
    }
  }
  test("compatible preceding autosave remains eligible for the captured display edit") {
    saving { f =>
      f.drain = () => require(f.session.saveDraft(MenuEditDraft(MenuAssignmentIndex.Empty)).isRight)
      f.start(); f.await()
      assertEquals(f.completions, Vector(true))
      assertEquals(f.refreshes, 1)
      assertEquals(f.storeCalls, 2)
      assert(f.session.current.exists(_.project.changes.nonEmpty))
    }
  }
  test("display success logger replacing the project suppresses stale completion and refresh") {
    saving { f =>
      val replacement = ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.path, true, Vector.empty)
      f.logger.addHandler(new java.util.logging.Handler:
        def publish(record: java.util.logging.LogRecord): Unit = f.session.set(replacement)
        def flush(): Unit = ()
        def close(): Unit = ())
      f.start(); f.await()
      assertEquals(f.completions, Vector(false))
      assertEquals(f.refreshes, 0)
      assert(f.session.current.exists(_ eq replacement))
    }
  }
  test("failed display dispatch settles its dialog and abandons queued persistence") {
    saving { f =>
      f.dispatchNow = false
      f.throwDispatch = true
      intercept[IllegalStateException](f.start())
      assertEquals(f.completions, Vector(false))
      SwingDispatch.onEdtAndWait { f.worker.execute() }
      f.await()
      assertEquals(f.completions, Vector(false))
      assertEquals(f.storeCalls, 0)
      assertEquals(f.refreshes, 0)
    }
  }

  test("display clear cannot remove resources from a project replaced during autosave drain") {
    saving { f =>
      val original = f.prepareClear()
      val replacement = ManagedProjectLoad(original.project.copy(projectId = "replacement"), f.path, true, Vector.empty)
      f.drain = () => f.session.set(replacement)
      f.startClear(); f.await()
      assertEquals(f.storeCalls, 0)
      assert(f.session.current.exists(_ eq replacement))
      assertEquals(f.clearResults, Vector.empty)
      assertEquals(ManagedProjectStore.load(f.path), Right(original.project))
    }
  }
  test("current display clear retains the removal undo snapshot and publishes once") {
    saving { f =>
      val original = f.prepareClear()
      f.startClear(); f.await()
      assertEquals(f.storeCalls, 1)
      assertEquals(f.clearResults.size, 1)
      assertEquals(f.clearResults.head.previousProject, Some(original.project))
      assertEquals(f.clearResults.head.affectedChanges, 1)
      assertEquals(f.session.current.get.project.changes, Vector.empty)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.session.current.get.project))
    }
  }
  for closed <- Vector(false, true) do
    test(s"callback failure after a saved display clear reports the save (closed=$closed)") {
      saving { f =>
        val error = IllegalStateException("draft failed")
        f.prepareClear()
        f.allowWarning = true
        f.onCleared = () =>
          f.hostOpen = false
          if closed then f.windowOpen = false
          throw error
        f.startClear(); f.await()
        val message = ManagedSaveFollowUpFailure.message(error)
        assertEquals(f.warnings, Option.when(!closed)(message).toVector)
        assertEquals(f.status.getText == message, !closed)
        assertEquals(ManagedProjectStore.load(f.path).map(_.changes), Right(Vector.empty))
      }
    }

  test("empty display clear reports no match without a synthetic publication") {
    saving { f =>
      f.startClear(); f.await()
      assertEquals(f.storeCalls, 0)
      assertEquals(f.clearResults, Vector.empty)
      assert(f.session.current.exists(_ eq f.initialLoad))
      assertEquals(f.status.getText, "Empty")
      assertEquals(Files.readAllBytes(f.path).toVector, f.originalBytes)
    }
  }
  test("obsolete empty display clear cannot report no match in a retired host") {
    saving { f =>
      f.drain = () => SwingDispatch.onEdtAndWait { f.hostOpen = false }
      f.startClear(); f.await()
      assertEquals(f.storeCalls, 0)
      assertEquals(f.clearResults, Vector.empty)
      assert(f.status.getText != "Empty")
      assert(f.session.current.exists(_ eq f.initialLoad))
    }
  }
  test("queued display clear cannot drain or store after its host closes") {
    saving { f =>
      val original = f.prepareClear()
      f.dispatchNow = false
      f.drain = () => throw AssertionError("obsolete drain")
      f.startClear()
      SwingDispatch.onEdtAndWait { f.hostOpen = false; f.worker.execute() }
      f.await()
      assertEquals(f.storeCalls, 0)
      assertEquals(f.clearResults, Vector.empty)
      assert(f.session.current.exists(_ eq original))
    }
  }
  test("display clear retains committed bytes without applying an obsolete removal callback") {
    saving { f =>
      val original = f.prepareClear()
      f.afterStore = () => SwingDispatch.onEdtAndWait { f.hostOpen = false }
      f.startClear(); f.await()
      assertEquals(f.storeCalls, 1)
      assertEquals(f.clearResults, Vector.empty)
      assert(f.session.current.exists(_ eq original))
      assert(ManagedProjectStore.load(f.path).toOption.exists(_.changes.isEmpty))
    }
  }
  test("display clear rechecks publication after success logging replaces the project") {
    saving { f =>
      f.prepareClear()
      val replacement = ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.path, true, Vector.empty)
      f.logger.addHandler(new java.util.logging.Handler:
        def publish(record: java.util.logging.LogRecord): Unit = f.session.set(replacement)
        def flush(): Unit = ()
        def close(): Unit = ())
      f.startClear(); f.await()
      assertEquals(f.clearResults, Vector.empty)
      assert(f.session.current.exists(_ eq replacement))
    }
  }
  test("failed display clear dispatch abandons queued removal") {
    saving { f =>
      val original = f.prepareClear()
      f.dispatchNow = false
      f.throwDispatch = true
      intercept[IllegalStateException](f.startClear())
      SwingDispatch.onEdtAndWait { f.worker.execute() }
      f.await()
      assertEquals(f.storeCalls, 0)
      assertEquals(f.clearResults, Vector.empty)
      assert(f.session.current.exists(_ eq original))
    }
  }
  private def snapshotFor(root: Path): MenuBuilderSnapshot =
    val emptyPackageIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val emptyScan = PluginScanResult(Vector.empty, Vector.empty)
    val directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0)
    val exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0)
    val menuMetadata =
      PluginMenuMetadataAnalysis(
        pluginIndex = emptyPackageIndex,
        pluginTgiIndex = TgiIndex.Empty,
        packageSnapshots = Vector.empty,
        menuPackageIndex = emptyPackageIndex,
        menuTgiIndex = TgiIndex.Empty,
        submenuFacts = Vector.empty,
        floraCycleIndex = FloraCycleIndex.Empty,
        directoryStats = directoryStats,
        exemplarStats = exemplarStats,
        diagnostics = Vector.empty,
        elapsed = Duration.Zero
      )

    MenuBuilderSnapshot(
      config = AppConfig.Default.copy(
        pluginsFolder = root,
        gameDataFolder = Some(root),
        localeDatFile = Some(root.resolve("SimCityLocale.dat")),
        outputFolder = root,
        canonicalTreeSourceFolder = None
      ),
      coreGameScan = emptyScan,
      localeScan = emptyScan,
      coreMenuIconIndex = emptyPackageIndex,
      coreMenuIcons = CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
      pluginsScan = emptyScan,
      menuMetadataSource = PluginMenuMetadataSource.eager(menuMetadata),
      submenuIndex = emptyPackageIndex,
      submenuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty,
      buttonTexts = ButtonResourceResolution(Vector.empty, Vector.empty),
      buttonIcons = ButtonIconResolution(Vector.empty, Vector.empty),
      assignmentIndex = MenuAssignmentIndex.Empty,
      canonicalTree = None,
      topology = MenuTopology.fromFacts(Vector.empty),
      elapsed = Duration.Zero
    )
end DisplayResourceEditControllerSuite
