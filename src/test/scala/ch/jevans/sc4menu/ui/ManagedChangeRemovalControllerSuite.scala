package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.managed.{
  ManagedButtonRemovalDisposition,
  ManagedMenuChange,
  ManagedChangeRemovalSaveOutcome,
  ManagedChangeKind,
  ManagedChangeRemoval,
  ManagedChangeRemovalResult,
  ManagedChangeScope,
  ManagedMenuOperation,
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
  GeneratedMenuButton,
  GeneratedMenuButtonSpec,
  MenuButtonRef,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuExportPlan,
  MenuTopology,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.ui.{ManagedChangeRemovalController, PulsingLabel}
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.{Files, Path}
import java.time.{Clock, Instant, ZoneOffset}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.Logger
import javax.swing.JFrame
import scala.concurrent.duration.Duration

class ManagedChangeRemovalControllerSuite extends munit.FunSuite:
  test("export-tab managed removal executes its background save worker") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xD3A3E650, 0xA66D2090), Some(8))
    val sourceParent = "0xCA1B1C83"
    val targetParent = "0x24C43253"
    val root = Files.createTempDirectory("sc4-menu-managed-removal-controller")
    val timestamp = Instant.parse("2026-05-25T08:45:00Z")
    val statusLabel = PulsingLabel("Ready")
    try
      val base = MenuAssignmentIndex(Vector(assignment(sourceParent, entry)), Vector.empty)
      val project =
        ManagedMenuProject.fromDraft(
          "project",
          MenuEditDraft(base).move(sourceParent, targetParent, entry),
          sessionId = "session-current",
          timestamp = timestamp
        )
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val snapshot = snapshotFor(root, base)
      val restoredDraft = session.initialDraft(base)
      val latch = CountDownLatch(1)
      val resultRef = AtomicReference[ManagedChangeRemovalResult]()

      val controller = ManagedChangeRemovalController(
        owner = null.asInstanceOf[JFrame],
        managedProjects = session,
        currentSnapshot = () => Some(snapshot),
        currentDraft = _ => restoredDraft,
        draftReplacesManagedSession = () => false,
        cancelPendingAutosave = () => (),
        parentLabel = (_, parentId) => parentId,
        onRemoved = (_, result) =>
          resultRef.set(result)
          statusLabel.setBusy(false)
          latch.countDown(),
        statusLabel = statusLabel,
        logger = Logger.getLogger("ManagedChangeRemovalControllerSuite"),
        confirmRemoval = (_, _, _, _) => true
      )

      controller.remove(
        ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move)),
        "Sears Grand - Parking"
      )

      assert(latch.await(5, TimeUnit.SECONDS), "managed removal callback was not invoked")
      val result = resultRef.get()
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

  test("export-tab removal peels an autosaved counter-move and restores older intent") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xB263C71D, 0x70D8423D), Some(8))
    val originalParent = "0xCA1B1C83"
    val managedParent = "0x24C43253"
    val root = Files.createTempDirectory("sc4-menu-managed-removal-controller")
    val timestamp = Instant.parse("2026-07-13T06:04:36Z")
    val statusLabel = PulsingLabel("Ready")
    try
      val originalBase = MenuAssignmentIndex(Vector(assignment(originalParent, entry)), Vector.empty)
      val previous =
        ManagedMenuProject.fromDraft(
          "project",
          MenuEditDraft(originalBase).move(originalParent, managedParent, entry),
          sessionId = "session-old",
          timestamp = Instant.parse("2026-07-04T13:47:47Z")
        )
      val satisfiedBase = MenuAssignmentIndex(Vector(assignment(managedParent, entry)), Vector.empty)
      val session = ManagedProjectSession(() => root, sessionId = "session-current", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      session.set(ManagedProjectLoad(previous, ManagedProjectStore.defaultPath(root), existed = true, Vector.empty))
      val counterMove = MenuEditDraft(satisfiedBase).move(managedParent, originalParent, entry)
      val autosaved = session.saveDraft(counterMove).fold(error => fail(error), identity)
      assertEquals(autosaved.project.changes, Vector.empty)
      assert(autosaved.project.draftOverlay.nonEmpty)

      val reloadedProject = ManagedProjectStore.load(autosaved.path).fold(error => fail(error), identity)
      val reloadedSession = ManagedProjectSession(() => root, sessionId = "session-after-restart", clock = Clock.fixed(timestamp, ZoneOffset.UTC))
      reloadedSession.set(ManagedProjectLoad(reloadedProject, autosaved.path, existed = true, Vector.empty))
      val cleanDraft = MenuEditDraft(satisfiedBase)
      val exportDraft = reloadedSession.previewDraft(satisfiedBase, cleanDraft, replaceCurrentSession = false)
      val exportPlan = MenuExportPlan.fromDraft(exportDraft)
      assertEquals(exportPlan.changedTargets.size, 1)

      val panel = ExportPreviewPanel(
        previewManagedChangeRemoval = removal =>
          reloadedSession.previewRemoveChanges(removal, cleanDraft, replaceCurrentSession = false)
      )
      panel.setPlan(
        exportPlan,
        entryLabel = _ => "Water Tower",
        parentLabel = identity,
        intentLabels = ExportPreviewIntentResolver.fromDraft(exportDraft).labelsFor,
        unmanagedBase = Some(satisfiedBase),
        managedChangeCount = reloadedSession.previewChangeCount(cleanDraft, replaceCurrentSession = false)
      )
      assert(panel.contextMenuTopLevelTextsForVisibleRow(0).contains("Remove Moves (1)"))

      val snapshot = snapshotFor(root, satisfiedBase)
      val latch = CountDownLatch(1)
      val resultRef = AtomicReference[ManagedChangeRemovalResult]()
      val controller = ManagedChangeRemovalController(
        owner = null.asInstanceOf[JFrame],
        managedProjects = reloadedSession,
        currentSnapshot = () => Some(snapshot),
        currentDraft = _ => cleanDraft,
        draftReplacesManagedSession = () => false,
        cancelPendingAutosave = () => (),
        parentLabel = (_, parentId) => parentId,
        onRemoved = (_, result) =>
          resultRef.set(result)
          statusLabel.setBusy(false)
          latch.countDown(),
        statusLabel = statusLabel,
        logger = Logger.getLogger("ManagedChangeRemovalControllerSuite.counterMove"),
        confirmRemoval = (_, _, _, _) => true
      )

      controller.remove(
        ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move)),
        "Water Tower"
      )

      assert(latch.await(5, TimeUnit.SECONDS), "counter-move removal callback was not invoked")
      val result = resultRef.get()
      assertEquals(result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.MoveAssignment(managedParent, originalParent, entry)))
      assertEquals(result.project.changes.map(_.operation), previous.changes.map(_.operation))
      assertEquals(result.project.draftOverlay, None)
      assertEquals(reloadedSession.current.map(_.project.changes.map(_.operation)), Some(previous.changes.map(_.operation)))
    finally
      statusLabel.setBusy(false)
      Files.deleteIfExists(ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("managed removal rejects Session replacement during autosave drain") {
    val root = Files.createTempDirectory("sc4-removal-origin")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x12345678, 0x23456789), Some(8))
    val base = MenuAssignmentIndex(Vector(assignment("0xCA1B1C83", entry)), Vector.empty)
    val draft = MenuEditDraft(base)
    val timestamp = Instant.parse("2026-10-10T05:00:00Z")
    val original = ManagedMenuProject.fromDraft("original", draft.move("0xCA1B1C83", "0x24C43253", entry),
      sessionId = "current", timestamp = timestamp)
    val replacement = original.copy(projectId = "replacement")
    val session = ManagedProjectSession(() => root, sessionId = "current")
    val path = ManagedProjectStore.defaultPath(root)
    session.set(ManagedProjectLoad(original, path, existed = true, Vector.empty))
    val snapshot = snapshotFor(root, base)
    val label = PulsingLabel("Ready")
    val callbacks = new java.util.concurrent.atomic.AtomicInteger(0)
    val completed = CountDownLatch(1)
    try
      SwingDispatch.onEdtAndWait {
        val controller = ManagedChangeRemovalController(
          owner = null, managedProjects = session, currentSnapshot = () => Some(snapshot),
          currentDraft = _ => draft, draftReplacesManagedSession = () => false,
          cancelPendingAutosave = () => session.set(ManagedProjectLoad(replacement, path, existed = true, Vector.empty)),
          parentLabel = (_, id) => id,
          onRemoved = (_, _) => { callbacks.incrementAndGet(); label.setBusy(false) },
          statusLabel = label, logger = Logger.getLogger("ManagedChangeRemovalControllerSuite.origin"),
          confirmRemoval = (_, _, _, _) => true,
          executeSave = Some(worker => {
            worker.addPropertyChangeListener(event =>
              if event.getPropertyName == "state" && event.getNewValue == javax.swing.SwingWorker.StateValue.DONE then
                completed.countDown())
            worker.execute()
          }))
        controller.remove(ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move)), "Entry")
      }
      assert(completed.await(5, TimeUnit.SECONDS), "worker did not complete")
      assertEquals(session.current.map(_.project), Some(replacement))
      assertEquals(callbacks.get(), 0)
      assert(!Files.exists(path), "obsolete removal must not persist replacement project")
    finally
      SwingDispatch.onEdtAndWait { label.setBusy(false) }
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("confirmation turnover rejects removal before drain, busy admission or dispatch") {
    withRemovalFixture() { f =>
      f.confirm = () => { f.session.set(f.replacement); true }
      f.start()
      assertEquals(f.worker, null)
      assertEquals(f.drains, 0)
      assertEquals(f.busyBegins, 0)
      assertEquals(f.session.current, Some(f.replacement))
      assertEquals(f.storeCalls, 0)
    }
  }

  test("queued host retirement skips drain and settles only its captured busy handle") {
    withRemovalFixture() { f =>
      f.dispatchNow = false
      f.start()
      SwingDispatch.onEdtAndWait { f.hostOpen = false; f.begin("New operation") }
      f.worker.execute()
      f.awaitDone()
      assertEquals(f.drains, 0)
      assertEquals(f.storeCalls, 0)
      assertEquals(f.removed.size, 0)
      assertEquals(f.finishes, 1)
      assertEquals(f.activeBusy.size, 1)
      assertEquals(f.status.getText, "New operation")
      assert(f.status.isBusy)
    }
  }

  test("current removal retains undo snapshot and callback-before-busy-settlement order") {
    withRemovalFixture() { f =>
      f.start()
      f.awaitDone()
      assertEquals(f.removed.size, 1)
      assertEquals(f.removed.head.previousProject, Some(f.initial))
      assertEquals(f.removed.head.project.changes, Vector.empty)
      assertEquals(f.events, Vector("log", "removed", "finish"))
      assertEquals(f.finishes, 1)
      assertEquals(f.activeBusy, Set.empty)
      assertEquals(ManagedProjectStore.load(f.path).map(_.changes), Right(Vector.empty))
    }
  }

  for closed <- Vector(false, true) do
    test(s"callback failure after a saved removal reports the save even when the workspace is withdrawn (closed=$closed)") {
      withRemovalFixture() { f =>
        val error = IllegalStateException("draft failed")
        f.onRemoved = () =>
          f.hostOpen = false
          if closed then f.windowOpen = false
          throw error
        f.start()
        f.awaitDone()
        SwingDispatch.onEdtAndWait(())
        assertEquals(ManagedProjectStore.load(f.path).map(_.changes), Right(Vector.empty))
        assertEquals(f.events, Vector("log", "removed", "finish") ++ Option.when(!closed)("warning"))
        assertEquals(f.warningText, Option.when(!closed)(ManagedSaveFollowUpFailure.message(error)))
        assertEquals(f.finishes, 1)
      }
    }

  test("removal after compatible ordinary autosave remains eligible") {
    withRemovalFixture() { f =>
      f.drain = () => require(f.session.saveDraft(f.draft.move("0xCA1B1C83", "0x24C43253", f.entry)).isRight)
      f.start()
      f.awaitDone()
      assertEquals(f.removed.size, 1)
      assertEquals(f.removed.head.project.changes, Vector.empty)
      assertEquals(f.storeCalls, 2)
    }
  }

  test("unchanged post-drain removal does not Store or publish an artificial load") {
    withRemovalFixture() { f =>
      f.drain = () => require(f.session.saveDraft(MenuEditDraft(f.base)).isRight)
      f.start()
      f.awaitDone()
      assertEquals(f.storeCalls, 1)
      assertEquals(f.removed.size, 0)
      assertEquals(f.finishes, 1)
      assertEquals(f.session.current.map(_.project.changes), Some(Vector.empty))
      assertEquals(f.status.getText, ch.jevans.sc4menu.i18n.I18n.text("managedChange.status.noMatchingChanges"))
    }
  }

  test("physical removal saved after host retirement retains bytes without stale undo or refresh") {
    withRemovalFixture() { f =>
      f.afterStore = () => SwingDispatch.onEdtAndWait { f.hostOpen = false }
      f.start()
      f.awaitDone()
      assertEquals(f.storeCalls, 1)
      assertEquals(ManagedProjectStore.load(f.path).map(_.changes), Right(Vector.empty))
      assertEquals(f.session.current, Some(f.initialLoad))
      assertEquals(f.removed.size, 0)
      assertEquals(f.finishes, 1)
      assertEquals(f.warnings, 0)
    }
  }

  test("success logger Session turnover suppresses the old removal callback") {
    withRemovalFixture() { f =>
      f.afterLog = () => f.session.set(f.replacement)
      f.start()
      f.awaitDone()
      assertEquals(f.removed.size, 0)
      assertEquals(f.session.current, Some(f.replacement))
      assertEquals(f.finishes, 1)
    }
  }

  test("current Store failure reports once and settles the captured busy operation") {
    withRemovalFixture() { f =>
      f.storeFailure = Some("controlled failure")
      f.start()
      f.awaitDone()
      assertEquals(f.removed.size, 0)
      assertEquals(f.warnings, 1)
      assertEquals(f.finishes, 1)
      assertEquals(f.session.current, Some(f.initialLoad))
      assert(!Files.exists(f.path))
    }
  }

  test("obsolete Store failure cannot clear a newer operation or show a stale warning") {
    withRemovalFixture() { f =>
      f.storeFailure = Some("controlled failure")
      f.afterStore = () => SwingDispatch.onEdtAndWait { f.hostOpen = false; f.begin("New operation") }
      f.start()
      f.awaitDone()
      assertEquals(f.warnings, 0)
      assertEquals(f.removed.size, 0)
      assertEquals(f.finishes, 1)
      assertEquals(f.activeBusy.size, 1)
      assertEquals(f.status.getText, "New operation")
      assert(f.status.isBusy)
    }
  }

  test("queued dispatch refusal abandons later execution and settles once") {
    withRemovalFixture() { f =>
      f.dispatchNow = false
      f.throwDispatch = true
      val error = intercept[IllegalStateException](f.start())
      assertEquals(error.getMessage, "dispatch refused")
      assertEquals(f.finishes, 1)
      f.worker.execute()
      f.awaitDone()
      assertEquals(f.drains, 0)
      assertEquals(f.storeCalls, 0)
      assertEquals(f.finishes, 1)
      assertEquals(f.removed.size, 0)
    }
  }

  test("running dispatch refusal retains busy through physical Store exit and saved bytes") {
    withRemovalFixture() { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      f.afterStore = () => { entered.countDown(); require(release.await(5, TimeUnit.SECONDS)) }
      f.dispatchOverride = Some(worker => {
        worker.execute()
        // Pump the EDT while the worker's host checks are admitted, then throw after Store begins.
        val loop = java.awt.Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
        val waiter = new Thread(() => {
          try entered.await(5, TimeUnit.SECONDS)
          finally loop.exit()
          ()
        })
        waiter.start()
        loop.enter()
        waiter.join()
        throw IllegalStateException("dispatch refused")
      })
      try
        intercept[IllegalStateException](f.start())
        assertEquals(f.finishes, 0)
        assert(f.status.isBusy)
      finally release.countDown()
      f.awaitDone()
      assertEquals(f.finishes, 1)
      assertEquals(f.removed.size, 0)
      assertEquals(ManagedProjectStore.load(f.path).map(_.changes), Right(Vector.empty))
      assertEquals(f.session.current, Some(f.initialLoad))
    }
  }

  for disposition <- ManagedButtonRemovalDisposition.values do
    test(s"created button removal preserves $disposition and undo through the shared worker") {
      withRemovalFixture(buttonMode = true) { f =>
        f.disposition = disposition
        f.start()
        f.awaitDone()
        assertEquals(f.removed.size, 1)
        val result = f.removed.head
        assertEquals(result.previousProject, Some(f.initial))
        assertEquals(result.removedChanges.map(_.id), Vector("button", "contained"))
        val expected = disposition match
          case ManagedButtonRemovalDisposition.RemoveContainedChanges => Vector.empty
          case ManagedButtonRemovalDisposition.OrphanContainedEntries =>
            Vector(ManagedMenuOperation.OrphanAssignment(f.generated.buttonIdHex, f.entry, f.button))
        assertEquals(result.updatedChanges.map(_.operation), expected)
        assertEquals(result.project.changes.map(_.operation), expected)
        assertEquals(ManagedProjectStore.load(f.path).map(_.changes), Right(result.project.changes))
        assertEquals(f.events, Vector("log", "removed", "finish"))
      }
    }

  test("created-button modal Session turnover cannot enter busy or dispatch") {
    withRemovalFixture(buttonMode = true) { f =>
      f.choose = () => { f.session.set(f.replacement); Some(f.disposition) }
      f.start()
      assertEquals(f.worker, null)
      assertEquals(f.storeCalls, 0)
      assertEquals(f.busyBegins, 0)
      assertEquals(f.session.current, Some(f.replacement))
    }
  }

  test("created-button drain Session turnover preserves the replacement project") {
    withRemovalFixture(buttonMode = true) { f =>
      f.drain = () => f.session.set(f.replacement)
      f.start()
      f.awaitDone()
      assertEquals(f.storeCalls, 0)
      assertEquals(f.removed.size, 0)
      assertEquals(f.session.current, Some(f.replacement))
      assertEquals(f.finishes, 1)
    }
  }

  test("modal choice retains the replacement flag captured with the removal preview") {
    withRemovalFixture() { f =>
      f.confirm = () => { f.replaceDraft = true; true }
      f.start()
      f.awaitDone()
      assertEquals(f.removed.size, 1)
      assertEquals(f.removed.head.previousProject, Some(f.initial))
    }
  }

  test("created-button no-op capability preserves load identity and legacy undo absence without Store") {
    withRemovalFixture() { f =>
      val request = f.session.captureCreatedButtonRemovalSaveRequest(f.button, f.draft, false)
      val outcome = f.session.saveCapturedCreatedButtonRemovalOutcome(request,
        ManagedButtonRemovalDisposition.OrphanContainedEntries, () => true, action => action())
      outcome match
        case ch.jevans.sc4menu.managed.ManagedCreatedButtonRemovalSaveOutcome.Unchanged(result) =>
          assertEquals(result.affectedChanges, 0)
          assertEquals(result.previousProject, None)
        case other => fail(s"expected unchanged result, got $other")
      val legacy = f.session.removeCreatedButton(f.button, ManagedButtonRemovalDisposition.OrphanContainedEntries, f.draft, false)
      assertEquals(legacy.map(_.previousProject), Right(None))
      assertEquals(f.storeCalls, 0)
      assert(f.session.current.exists(_ eq f.initialLoad))
    }
  }

  test("created-button orphan save after host retirement retains disk intent without obsolete adoption") {
    withRemovalFixture(buttonMode = true) { f =>
      f.afterStore = () => SwingDispatch.onEdtAndWait { f.hostOpen = false }
      f.start()
      f.awaitDone()
      assertEquals(f.storeCalls, 1)
      assertEquals(ManagedProjectStore.load(f.path).map(_.changes.map(_.operation)),
        Right(Vector(ManagedMenuOperation.OrphanAssignment(f.generated.buttonIdHex, f.entry, f.button))))
      assertEquals(f.session.current, Some(f.initialLoad))
      assertEquals(f.removed.size, 0)
      assertEquals(f.finishes, 1)
    }
  }

  private def withRemovalFixture(buttonMode: Boolean = false)(run: RemovalFixture => Unit): Unit =
    val fixture = new RemovalFixture(buttonMode)
    try run(fixture)
    finally fixture.close()

  private class RemovalFixture(buttonMode: Boolean):
    val root = Files.createTempDirectory("sc4-managed-removal")
    val path = ManagedProjectStore.defaultPath(root)
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x12345678, 0x23456789), Some(8))
    val base = MenuAssignmentIndex(Vector(assignment("0xCA1B1C83", entry)), Vector.empty)
    val draft = MenuEditDraft(base)
    val generated = GeneratedMenuButton(0x0A0B0C0D, GeneratedMenuButtonSpec("Generated", "Test", 0xAAAA0001, -48, Vector(1, 2, 3)))
    val button = MenuButtonRef(generated.entryTgi)
    val initial = if buttonMode then ManagedMenuProject.empty("initial").copy(changes = Vector(
      ManagedMenuChange("button", ManagedMenuOperation.CreateButton(generated)),
      ManagedMenuChange("contained", ManagedMenuOperation.MoveAssignment("0xCA1B1C83", generated.buttonIdHex, entry)))).withDefaultExportSet()
      else ManagedMenuProject.fromDraft("initial", draft.move("0xCA1B1C83", "0x24C43253", entry),
        sessionId = "current", timestamp = Instant.parse("2026-10-10T05:00:00Z"))
    var storeCalls = 0
    var storeFailure: Option[String] = None
    var afterStore: () => Unit = () => ()
    val session = ManagedProjectSession(() => root, sessionId = "current", store = (project, destination, authority) =>
      require(!javax.swing.SwingUtilities.isEventDispatchThread)
      storeCalls += 1
      val result = storeFailure.fold(ManagedProjectStore.saveIfCurrent(project, destination, authority))(Left(_))
      afterStore()
      result)
    val initialLoad = ManagedProjectLoad(initial, path, true, Vector.empty)
    val replacement = initialLoad.copy(project = initial.copy(projectId = "replacement"))
    session.set(initialLoad)
    val snapshot = snapshotFor(root, base)
    val status = PulsingLabel("Ready")
    var hostOpen = true
    var drain: () => Unit = () => ()
    var drains = 0
    var replaceDraft = false
    var confirm: () => Boolean = () => true
    var disposition = ManagedButtonRemovalDisposition.OrphanContainedEntries
    var choose: () => Option[ManagedButtonRemovalDisposition] = () => Some(disposition)
    var afterLog: () => Unit = () => ()
    var events = Vector.empty[String]
    val logger = new Logger("RemovalFixture", null):
      override def info(message: String): Unit = { events :+= "log"; afterLog() }
    var removed = Vector.empty[ManagedChangeRemovalResult]
    var warnings = 0
    var busyBegins = 0
    var finishes = 0
    var activeBusy = Set.empty[AnyRef]
    def begin(message: String): Option[String] => Unit =
      val token = new Object()
      activeBusy += token
      busyBegins += 1
      status.setText(message)
      status.setBusy(true)
      done =>
        require(activeBusy.contains(token), "busy settled twice")
        activeBusy -= token
        finishes += 1
        events :+= "finish"
        status.setBusy(activeBusy.nonEmpty)
        if activeBusy.isEmpty then done.foreach(status.setText)
    var worker: javax.swing.SwingWorker[ManagedChangeRemovalSaveOutcome, Unit] = null
    val done = CountDownLatch(1)
    var dispatchNow = true
    var throwDispatch = false
    var dispatchOverride: Option[javax.swing.SwingWorker[ManagedChangeRemovalSaveOutcome, Unit] => Unit] = None
    def dispatch(value: javax.swing.SwingWorker[ManagedChangeRemovalSaveOutcome, Unit]): Unit =
      worker = value
      value.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == javax.swing.SwingWorker.StateValue.DONE then done.countDown())
      dispatchOverride match
        case Some(run) => run(value)
        case None =>
          if dispatchNow then value.execute()
          if throwDispatch then throw IllegalStateException("dispatch refused")
    val controller = ManagedChangeRemovalController(null, session, () => Some(snapshot), _ => draft, () => replaceDraft,
      () => { drains += 1; drain() }, (_, id) => id,
      (_, result) => { require(javax.swing.SwingUtilities.isEventDispatchThread); events :+= "removed"; removed :+= result; onRemoved() },
      status, logger, confirmRemoval = (_, _, _, _) => confirm(), executeSave = Some(dispatch),
      captureIsCurrent = Some(() => () => hostOpen), beginBusy = Some(begin),
      chooseButtonRemoval = (_, _, _, _) => choose(),
      showWarning = (_, message, _) => { warnings += 1; events :+= "warning"; warningText = Some(message) }, isOpen = () => windowOpen)
    var onRemoved: () => Unit = () => ()
    var windowOpen = true
    var warningText = Option.empty[String]
    def start(): Unit = SwingDispatch.onEdtAndWait {
      if buttonMode then controller.removeCreatedButton(button, "Generated")
      else controller.remove(ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move)), "Entry")
    }
    def awaitDone(): Unit = require(done.await(5, TimeUnit.SECONDS), "worker did not finish")
    def close(): Unit =
      SwingDispatch.onEdtAndWait { status.setBusy(false) }
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)

  private def snapshotFor(root: Path, assignmentIndex: MenuAssignmentIndex): MenuBuilderSnapshot =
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
      assignmentIndex = assignmentIndex,
      canonicalTree = None,
      topology = MenuTopology.fromFacts(Vector.empty),
      elapsed = Duration.Zero
    )

  private def assignment(parentId: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )
end ManagedChangeRemovalControllerSuite
