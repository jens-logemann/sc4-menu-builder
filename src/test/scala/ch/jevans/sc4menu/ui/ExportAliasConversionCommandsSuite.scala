package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.*
import ch.jevans.sc4menu.menu.*
import java.awt.Toolkit
import java.nio.file.Files
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class ExportAliasConversionCommandsSuite extends munit.FunSuite:
  import ExportAliasConversionCommands.*
  private class Fixture extends View[String, String]:
    val root = Files.createTempDirectory("sc4-alias-conversion-command")
    val path = ManagedProjectStore.defaultPath(root)
    val initial = ManagedMenuProject.empty(ManagedProjectStore.projectIdFor(root))
    val events = ConcurrentLinkedQueue[String]()
    var refusal: Option[String] = None
    var afterStore: () => Unit = () => ()
    var beforeStore: () => Unit = () => ()
    val session = ManagedProjectSession(() => root, store = (project, target, authority) =>
      require(!SwingUtilities.isEventDispatchThread)
      events.add("store")
      beforeStore()
      refusal match
        case Some(message) => Left(message)
        case None =>
          val result = ManagedProjectStore.saveIfCurrent(project, target, authority)
          afterStore()
          result)
    assert(ManagedProjectStore.save(initial, path).isRight)
    session.set(ManagedProjectLoad(initial, path, true, Vector.empty))
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2))
    val alias = GeneratedEntryAlias.allocate(GeneratedEntryAliasSpec(entry, root.resolve("source.dat"), 3,
      itemOrder = Some(4), labelHint = "Alias", seed = Some("fixture")), GeneratedEntryAliasReservations(Set.empty))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0x00000002", "0x00000003", entry)
    val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Copy))
    var prepared = Prepared(Vector(removal), Vector(alias), Vector(alias.entryRef -> "fallback"))
    val draftState = EntryDraftState()
    draftState.applyChange(MenuEditDraft(MenuAssignmentIndex.Empty), draft)
    var prepareFailure: Option[String] = None
    var prepareThrow = false
    var prepareHook: () => Unit = () => ()
    var drain: () => Unit = () => ()
    var hostOpen = true
    var hostRevision = 0L
    var dispatchNow = true
    var dispatchFailure = false
    var customDispatch: Option[SwingWorker[Outcome[String], Unit] => Unit] = None
    var filters = false
    var finishHook: () => Unit = () => ()
    var failRefresh = false
    var failAccept = false
    var failAcceptAfterRevision = false
    var closeOnAccept = false
    var finishMessage: Option[String] = None
    var restored: Option[MenuEditDraft] = None
    var completed: Option[Completed[String]] = None
    var requests = Vector.empty[MainWindowRefreshRequest]
    var failures = Vector.empty[String]
    var continuation: Option[MenuExportPlan => Unit] = None
    var written: Option[MenuExportPlan] = None
    var worker: SwingWorker[Outcome[String], Unit] = null
    val done = CountDownLatch(1)
    val owner = ExportAliasConversionCommands[String, String](session, () => {
      require(!SwingUtilities.isEventDispatchThread)
      events.add("drain")
      drain()
    }, this, Logger.getAnonymousLogger(), Some(value =>
      worker = value
      value.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      customDispatch match
        case Some(dispatch) => dispatch(value)
        case None => if dispatchNow then value.execute()
      if dispatchFailure then throw IllegalStateException("dispatch failed")))
    def phase(name: String): Unit = { require(SwingUtilities.isEventDispatchThread); events.add(name); () }
    def begin(message: String): Option[String] => Unit =
      require(message.nonEmpty)
      phase("busy")
      message => { require(message.forall(_.nonEmpty)); finishMessage = message; phase("finish"); finishHook() }
    def accept(snapshot: String, value: Completed[String], originalCurrent: () => Boolean,
        sessionCurrent: () => Boolean): Option[() => Boolean] =
      if failAccept then throw IllegalStateException("accept failed")
      require(snapshot == "captured" && value.prepared == prepared)
      if !originalCurrent() then None
      else
        completed = Some(value)
        phase("fallback")
        phase("history")
        hostRevision += 1
        phase("replacement")
        draftState.clearHistory()
        phase("local")
        if failAcceptAfterRevision then
          if closeOnAccept then hostOpen = false
          throw IllegalStateException("draft failed")
        restored = Some(session.initialDraft(MenuAssignmentIndex.Empty))
        phase("draft")
        phase("retain")
        val revision = hostRevision
        Some(() => hostOpen && hostRevision == revision && sessionCurrent())
    def isOpen: Boolean = hostOpen
    def treeFiltersActive: Boolean = { phase("filters"); filters }
    def refresh(snapshot: String, request: MainWindowRefreshRequest, onPublishedPlan: Option[MenuExportPlan => Unit]): Unit =
      require(snapshot == "captured")
      requests :+= request
      continuation = onPublishedPlan
      phase("refresh")
      if failRefresh then throw IllegalStateException("refresh failed")
    def write(plan: MenuExportPlan): Unit = { phase("write"); written = Some(plan) }
    def showFailure(message: String, title: String): Unit =
      require(title.nonEmpty)
      failures :+= message
      phase("failure")
    def start(continueWrite: Boolean = false): Unit = SwingDispatch.onEdtAndWait {
      owner.convert(Input("captured", draft, true, () => {
        require(!SwingUtilities.isEventDispatchThread)
        events.add("prepare")
        prepareHook()
        if prepareThrow then throw IllegalStateException("prepare failed")
        prepareFailure.toLeft(prepared)
      }, continueWrite, () => hostOpen && hostRevision == 0))
    }
    def await(): Unit =
      assert(done.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait(())
    def observed = events.iterator().asScala.toVector
    def close(): Unit =
      await()
      Files.deleteIfExists(path)
      Files.delete(root)
  private def fixture(run: Fixture => Unit): Unit =
    val f = new Fixture
    try run(f)
    finally f.close()

  test("actual conversion drains prepares saves then adopts fallback history draft and refresh in order") {
    fixture { f =>
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "prepare", "store", "fallback", "history", "replacement", "local", "draft", "retain", "finish", "filters", "refresh"))
      assertEquals(f.completed.get.result.removedChanges.map(_.operation), Vector(ManagedMenuOperation.CopyAssignment("0x00000002", "0x00000003", f.entry)))
      assertEquals(f.completed.get.result.previousProject.get.changes.map(_.operation), Vector(ManagedMenuOperation.CopyAssignment("0x00000002", "0x00000003", f.entry)))
      assertEquals(f.session.current.get.project.changes.map(_.operation), Vector(ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assert(!f.draftState.canUndo && f.restored.nonEmpty)
      assert(f.continuation.isEmpty && f.written.isEmpty)
    }
  }
  test("source preparation refusal does not save or adopt and finishes before warning") {
    fixture { f =>
      f.prepareFailure = Some("source unavailable")
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "prepare", "finish", "failure"))
      assertEquals(f.failures, Vector("source unavailable"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(f.draftState.canUndo)
    }
  }
  test("Store refusal preserves local history and actual previous bytes") {
    fixture { f =>
      f.refusal = Some("refused")
      f.start()
      f.await()
      assertEquals(f.failures, Vector("refused"))
      assertEquals(f.observed, Vector("busy", "drain", "prepare", "store", "finish", "failure"))
      assert(f.completed.isEmpty && f.draftState.canUndo)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
    }
  }
  test("preparation exception retains background cause without entering Store") {
    fixture { f =>
      f.prepareThrow = true
      f.start()
      f.await()
      assertEquals(f.failures, Vector("prepare failed"))
      assert(!f.observed.contains("store") && f.completed.isEmpty)
    }
  }
  test("adoption exception settles a saved conversion before its warning") {
    fixture { f =>
      f.failAccept = true
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assertEquals(f.observed.takeRight(2), Vector("finish", "failure"))
      assertEquals(f.finishMessage, Some(I18n.text("export.alias.status.converted", 1)))
      assertEquals(f.failures, Vector(I18n.text("managedSave.savedButLaterStepFailed", "accept failed")))
    }
  }
  for closed <- Vector(false, true) do
    test(s"draft rebuild failure after adoption starts is reported while the window is open (closed=$closed)") {
      fixture { f =>
        f.failAcceptAfterRevision = true
        f.closeOnAccept = closed
        f.start()
        f.await()
        assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
        assertEquals(f.finishMessage, Option.when(!closed)(I18n.text("export.alias.status.converted", 1)))
        assertEquals(f.failures, if closed then Vector.empty
          else Vector(I18n.text("managedSave.savedButLaterStepFailed", "draft failed")))
      }
    }
  test("refresh exception reports the saved conversion instead of a failed one") {
    fixture { f =>
      f.failRefresh = true
      f.start()
      f.await()
      assertEquals(f.failures, Vector(I18n.text("managedSave.savedButLaterStepFailed", "refresh failed")))
      assertEquals(f.observed.takeRight(2), Vector("refresh", "failure"))
      assertEquals(f.session.current.get.project.changes.map(_.operation), Vector(ManagedMenuOperation.CreateEntryAlias(f.alias)))
    }
  }
  test("write continuation waits for published preview and uses that exact plan") {
    fixture { f =>
      f.start(continueWrite = true)
      f.await()
      assert(f.continuation.nonEmpty && f.written.isEmpty)
      val plan = MenuExportPlan.fromDraft(f.restored.get)
      SwingDispatch.onEdtAndWait { f.continuation.get(plan) }
      assert(f.written.exists(_ eq plan))
      assertEquals(f.observed.last, "write")
    }
  }
  test("refresh request retains actual changes and reads filters after busy observer") {
    fixture { f =>
      f.finishHook = () => f.filters = true
      f.start()
      f.await()
      val result = f.completed.get.result
      val delta = MainWindowMutationDelta.fromManagedChanges(result.removedChanges ++ result.updatedChanges) +
        MainWindowMutationDelta.fromManagedOperation(ManagedMenuOperation.CreateEntryAlias(f.alias))
      assertEquals(f.requests.head, MainWindowRefreshRequest.managedChangesRemoved(
        ch.jevans.sc4menu.i18n.I18n.text("export.alias.status.converted", 1), delta, treeFiltersActive = true))
    }
  }
  test("queued Session replacement rejects conversion before drain or source preparation") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.session.set(f.session.current.get)
      f.worker.execute()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("drain") && !f.observed.contains("prepare"))
      assert(f.completed.isEmpty && f.draftState.canUndo && f.failures.isEmpty)
    }
  }
  test("Session replacement during drain rejects conversion before source preparation") {
    fixture { f =>
      f.drain = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("prepare") && !f.observed.contains("store"))
      assert(f.completed.isEmpty && f.draftState.canUndo && f.failures.isEmpty)
    }
  }
  test("published preview callback cannot write after same-load Session retirement") {
    fixture { f =>
      f.start(continueWrite = true)
      f.await()
      val plan = MenuExportPlan.fromDraft(f.restored.get)
      f.session.set(f.session.current.get)
      SwingDispatch.onEdtAndWait { f.continuation.get(plan) }
      assert(f.written.isEmpty)
      assertEquals(f.session.current.get.project.changes.map(_.operation), Vector(ManagedMenuOperation.CreateEntryAlias(f.alias)))
    }
  }
  test("Session retirement during lazy preparation rejects Store and adoption") {
    fixture { f =>
      f.prepareHook = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assert(f.observed.contains("prepare") && !f.observed.contains("store"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(f.completed.isEmpty && f.draftState.canUndo && f.failures.isEmpty)
    }
  }
  test("compatible ordinary draft save during drain preserves captured conversion eligibility") {
    fixture { f =>
      f.drain = () => require(f.session.saveDraft(f.draft).isRight)
      f.start()
      f.await()
      assertEquals(f.session.current.get.project.changes.map(_.operation), Vector(ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assertEquals(f.requests.size, 1)
    }
  }
  test("actual no-op conversion does not persist or publish a synthetic load") {
    fixture { f =>
      f.prepared = Prepared(Vector.empty, Vector.empty, Vector.empty)
      val initialLoad = f.session.current.get
      f.start()
      f.await()
      assert(!f.observed.contains("store"))
      assert(f.session.current.get eq initialLoad)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assertEquals(f.completed.get.result.previousProject, None)
      assertEquals(f.requests.size, 1)
    }
  }
  test("physical conversion survives Session retirement before publication without obsolete adoption") {
    fixture { f =>
      f.afterStore = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path).toOption.get.changes.map(_.operation), Vector(ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assertEquals(f.session.current.get.project, f.initial)
      assert(f.completed.isEmpty && f.draftState.canUndo && f.failures.isEmpty)
    }
  }
  test("busy completion retirement prevents old refresh and write continuation") {
    fixture { f =>
      f.finishHook = () => f.session.set(f.session.current.get)
      f.start(continueWrite = true)
      f.await()
      assert(f.completed.nonEmpty && !f.draftState.canUndo)
      assert(f.requests.isEmpty && f.continuation.isEmpty && f.written.isEmpty)
      assertEquals(f.observed.count(_ == "finish"), 1)
    }
  }
  test("closed host prevents delayed preview continuation even with its published Session load intact") {
    fixture { f =>
      f.start(continueWrite = true)
      f.await()
      f.hostOpen = false
      val plan = MenuExportPlan.fromDraft(f.restored.get)
      SwingDispatch.onEdtAndWait { f.continuation.get(plan) }
      assert(f.written.isEmpty)
    }
  }
  test("closed queued host prevents autosave drain and source work") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.hostOpen = false
      f.worker.execute()
      f.await()
      assertEquals(f.observed, Vector("busy", "finish"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(f.completed.isEmpty && f.draftState.canUndo && f.failures.isEmpty)
    }
  }
  test("dispatcher refusal releases captured busy and rejects retained lazy conversion work") {
    fixture { f =>
      f.dispatchNow = false
      f.dispatchFailure = true
      intercept[IllegalStateException](f.start(continueWrite = true))
      val afterRefusal = f.observed
      f.worker.execute()
      f.await()
      assertEquals(afterRefusal, Vector("busy", "finish"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("drain") && !f.observed.contains("prepare"))
      assert(f.completed.isEmpty && f.continuation.isEmpty && f.written.isEmpty)
    }
  }
  test("dispatch failure after Store admission holds busy through physical exit without stale conversion continuation") {
    fixture { f =>
      val release = CountDownLatch(1)
      f.customDispatch = Some(worker => {
        val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
        f.beforeStore = () => {
          SwingUtilities.invokeLater(() => { loop.exit(); () })
          require(release.await(5, TimeUnit.SECONDS))
        }
        worker.execute()
        require(loop.enter())
        throw IllegalStateException("running dispatch failed")
      })
      try
        intercept[IllegalStateException](f.start(continueWrite = true))
        assert(f.observed.contains("store") && !f.observed.contains("finish"))
        assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      finally release.countDown()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path).toOption.get.changes.map(_.operation), Vector(ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assertEquals(f.session.current.get.project, f.initial)
      assert(f.observed.contains("finish") && f.completed.isEmpty)
      assert(f.draftState.canUndo && f.continuation.isEmpty && f.written.isEmpty && f.failures.isEmpty)
    }
  }
  test("dispatcher primary error retains suppressed cleanup and refuses retained conversion callback") {
    fixture { f =>
      f.dispatchNow = false
      f.dispatchFailure = true
      f.finishHook = () => throw IllegalStateException("cleanup failed")
      val error = intercept[IllegalStateException](f.start())
      f.worker.execute()
      f.await()
      assertEquals(error.getMessage, "dispatch failed")
      assertEquals(error.getSuppressed.toVector.map(_.getMessage), Vector("cleanup failed"))
      assertEquals(f.observed, Vector("busy", "finish"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
    }
  }
  test("queued conversion keeps source preparation lazy until dispatch") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      assertEquals(f.observed, Vector("busy"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      f.worker.execute()
      f.await()
      assertEquals(f.requests.size, 1)
    }
  }
