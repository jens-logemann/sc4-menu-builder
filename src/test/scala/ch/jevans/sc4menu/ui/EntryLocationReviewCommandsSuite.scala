package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.*
import ch.jevans.sc4menu.menu.*
import java.awt.Toolkit
import java.nio.file.Files
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class EntryLocationReviewCommandsSuite extends munit.FunSuite:
  private class Fixture extends EntryLocationReviewCommands.View[String]:
    val root = Files.createTempDirectory("sc4-location-command")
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
    val targets = Vector("menu" -> entry)
    val draftState = EntryDraftState()
    val initialDraft = MenuEditDraft(MenuAssignmentIndex.Empty)
    val edited = initialDraft.add("menu", entry)
    draftState.applyChange(initialDraft, edited)
    var current: Option[String] = Some("current")
    var applied: Option[String] = None
    var previous: Option[ManagedMenuProject] = None
    var failures = Vector.empty[String]
    var finished = Vector.empty[String]
    var drain: () => Unit = () => ()
    var hostOpen = true
    var windowOpen = true
    var rowsHook: () => Unit = () => ()
    var hostHook: () => Unit = () => ()
    var finishHook: () => Unit = () => ()
    var historyHook: () => Unit = () => ()
    var dispatchNow = true
    var dispatchFailure = false
    var customDispatch: Option[SwingWorker[ManagedLocationReviewSaveOutcome, Unit] => Unit] = None
    var worker: SwingWorker[ManagedLocationReviewSaveOutcome, Unit] = null
    val done = CountDownLatch(1)
    val owner = EntryLocationReviewCommands[String](session, () => {
      require(!SwingUtilities.isEventDispatchThread)
      events.add("drain")
      drain()
    }, draftState, this, Logger.getAnonymousLogger(), Some(value =>
      worker = value
      value.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
      customDispatch match
        case Some(dispatch) => dispatch(value)
        case None => if dispatchNow then value.execute()
      if dispatchFailure then throw IllegalStateException("dispatch failed")))
    def phase(name: String): Unit = { require(SwingUtilities.isEventDispatchThread); events.add(name); () }
    def isOpen: Boolean = windowOpen
    def currentSnapshot: Option[String] = { phase("snapshot"); current }
    def begin(message: String): Option[String] => Unit =
      require(message == "busy")
      phase("busy")
      message => { finished ++= message; phase("finish"); finishHook() }
    var applyHook: () => Unit = () => ()
    def applyLoad(snapshot: String, load: ManagedProjectLoad, originalCurrent: () => Boolean): Option[() => Boolean] =
      if !originalCurrent() then None
      else
        applied = Some(snapshot)
        session.set(load)
        val workspaceCurrent = session.captureWorkspaceCurrentness()
        val current = () => hostOpen && workspaceCurrent() && session.isCurrentLoad(load)
        phase("apply")
        applyHook()
        Some(current)
    def recordHistory(value: Option[ManagedMenuProject]): Unit =
      previous = value
      phase("history")
      historyHook()
    def refreshRows(): Unit = { require(!draftState.canUndo); phase("rows"); rowsHook() }
    def showFailure(message: String, title: String): Unit =
      require(title.nonEmpty)
      failures :+= message
      phase("failure")
    def start(intent: ManagedLocationReviewIntent = ManagedLocationReviewIntent.Mark): Unit = SwingDispatch.onEdtAndWait {
      owner.save(EntryLocationReviewCommands.Input("captured", intent, targets, "busy", count => s"success:$count", () => { hostHook(); hostOpen }))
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

  test("Mark persists before live-snapshot load history local reset busy finish and row refresh") {
    fixture { f =>
      val epoch = f.draftState.revision
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "store", "snapshot", "apply", "history", "finish", "rows"))
      assertEquals(f.applied, Some("current"))
      assertEquals(f.previous, Some(f.initial))
      assertEquals(f.finished, Vector("success:1"))
      assertEquals(f.draftState.revision, epoch)
      assert(f.draftState.draft.contains(f.edited) && !f.draftState.canUndo)
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assertEquals(f.session.current.get.project.locationReviews.size, 1)
    }
  }
  test("Clear records actual previous review project and persists empty review markers") {
    fixture { f =>
      val before = f.session.saveLocationReviews(f.targets).toOption.get.project
      f.events.clear()
      f.start(ManagedLocationReviewIntent.Clear)
      f.await()
      assertEquals(f.previous, Some(before))
      assertEquals(f.session.current.get.project.locationReviews, Vector.empty)
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assertEquals(f.finished, Vector("success:1"))
    }
  }
  test("Store refusal preserves bytes and local history before finish and warning") {
    fixture { f =>
      f.refusal = Some("refused")
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "store", "finish", "failure"))
      assertEquals(f.failures, Vector("refused"))
      assert(f.applied.isEmpty && f.previous.isEmpty && f.draftState.canUndo)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
    }
  }
  for (step, closed) <- Vector("apply" -> false, "history" -> false, "rows" -> false, "apply" -> true) do
    test(s"a failure at $step after the review was saved is reported as saved (closed=$closed)") {
      fixture { f =>
        val error = IllegalStateException(s"$step failed")
        val hook = () =>
          f.hostOpen = false
          if closed then f.windowOpen = false
          throw error
        step match
          case "apply" => f.applyHook = hook
          case "history" => f.historyHook = hook
          case "rows" => f.rowsHook = hook
        f.start()
        f.await()
        val message = ManagedSaveFollowUpFailure.message(error)
        assertEquals(f.failures, Option.when(!closed)(message).toVector)
        assertEquals(f.finished, if closed then Vector.empty else if step == "rows" then Vector("success:1") else Vector(message))
        assertEquals(ManagedProjectStore.load(f.path).map(_.locationReviews.size), Right(1))
      }
    }
  test("a review saved to disk but not published is reported as saved") {
    fixture { f =>
      val error = IllegalStateException("publication failed")
      f.afterStore = () => f.hostHook = () => { f.hostHook = () => (); throw error }
      f.start()
      f.await()
      assertEquals(f.failures, Vector(ManagedSaveFollowUpFailure.message(error)))
      assertEquals(ManagedProjectStore.load(f.path).map(_.locationReviews.size), Right(1))
    }
  }
  test("thrown background drain reports ExecutionException cause without save or history settlement") {
    fixture { f =>
      f.drain = () => throw IllegalStateException("drain failed")
      f.start()
      f.await()
      assertEquals(f.failures, Vector("drain failed"))
      assertEquals(f.observed, Vector("busy", "drain", "finish", "failure"))
      assert(f.draftState.canUndo)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
    }
  }
  test("missing current snapshot falls back to captured snapshot only at completion") {
    fixture { f =>
      f.drain = () => SwingDispatch.onEdtAndWait { f.current = None }
      f.start()
      f.await()
      assertEquals(f.applied, Some("captured"))
    }
  }
  test("completion reads replacement snapshot after background work instead of capturing live supplier") {
    fixture { f =>
      f.drain = () => SwingDispatch.onEdtAndWait { f.current = Some("replacement") }
      f.start()
      f.await()
      assertEquals(f.applied, Some("replacement"))
    }
  }
  test("queued Session replacement rejects review persistence and preserves replacement history") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      val replacement = f.session.current.get
      f.session.set(replacement)
      f.worker.execute()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(f.session.current.get eq replacement)
      assert(!f.observed.contains("drain") && !f.observed.contains("history"))
      assert(f.draftState.canUndo && f.failures.isEmpty)
    }
  }
  test("Session replacement during drain rejects review persistence") {
    fixture { f =>
      f.drain = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("store") && !f.observed.contains("history"))
      assert(f.draftState.canUndo && f.failures.isEmpty)
    }
  }
  test("ordinary draft save during drain remains compatible and supplies actual previous project") {
    fixture { f =>
      var preceding: Option[ManagedMenuProject] = None
      f.drain = () => preceding = Some(f.session.saveDraft(f.edited).toOption.get.project)
      f.start()
      f.await()
      assertEquals(f.previous, preceding)
      assertEquals(f.session.current.get.project.locationReviews.size, 1)
      assertEquals(f.finished, Vector("success:1"))
    }
  }
  test("explicit managed mutation during drain rejects review intent without discarding its saved bytes") {
    fixture { f =>
      var preceding: Option[ManagedMenuProject] = None
      f.drain = () => preceding = Some(f.session.saveLocationReviews(Vector("other" -> f.entry)).toOption.get.project)
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), preceding.toRight("missing"))
      assert(f.applied.isEmpty && f.draftState.canUndo && f.failures.isEmpty)
      assert(f.finished.isEmpty)
    }
  }
  test("physical save survives Session turnover before publication without stale adoption or warning") {
    fixture { f =>
      f.afterStore = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path).toOption.get.locationReviews.size, 1)
      assertEquals(f.session.current.get.project, f.initial)
      assert(f.applied.isEmpty && f.previous.isEmpty && f.draftState.canUndo)
      assert(f.failures.isEmpty && f.finished.isEmpty)
    }
  }
  test("same-load replacement before done rejects adoption while preserving published bytes") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      var replaced = false
      f.hostHook = () => if f.worker.isDone && !replaced then
        replaced = true
        f.session.set(f.session.current.get)
      f.worker.execute()
      f.await()
      assert(replaced)
      assertEquals(ManagedProjectStore.load(f.path).toOption.get.locationReviews.size, 1)
      assert(f.applied.isEmpty && f.previous.isEmpty && f.draftState.canUndo)
      assert(f.failures.isEmpty && f.finished.isEmpty)
    }
  }
  test("owned load installation cannot adopt same-load replacement from its effects") {
    fixture { f =>
      f.applyHook = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assert(f.applied.nonEmpty)
      assert(f.previous.isEmpty && f.draftState.canUndo)
      assert(f.finished.isEmpty && !f.observed.contains("rows"))
    }
  }
  test("history reentrancy retires continuation before local undo is cleared") {
    fixture { f =>
      f.historyHook = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assertEquals(f.previous, Some(f.initial))
      assert(f.draftState.canUndo && f.finished.isEmpty)
      assert(!f.observed.contains("rows"))
    }
  }
  test("busy completion reentrancy retires continuation before row refresh") {
    fixture { f =>
      f.finishHook = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assertEquals(f.finished, Vector("success:1"))
      assert(!f.draftState.canUndo && !f.observed.contains("rows"))
    }
  }
  test("closed queued host performs no drain save adoption or stale warning") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.hostOpen = false
      f.worker.execute()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assertEquals(f.observed, Vector("busy", "finish"))
      assert(f.draftState.canUndo && f.failures.isEmpty && f.finished.isEmpty)
    }
  }
  test("dispatcher refusal releases captured busy and rejects retained queued review work") {
    fixture { f =>
      f.dispatchNow = false
      f.dispatchFailure = true
      intercept[IllegalStateException](f.start())
      val afterRefusal = f.observed
      f.worker.execute()
      f.await()
      assertEquals(afterRefusal, Vector("busy", "finish"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("drain") && f.applied.isEmpty)
      assert(f.draftState.canUndo && f.finished.isEmpty && f.failures.isEmpty)
    }
  }
  test("dispatch failure after Store admission retains busy until physical exit without obsolete adoption") {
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
        intercept[IllegalStateException](f.start())
        assert(f.observed.contains("store") && !f.observed.contains("finish"))
        assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      finally release.countDown()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path).toOption.get.locationReviews.size, 1)
      assertEquals(f.session.current.get.project, f.initial)
      assert(f.observed.contains("finish") && f.applied.isEmpty)
      assert(f.draftState.canUndo && f.failures.isEmpty && f.finished.isEmpty)
    }
  }
  test("dispatcher primary error retains cleanup failure and rejects late queued persistence") {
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
  test("queued worker leaves local state and bytes untouched until actual dispatch") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      assertEquals(f.observed, Vector("busy"))
      assert(f.draftState.canUndo && f.applied.isEmpty)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      f.worker.execute()
      f.await()
      assertEquals(f.finished, Vector("success:1"))
    }
  }
