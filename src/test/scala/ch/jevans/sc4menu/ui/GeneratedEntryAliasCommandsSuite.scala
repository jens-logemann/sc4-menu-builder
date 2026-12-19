package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.*
import ch.jevans.sc4menu.menu.*
import java.awt.Toolkit
import java.nio.file.Files
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.jdk.CollectionConverters.*

class GeneratedEntryAliasCommandsSuite extends munit.FunSuite:
  private class Fixture extends GeneratedEntryAliasCommands.View[String, String]:
    val root = Files.createTempDirectory("sc4-alias-command")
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
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("parent", entry)
    var drain: () => Unit = () => ()
    var hostOpen = true
    var hostRevision = 0L
    var dispatchNow = true
    var dispatchFailure = false
    var customDispatch: Option[SwingWorker[ManagedProjectSaveOutcome, Unit] => Unit] = None
    var filters = false
    var filterHook: () => Unit = () => ()
    var finishHook: () => Unit = () => ()
    var failRefresh = false
    var failAccept = false
    var finishMessage: Option[String] = None
    var requests = Vector.empty[MainWindowRefreshRequest]
    var failures = Vector.empty[String]
    var worker: SwingWorker[ManagedProjectSaveOutcome, Unit] = null
    val done = CountDownLatch(1)
    val logger = Logger.getAnonymousLogger()
    val owner = GeneratedEntryAliasCommands[String, String](session, () => {
      require(!SwingUtilities.isEventDispatchThread)
      events.add("drain")
      drain()
    }, this, logger, Some(value =>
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
    def acceptSaved(saved: GeneratedEntryAlias, load: ManagedProjectLoad, fallback: String,
        originalCurrent: () => Boolean): Option[() => Boolean] =
      if failAccept then throw IllegalStateException("accept failed")
      require(saved == alias, "wrong alias")
      require(fallback == "fallback", "wrong fallback")
      if !originalCurrent() then None
      else
        require(session.current.exists(_ eq load), "published load identity changed")
        phase("history")
        hostRevision += 1
        phase("replacement")
        phase("fallback")
        val revision = hostRevision
        Some(() => hostOpen && hostRevision == revision)
    def treeFiltersActive: Boolean = { phase("filters"); filterHook(); filters }
    def refresh(snapshot: String, request: MainWindowRefreshRequest): Unit =
      require(snapshot == "captured", "wrong snapshot")
      requests :+= request
      phase("refresh")
      if failRefresh then throw IllegalStateException("refresh failed")
    def showFailure(message: String, title: String): Unit =
      require(title.nonEmpty)
      failures :+= message
      phase("failure")
    def start(replace: Boolean = false): Unit = SwingDispatch.onEdtAndWait {
      owner.save(GeneratedEntryAliasCommands.Input("captured", alias, draft, replace, "fallback", () => hostOpen && hostRevision == 0))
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

  test("actual alias persistence precedes ordered history replacement fallback busy and refresh") {
    fixture { f =>
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "store", "history", "replacement", "fallback", "finish", "filters", "refresh"))
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assert(f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assertEquals(f.requests.size, 1)
      assert(f.failures.isEmpty)
    }
  }
  test("captured replacement draft is persisted with generated alias") {
    fixture { f =>
      f.start(replace = true)
      f.await()
      assert(f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assert(f.session.current.get.project.changes.exists(_.operation != ManagedMenuOperation.CreateEntryAlias(f.alias)))
    }
  }
  test("Store refusal preserves bytes and finishes before warning without accepting fallback") {
    fixture { f =>
      f.refusal = Some("refused")
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "store", "finish", "failure"))
      assertEquals(f.failures, Vector("refused"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
    }
  }
  test("background exception retains cause and never enters Store") {
    fixture { f =>
      f.drain = () => throw IllegalStateException("drain failed")
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "finish", "failure"))
      assertEquals(f.failures, Vector("drain failed"))
    }
  }
  test("adoption exception settles a saved alias before its warning") {
    fixture { f =>
      f.failAccept = true
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assertEquals(f.observed.takeRight(2), Vector("finish", "failure"))
      assertEquals(f.finishMessage, Some(I18n.text("entryEdit.status.aliasSaved")))
      assertEquals(f.failures, Vector(I18n.text("managedSave.savedButLaterStepFailed", "accept failed")))
    }
  }
  test("refresh exception reports the saved alias instead of a failed save") {
    fixture { f =>
      f.failRefresh = true
      f.start()
      f.await()
      assertEquals(f.failures, Vector(I18n.text("managedSave.savedButLaterStepFailed", "refresh failed")))
      assertEquals(f.observed.takeRight(2), Vector("refresh", "failure"))
      assert(f.session.current.get.project.changes.nonEmpty)
    }
  }
  test("refresh reads active tree filters after busy completion observer") {
    fixture { f =>
      f.finishHook = () => f.filters = true
      f.start()
      f.await()
      assertEquals(f.requests.head, MainWindowRefreshRequest.managedChangesRemoved(
        ch.jevans.sc4menu.i18n.I18n.text("entryEdit.status.aliasCreated", f.alias.label),
        MainWindowMutationDelta.fromManagedOperation(ManagedMenuOperation.CreateEntryAlias(f.alias)), treeFiltersActive = true))
    }
  }
  test("queued Session replacement rejects alias persistence before autosave drain") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.session.set(f.session.current.get)
      f.worker.execute()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("drain") && !f.observed.contains("history"))
      assert(f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("Session replacement during drain rejects alias persistence") {
    fixture { f =>
      f.drain = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("store") && !f.observed.contains("history"))
      assert(f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("same-load Session replacement from success logger rejects adoption and retains durable alias") {
    fixture { f =>
      f.logger.addHandler(new Handler:
        def publish(record: LogRecord): Unit =
          if record.getMessage.startsWith("Saved generated entry alias") then f.session.set(f.session.current.get)
        def flush(): Unit = ()
        def close(): Unit = ())
      f.start()
      f.await()
      assert(f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assert(!f.observed.contains("history") && f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("ordinary draft save during drain remains compatible with captured alias intent") {
    fixture { f =>
      f.drain = () => require(f.session.saveDraft(f.draft).isRight)
      f.start()
      f.await()
      assertEquals(f.requests.size, 1)
      assert(f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assert(f.session.current.get.project.changes.exists(_.operation != ManagedMenuOperation.CreateEntryAlias(f.alias)))
    }
  }
  test("explicit managed mutation during drain rejects captured alias without erasing preceding bytes") {
    fixture { f =>
      var preceding: Option[ManagedMenuProject] = None
      f.drain = () => preceding = Some(f.session.saveLocationReviews(Vector("other" -> f.entry)).toOption.get.project)
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), preceding.toRight("missing"))
      assert(!f.observed.contains("history") && f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("physical alias save survives Session retirement before publication without stale adoption") {
    fixture { f =>
      f.afterStore = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assert(ManagedProjectStore.load(f.path).toOption.get.changes.exists(_.operation == ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assertEquals(f.session.current.get.project, f.initial)
      assert(!f.observed.contains("history") && f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("same-load Session retirement from busy completion suppresses filter and refresh continuation") {
    fixture { f =>
      f.finishHook = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assert(f.observed.contains("history") && f.observed.contains("fallback"))
      assert(!f.observed.contains("filters") && f.requests.isEmpty && f.failures.isEmpty)
      assertEquals(f.observed.count(_ == "finish"), 1)
    }
  }
  test("filter observer retirement suppresses refresh after accepted fallback") {
    fixture { f =>
      f.filterHook = () => f.hostOpen = false
      f.start()
      f.await()
      assert(f.observed.contains("filters") && f.observed.contains("fallback"))
      assert(f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("closed queued host performs no drain persistence or fallback adoption") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.hostOpen = false
      f.worker.execute()
      f.await()
      assertEquals(f.observed, Vector("busy", "finish"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("dispatcher refusal releases captured busy and rejects retained queued alias persistence") {
    fixture { f =>
      f.dispatchNow = false
      f.dispatchFailure = true
      intercept[IllegalStateException](f.start())
      val afterRefusal = f.observed
      f.worker.execute()
      f.await()
      assertEquals(afterRefusal, Vector("busy", "finish"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("drain") && f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("dispatch failure after Store admission retains busy until physical exit without obsolete fallback") {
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
      assert(ManagedProjectStore.load(f.path).toOption.get.changes.exists(_.operation == ManagedMenuOperation.CreateEntryAlias(f.alias)))
      assertEquals(f.session.current.get.project, f.initial)
      assert(f.observed.contains("finish") && !f.observed.contains("fallback"))
      assert(f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("dispatcher primary error retains suppressed cleanup and rejects retained queued alias work") {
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
  test("queued alias worker performs no IO or view adoption before dispatch") {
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
