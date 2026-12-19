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

class GeneratedMenuButtonCommandsSuite extends munit.FunSuite:
  private class Fixture extends GeneratedMenuButtonCommands.View[String]:
    val root = Files.createTempDirectory("sc4-button-command")
    val path = ManagedProjectStore.defaultPath(root)
    val initial = ManagedMenuProject.empty(ManagedProjectStore.projectIdFor(root))
    val events = ConcurrentLinkedQueue[String]()
    var beforeStore: () => Unit = () => ()
    var afterStore: () => Unit = () => ()
    var storeFailure: Option[String] = None
    var storeThrow = false
    var outputRoot = root
    val session = ManagedProjectSession(() => outputRoot, store = (project, target, authority) =>
      require(!SwingUtilities.isEventDispatchThread)
      events.add("store")
      beforeStore()
      if storeThrow then throw IllegalStateException("store failed")
      storeFailure match
        case Some(message) => Left(message)
        case None =>
          val result = ManagedProjectStore.saveIfCurrent(project, target, authority)
          afterStore()
          result)
    assert(ManagedProjectStore.save(initial, path).isRight)
    session.set(ManagedProjectLoad(initial, path, true, Vector.empty))
    val button = GeneratedMenuButton(0x12345678,
      GeneratedMenuButtonSpec("Button", "description", 0x01020304, 12, Vector(1, 2, 3)))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
    var hostRevision = 0L
    var hostOpen = true
    var hostHook: () => Unit = () => ()
    val input = GeneratedMenuButtonCommands.Input("captured", button, draft, false, Some("selected"),
      () => { hostHook(); hostOpen && hostRevision == 0 })
    var drain: () => Unit = () => ()
    var dispatchNow = true
    var dispatchFailure = false
    var customDispatch: Option[SwingWorker[ManagedProjectSaveOutcome, Unit] => Unit] = None
    var finishHook: () => Unit = () => ()
    var refreshHook: () => Unit = () => ()
    var failRefresh = false
    var failAccept = false
    var finishMessage: Option[String] = None
    var callbackThrow = false
    var requests = Vector.empty[MainWindowRefreshRequest]
    var failures = Vector.empty[String]
    var callbacks = Vector.empty[Boolean]
    var workers = Vector.empty[SwingWorker[ManagedProjectSaveOutcome, Unit]]
    val done = ConcurrentLinkedQueue[CountDownLatch]()
    val logger = Logger.getAnonymousLogger()
    val owner = GeneratedMenuButtonCommands[String](session, () => {
      require(!SwingUtilities.isEventDispatchThread)
      events.add("drain")
      drain()
    }, this, logger, Some(worker =>
      val settled = CountDownLatch(1)
      done.add(settled)
      workers :+= worker
      worker.addPropertyChangeListener(event =>
        if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then settled.countDown())
      customDispatch match
        case Some(dispatch) => dispatch(worker)
        case None => if dispatchNow then worker.execute()
      if dispatchFailure then throw IllegalStateException("dispatch failed")))
    def phase(name: String): Unit = { require(SwingUtilities.isEventDispatchThread); events.add(name); () }
    def beginCreate(message: String): Option[String] => Unit =
      require(message.nonEmpty)
      phase("busy")
      done => { require(done.forall(_.nonEmpty)); finishMessage = done; phase("finish"); finishHook() }
    def acceptSaved(load: ManagedProjectLoad, originalCurrent: () => Boolean): Option[() => Boolean] =
      if failAccept then throw IllegalStateException("accept failed")
      if !originalCurrent() || !session.isCurrentLoad(load) then None
      else
        phase("history")
        hostRevision += 1
        phase("replacement")
        val revision = hostRevision
        Some(() => hostOpen && hostRevision == revision)
    def refresh(snapshot: String, request: MainWindowRefreshRequest): Unit =
      require(snapshot == "captured")
      requests :+= request
      phase("refresh")
      refreshHook()
      if failRefresh then throw IllegalStateException("refresh failed")
    def showFailure(message: String, title: String): Unit =
      require(title.nonEmpty)
      failures :+= message
      phase("failure")
    def start(order: Boolean = false): Unit = SwingDispatch.onEdtAndWait {
      if order then owner.saveOrder(input, success => {
        callbacks :+= success
        phase(s"callback:$success")
        if callbackThrow && success then throw IllegalStateException("callback failed")
      })
      else owner.create(input)
    }
    def await(): Unit =
      done.iterator().asScala.foreach(latch => assert(latch.await(5, TimeUnit.SECONDS)))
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

  test("create drains and durably saves off EDT before history replacement busy and captured refresh") {
    fixture { f =>
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "store", "history", "replacement", "finish", "refresh"))
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assert(f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
      assertEquals(f.requests.head.selectTreeParentId, Some("selected"))
      assertEquals(f.requests.head.expandTreeParentId, Some("0x01020304"))
      assert(f.callbacks.isEmpty)
    }
  }
  test("order creates no busy operation and refreshes before successful callback") {
    fixture { f =>
      f.start(order = true)
      f.await()
      assertEquals(f.observed, Vector("drain", "store", "history", "replacement", "refresh", "callback:true"))
      assertEquals(f.requests.head.selectTreeParentId, Some(f.button.buttonIdHex))
      assertEquals(f.callbacks, Vector(true))
    }
  }
  for order <- Vector(false, true) do
    test(s"store refusal keeps prior bytes and history before failure presentation (order=$order)") {
      fixture { f =>
        f.storeFailure = Some("refused")
        f.start(order)
        f.await()
        assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
        assertEquals(f.failures, Vector("refused"))
        assert(f.requests.isEmpty && !f.observed.contains("history"))
        assertEquals(f.callbacks, if order then Vector(false) else Vector.empty)
        assertEquals(f.observed.takeRight(2),
          if order then Vector("failure", "callback:false") else Vector("finish", "failure"))
      }
    }
  test("thrown drain prevents persistence and reports cause on EDT") {
    fixture { f =>
      f.drain = () => throw IllegalStateException("drain failed")
      f.start()
      f.await()
      assertEquals(f.observed, Vector("busy", "drain", "finish", "failure"))
      assertEquals(f.failures, Vector("drain failed"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
    }
  }
  test("throwing create refresh reports a saved button instead of a failed save") {
    fixture { f =>
      val logged = ConcurrentLinkedQueue[String]()
      f.logger.addHandler(new Handler:
        override def publish(record: LogRecord): Unit = { logged.add(record.getMessage); () }
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
      f.failRefresh = true
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assertEquals(f.failures, Vector(I18n.text("managedSave.savedButLaterStepFailed", "refresh failed")))
      assertEquals(f.observed.takeRight(3), Vector("finish", "refresh", "failure"))
      assert(!logged.iterator().asScala.exists(_.contains("was not saved")))
    }
  }
  test("throwing adoption settles a saved button before its warning") {
    fixture { f =>
      f.failAccept = true
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), f.session.current.map(_.project).toRight("missing"))
      assertEquals(f.observed.takeRight(2), Vector("finish", "failure"))
      assertEquals(f.finishMessage, Some(I18n.text("generatedButton.status.saved")))
      assertEquals(f.failures, Vector(I18n.text("managedSave.savedButLaterStepFailed", "accept failed")))
    }
  }
  test("throwing order refresh still completes the durable order successfully") {
    fixture { f =>
      f.failRefresh = true
      f.start(order = true)
      f.await()
      assert(f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
      assertEquals(f.observed.takeRight(3), Vector("refresh", "callback:true", "failure"))
      assertEquals(f.callbacks, Vector(true))
      assertEquals(f.failures, Vector(I18n.text("managedSave.savedButLaterStepFailed", "refresh failed")))
    }
  }
  test("throwing order refresh and callback report both failures in order") {
    fixture { f =>
      f.failRefresh = true
      f.callbackThrow = true
      f.start(order = true)
      f.await()
      assertEquals(f.observed.takeRight(5), Vector("refresh", "callback:true", "failure", "failure", "callback:false"))
      assertEquals(f.failures, Vector("refresh failed", "callback failed").map(I18n.text("managedSave.savedButLaterStepFailed", _)))
    }
  }
  test("throwing successful order callback reports the saved order and a subsequent failure callback") {
    fixture { f =>
      f.callbackThrow = true
      f.start(order = true)
      f.await()
      assertEquals(f.callbacks, Vector(true, false))
      assertEquals(f.failures, Vector(I18n.text("managedSave.savedButLaterStepFailed", "callback failed")))
    }
  }
  test("queued work retains captured inputs and has no early persistence or completion") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      assertEquals(f.observed, Vector("busy"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      f.workers.head.execute()
      f.await()
      assert(f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
    }
  }
  test("independent queued commands retain separate workers and create busy handles") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.start(order = true)
      assertEquals(f.workers.size, 2)
      assertEquals(f.observed, Vector("busy"))
      f.workers.head.execute()
      assert(f.done.peek().await(5, TimeUnit.SECONDS))
      f.workers(1).execute()
      f.await()
      assertEquals(f.observed.count(_ == "drain"), 1)
      assertEquals(f.observed.count(_ == "store"), 1)
      assertEquals(f.observed.count(_ == "history"), 1)
      assert(f.callbacks.isEmpty)
    }
  }
  test("store exception preserves prior bytes and reports the failed command") {
    fixture { f =>
      f.storeThrow = true
      f.start(order = true)
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(f.failures.exists(_.contains("store failed")))
      assertEquals(f.callbacks, Vector(false))
    }
  }
  test("queued Session replacement rejects the captured button before drain and save") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.session.clear()
      f.workers.head.execute()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("drain") && !f.observed.contains("history"))
      assert(f.requests.isEmpty)
    }
  }
  test("Session replacement during drain rejects old button without entering Store") {
    fixture { f =>
      f.drain = () => f.session.clear()
      f.start()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("store") && !f.observed.contains("history"))
    }
  }
  test("Session replacement after durable save suppresses old completion while retaining committed bytes") {
    fixture { f =>
      f.dispatchNow = false
      f.start(order = true)
      f.hostHook = () => if f.workers.head.isDone then f.session.clear()
      f.workers.head.execute()
      f.await()
      assert(ManagedProjectStore.load(f.path).toOption.get.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
      assertEquals(f.session.current, None)
      assert(!f.observed.contains("history") && !f.observed.contains("replacement"))
      assert(f.requests.isEmpty && f.callbacks.isEmpty)
    }
  }
  test("same-load Session replacement after durable save suppresses completion while retaining committed bytes") {
    fixture { f =>
      f.dispatchNow = false
      f.start(order = true)
      var replaced = false
      var published: Option[ManagedProjectLoad] = None
      f.hostHook = () => if f.workers.head.isDone && !replaced then
        replaced = true
        published = f.session.current
        f.session.set(published.get)
      f.workers.head.execute()
      f.await()
      assert(replaced)
      assert(ManagedProjectStore.load(f.path).toOption.get.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
      assert(f.session.current.get eq published.get)
      assert(!f.observed.contains("history") && !f.observed.contains("replacement"))
      assert(f.requests.isEmpty && f.callbacks.isEmpty)
    }
  }
  test("same-load Session replacement from busy completion suppresses the remaining owned continuation") {
    fixture { f =>
      f.finishHook = () => f.session.set(f.session.current.get)
      f.start()
      f.await()
      assert(ManagedProjectStore.load(f.path).toOption.get.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
      assert(f.observed.contains("history") && f.observed.contains("replacement") && f.observed.contains("finish"))
      assert(f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("queued output-root turnover rejects captured button without creating replacement output") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.outputRoot = f.root.resolve("replacement")
      f.workers.head.execute()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!Files.exists(f.outputRoot))
      assert(!f.observed.contains("drain") && f.requests.isEmpty)
    }
  }
  test("preceding ordinary draft save preserves generated-button origin and uses its current project") {
    fixture { f =>
      f.drain = () => require(f.session.saveDraft(f.draft).isRight)
      f.start(order = true)
      f.await()
      assertEquals(f.callbacks, Vector(true))
      assertEquals(f.hostRevision, 1L)
      assert(f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
    }
  }
  test("explicit project mutation during drain rejects generated button") {
    fixture { f =>
      f.drain = () => require(f.session.saveProject(f.initial).isRight)
      f.start()
      f.await()
      assert(!f.session.current.get.project.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
      assert(f.requests.isEmpty && !f.observed.contains("history"))
    }
  }
  test("physical save retained after host publication loss is not accepted or reported as ordinary failure") {
    fixture { f =>
      f.afterStore = () => SwingDispatch.onEdtAndWait { f.hostRevision += 1 }
      f.start()
      f.await()
      assert(ManagedProjectStore.load(f.path).toOption.get.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
      assertEquals(f.session.current.get.project, f.initial)
      assert(f.requests.isEmpty && f.failures.isEmpty && !f.observed.contains("history"))
    }
  }
  test("busy completion reentrancy blocks refresh after owned revision acceptance") {
    fixture { f =>
      f.finishHook = () => f.hostRevision += 1
      f.start()
      f.await()
      assertEquals(f.hostRevision, 2L)
      assert(f.requests.isEmpty && f.failures.isEmpty)
    }
  }
  test("refresh reentrancy blocks order continuation after owned revision acceptance") {
    fixture { f =>
      f.refreshHook = () => f.hostOpen = false
      f.start(order = true)
      f.await()
      assert(f.requests.nonEmpty && f.callbacks.isEmpty && f.failures.isEmpty)
    }
  }
  test("closed host with queued work prevents drain persistence and dialog completion") {
    fixture { f =>
      f.dispatchNow = false
      f.start()
      f.hostOpen = false
      f.workers.head.execute()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assertEquals(f.observed, Vector("busy", "finish"))
      assert(f.failures.isEmpty)
    }
  }
  test("success logger turnover prevents owned history acceptance and refresh") {
    fixture { f =>
      val handler = new Handler:
        def publish(record: LogRecord): Unit =
          if record.getMessage.startsWith("Saved generated submenu") then f.session.clear()
        def flush(): Unit = ()
        def close(): Unit = ()
      f.logger.addHandler(handler)
      f.start()
      f.await()
      assertEquals(f.session.current, None)
      assert(!f.observed.contains("history") && f.requests.isEmpty && f.failures.isEmpty)
      assert(ManagedProjectStore.load(f.path).toOption.get.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
    }
  }
  test("dispatcher refusal releases captured create busy without admitting late queued persistence") {
    fixture { f =>
      f.dispatchNow = false
      f.dispatchFailure = true
      intercept[IllegalStateException](f.start())
      val afterRefusal = f.observed
      f.workers.head.execute()
      f.await()
      assertEquals(afterRefusal, Vector("busy", "finish"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(!f.observed.contains("drain") && f.requests.isEmpty)
    }
  }
  test("order dispatcher refusal cannot later save or invoke completion from retained queued callback") {
    fixture { f =>
      f.dispatchNow = false
      f.dispatchFailure = true
      intercept[IllegalStateException](f.start(order = true))
      f.workers.head.execute()
      f.await()
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assert(f.callbacks.isEmpty && f.requests.isEmpty && !f.observed.contains("drain"))
    }
  }
  test("dispatch failure after physical save starts holds busy through exit and preserves bytes without continuation") {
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
      assert(f.observed.contains("finish"))
      assert(ManagedProjectStore.load(f.path).toOption.get.changes.exists(_.operation == ManagedMenuOperation.CreateButton(f.button)))
      assertEquals(f.session.current.get.project, f.initial)
      assert(f.requests.isEmpty && f.callbacks.isEmpty && f.failures.isEmpty)
    }
  }
  test("dispatcher primary error retains cleanup failure as suppressed and late queued work stays rejected") {
    fixture { f =>
      f.dispatchNow = false
      f.dispatchFailure = true
      f.finishHook = () => throw IllegalStateException("cleanup failed")
      val error = intercept[IllegalStateException](f.start())
      f.workers.head.execute()
      f.await()
      assertEquals(error.getMessage, "dispatch failed")
      assertEquals(error.getSuppressed.toVector.map(_.getMessage), Vector("cleanup failed"))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.initial))
      assertEquals(f.observed, Vector("busy", "finish"))
    }
  }
