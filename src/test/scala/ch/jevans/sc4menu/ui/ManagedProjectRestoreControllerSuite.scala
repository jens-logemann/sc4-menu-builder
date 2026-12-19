package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.*
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft}
import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import javax.swing.{SwingUtilities, SwingWorker}

class ManagedProjectRestoreControllerSuite extends munit.FunSuite:
  test("capture precedes preceding autosave; accepted history settles on EDT after durable restore") {
    fixture { f =>
      f.drain = () =>
        require(!SwingUtilities.isEventDispatchThread)
        require(f.session.saveDraft(MenuEditDraft(MenuAssignmentIndex.Empty)).isRight)
      f.start()
      f.finish()
      assertEquals(f.accepted.get(), 1)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.project))
      assertEquals(f.failures.get(), 0)
      assert(f.logs.isEmpty, "an applied restore needs no extra log entry")
    }
  }

  for boundary <- Vector("host", "session", "close", "retire") do
    test(s"queued $boundary turnover never writes or accepts old history") {
      fixture { f =>
        f.start(dispatch = false)
        SwingDispatch.onEdtAndWait {
          boundary match
            case "host" => f.current = false
            case "session" => f.session.clear()
            case "close" => f.open = false; f.owner.retire()
            case "retire" => f.owner.retire()
        }
        f.worker.execute()
        f.finish()
        assertEquals(f.drains.get(), 0)
        assertEquals(f.accepted.get(), 0)
        assertEquals(ManagedProjectStore.load(f.path), Right(f.project))
      }
    }

  test("host turnover during autosave drain prevents restore persistence and history acceptance") {
    fixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      f.drain = () => { entered.countDown(); require(release.await(5, TimeUnit.SECONDS)) }
      try
        f.start()
        assert(entered.await(5, TimeUnit.SECONDS))
        SwingDispatch.onEdtAndWait { f.current = false }
      finally release.countDown()
      f.finish()
      assertEquals(f.accepted.get(), 0)
      assertEquals(f.failures.get(), 0)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.project))
    }
  }

  test("current failed drain reports failure without accepting history") {
    fixture { f =>
      f.drain = () => throw IllegalStateException("drain failed")
      f.start()
      f.finish()
      assertEquals(f.accepted.get(), 0)
      assertEquals(f.failures.get(), 1)
      assertEquals(f.received, Vector(ManagedProjectRestoreFailure.NotSaved("drain failed") -> true))
      assertEquals(ManagedProjectStore.load(f.path), Right(f.project))
    }
  }

  for boundary <- Vector("unchanged", "draft successor", "close", "retire", "session") do
    test(s"acceptance failure after a durable restore is never reported as unsaved ($boundary)") {
      fixture { f =>
        val error = IllegalStateException("acceptance failed")
        f.onAccept = () =>
          boundary match
            case "draft successor" => f.current = false
            case "close" => f.open = false
            case "retire" => f.owner.retire()
            case "session" => f.session.clear()
            case _ => ()
          throw error
        val restored = f.project.copy(exportSets = Vector(ManagedExportSet("restored", "Restored", "restored.dat", Vector.empty)))
        f.start(target = restored)
        f.finish()
        val presentable = boundary == "unchanged" || boundary == "draft successor"
        assertEquals(f.received, Vector(ManagedProjectRestoreFailure.AfterSave(error) -> presentable))
        assertEquals(ManagedProjectStore.load(f.path).map(_.exportSets.exists(_.id == "restored")), Right(true))
      }
    }

  for boundary <- Vector("host", "close", "retire") do
    test(s"a restore saved before $boundary turnover is logged exactly once") {
      fixture { f =>
        f.afterStore = () => SwingDispatch.onEdtAndWait {
          boundary match
            case "host" => f.current = false
            case "close" => f.open = false
            case "retire" => f.owner.retire()
        }
        f.start(target = f.restored)
        f.finish()
        assertEquals(f.accepted.get(), 0)
        assertEquals(f.received, Vector.empty)
        assertEquals(ManagedProjectStore.load(f.path).map(_.exportSets.exists(_.id == "restored")), Right(true))
        assertEquals(f.logs.size, 1)
        assert(f.logs.peek().getMessage.contains(f.path.toString))
      }
    }

  test("a published restore retired before it is applied is logged once") {
    fixture { f =>
      // The first check after the store runs inside publication, so this retirement is queued before the result.
      f.afterStore = () => f.currentHook = () =>
        f.currentHook = () => ()
        SwingUtilities.invokeLater(() => f.owner.retire())
      f.start(target = f.restored)
      f.finish()
      assert(f.session.current.exists(_.project.exportSets.exists(_.id == "restored")), "publication must come first")
      assertEquals(f.accepted.get(), 0)
      assertEquals(f.logs.size, 1)
      assertEquals(ManagedProjectStore.load(f.path).map(_.exportSets.exists(_.id == "restored")), Right(true))
    }
  }

  test("a throwing failure handler cannot turn a saved restore into an unsaved one") {
    fixture { f =>
      f.onAccept = () => throw IllegalStateException("acceptance failed")
      f.failHandlerOnce = true
      f.start()
      f.finish()
      assertEquals(f.received.size, 2)
      assert(f.received.forall(_._1.isInstanceOf[ManagedProjectRestoreFailure.AfterSave]))
    }
  }

  test("restore failures distinguish unsaved outcomes from saved ones") {
    val load = ManagedProjectLoad(ManagedMenuProject.empty("restore"), java.nio.file.Path.of("project"), true, Vector.empty)
    val error = IllegalStateException("publish failed")
    import ManagedProjectRestoreFailure.*
    assertEquals(ManagedProjectRestoreFailure.from(ManagedProjectSaveOutcome.Failed("refused")), Some(NotSaved("refused")))
    assertEquals(ManagedProjectRestoreFailure.from(ManagedProjectSaveOutcome.Rejected("stale")), Some(NotSaved("stale")))
    assertEquals(ManagedProjectRestoreFailure.from(ManagedProjectSaveOutcome.PublicationFailed(load, error)), Some(AfterSave(error)))
    assert(ManagedProjectRestoreFailure.from(ManagedProjectSaveOutcome.Unpublished(load)).exists(_.isInstanceOf[AfterSave]))
    assertEquals(ManagedProjectRestoreFailure.from(ManagedProjectSaveOutcome.Published(load)), None)
    assertEquals(NotSaved("refused").userMessage(message => s"not saved: $message"), "not saved: refused")
    assertEquals(AfterSave(error).userMessage(_ => fail("saved outcome used the unsaved text")), ManagedSaveFollowUpFailure.message(error))
  }

  for boundary <- Vector("unchanged", "host", "autosave", "explicit", "clear") do
    test(s"strict action captured before modal dispatch retains origin ($boundary)") {
      fixture { f =>
        val action = SwingDispatch.onEdtAndWait {
          val captured = f.owner.prepare(f.project, "repair", () => f.current,
            (_, _) => f.accepted.incrementAndGet(), (_, guard) => if guard() then f.failures.incrementAndGet())
          boundary match
            case "host" => f.current = false
            case "autosave" => require(f.session.saveDraft(MenuEditDraft(MenuAssignmentIndex.Empty)).isRight)
            case "explicit" => require(f.session.saveProject(f.project).isRight)
            case "clear" => f.session.clear()
            case _ => ()
          captured
        }
        val admitted = SwingDispatch.onEdtAndWait(action())
        assertEquals(admitted, boundary == "unchanged")
        if admitted then f.finish()
        assertEquals(f.accepted.get(), if admitted then 1 else 0)
        assertEquals(f.drains.get(), if admitted then 1 else 0)
        assertEquals(f.failures.get(), 0)
      }
    }

  test("accepted repair receipt rejects host turnover inside its observer") {
    fixture { f =>
      SwingDispatch.onEdtAndWait {
        val action = f.owner.prepare(f.project, "repair", () => f.current,
          (_, guard) =>
            require(guard())
            f.current = false
            if guard() then f.accepted.incrementAndGet(),
          (_, guard) => if guard() then f.failures.incrementAndGet())
        require(action())
      }
      f.finish()
      assertEquals(f.accepted.get(), 0)
      assertEquals(f.failures.get(), 0)
      assertEquals(ManagedProjectStore.load(f.path), Right(f.project))
    }
  }

  private final class Fixture:
    val root = Files.createTempDirectory("sc4-restore-owner")
    val path = ManagedProjectStore.defaultPath(root)
    val project = ManagedMenuProject.empty(ManagedProjectStore.projectIdFor(root))
    @volatile var afterStore: () => Unit = () => ()
    @volatile var currentHook: () => Unit = () => ()
    val session = ManagedProjectSession(() => root, store = (project, target, authority) =>
      val result = ManagedProjectStore.saveIfCurrent(project, target, authority)
      afterStore()
      result)
    val logs = java.util.concurrent.ConcurrentLinkedQueue[java.util.logging.LogRecord]()
    val logger = java.util.logging.Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    logger.addHandler(new java.util.logging.Handler:
      override def publish(record: java.util.logging.LogRecord): Unit = { logs.add(record); () }
      override def flush(): Unit = ()
      override def close(): Unit = ())
    def restored = project.copy(exportSets = Vector(ManagedExportSet("restored", "Restored", "restored.dat", Vector.empty)))
    assert(ManagedProjectStore.save(project, path).isRight)
    session.set(ManagedProjectLoad(project, path, true, Vector.empty))
    var open = true
    var current = true
    var drain: () => Unit = () => ()
    var onAccept: () => Unit = () => ()
    var failHandlerOnce = false
    var received = Vector.empty[(ManagedProjectRestoreFailure, Boolean)]
    val drains = AtomicInteger()
    val accepted = AtomicInteger()
    val failures = AtomicInteger()
    val done = CountDownLatch(1)
    var dispatchNow = true
    var worker: SwingWorker[ManagedProjectSaveOutcome, Unit] = null
    val busy = MainWindowBusySlot(_ =>
      val operation = new MainWindowBusyOperation(null, 0L)
      val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      field.setAccessible(true)
      field.setBoolean(operation, true)
      operation)
    val owner = ManagedProjectRestoreController(session, () => { drains.incrementAndGet(); drain() }, busy,
      () => open, logger, Some(value =>
        worker = value
        value.addPropertyChangeListener(event =>
          if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
        if dispatchNow then value.execute()))
    def start(dispatch: Boolean = true, target: ManagedMenuProject = project): Unit = SwingDispatch.onEdtAndWait {
      dispatchNow = dispatch
      require(owner.start(target, "restore", () => { currentHook(); current },
        (_, _) => { require(SwingUtilities.isEventDispatchThread); accepted.incrementAndGet(); onAccept() },
        (failure, guard) =>
          received :+= failure -> guard()
          if failHandlerOnce then
            failHandlerOnce = false
            throw IllegalStateException("handler failed")
          if guard() then failures.incrementAndGet()))
    }
    def finish(): Unit =
      val completed = done.await(5, TimeUnit.SECONDS)
      if !completed then
        import scala.jdk.CollectionConverters.*
        Thread.getAllStackTraces.asScala.filter((thread, _) => thread.getName.contains("AWT") || thread.getName.contains("SwingWorker")).foreach((thread, stack) =>
          println(s"RESTORE THREAD ${thread.getName}: ${stack.mkString("; ")}"))
      assert(completed, s"restore completion did not dispatch; isDone=${worker.isDone}")
      SwingDispatch.onEdtAndWait(require(!busy.isActive))
    def close(): Unit =
      SwingDispatch.onEdtAndWait { open = false; owner.retire() }
      Files.deleteIfExists(path)
      Files.delete(root)

  private def fixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()
