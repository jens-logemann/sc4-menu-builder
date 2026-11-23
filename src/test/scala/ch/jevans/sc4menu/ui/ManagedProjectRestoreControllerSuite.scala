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
      assertEquals(ManagedProjectStore.load(f.path), Right(f.project))
    }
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
    val session = ManagedProjectSession(() => root)
    assert(ManagedProjectStore.save(project, path).isRight)
    session.set(ManagedProjectLoad(project, path, true, Vector.empty))
    var open = true
    var current = true
    var drain: () => Unit = () => ()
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
      () => open, Some(value =>
        worker = value
        value.addPropertyChangeListener(event =>
          if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
        if dispatchNow then value.execute()))
    def start(dispatch: Boolean = true): Unit = SwingDispatch.onEdtAndWait {
      dispatchNow = dispatch
      require(owner.start(project, "restore", () => current,
        (_, _) => { require(SwingUtilities.isEventDispatchThread); accepted.incrementAndGet() },
        (_, guard) => if guard() then failures.incrementAndGet()))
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
