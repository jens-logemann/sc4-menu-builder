package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSaveOutcome}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.{JLabel, SwingWorker, Timer}

class ManagedProjectAutosaveReceiptSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val review = "0xAAAA0001" -> entry
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add(review._1, entry)
  private val newer = draft.add("0xBBBB0002", entry)
  private val load = ManagedProjectLoad(ManagedMenuProject.empty("saved"), Path.of("unused.properties"), true, Vector.empty)
  private type Worker = SwingWorker[ManagedProjectSaveOutcome, Unit]

  for settled <- Vector(false, true) do
    test(s"matching publication is acknowledged after physical completion (settled=$settled)") {
      withController(() => ManagedProjectSaveOutcome.Published(load)) { c =>
        SwingDispatch.onEdtAndWait {
          complete(c, draft, settled)
          val result = c.drainPendingForExportWithReceiptAndAwait(draft)
          assert(result.publication.nonEmpty)
          assert(result.publication.get.load eq load)
          assert(result.publication.get.attempt.draft eq draft)
          assertEquals(result.publication.get.attempt.reviewedLocations, Vector(review))
        }
      }
    }

  for outcome <- Vector(ManagedProjectSaveOutcome.Failed("failure"), ManagedProjectSaveOutcome.Unpublished(load), ManagedProjectSaveOutcome.Rejected("stale")) do
    test(s"nonpublication cannot fall back to an earlier success ($outcome)") {
      var result = ManagedProjectSaveOutcome.Published(load)
      withController(() => result) { c =>
        SwingDispatch.onEdtAndWait {
          complete(c, draft, true)
          result = outcome
          complete(c, draft, true)
          assertEquals(c.drainPendingForExportWithReceiptAndAwait(draft).publication, None)
        }
      }
    }

  test("different pending intent preserves reviews and debounce without acknowledgement") {
    withController(() => ManagedProjectSaveOutcome.Published(load)) { c =>
      SwingDispatch.onEdtAndWait {
        complete(c, draft, true)
        c.schedule(newer, Vector(review))
        val result = c.drainPendingForExportWithReceiptAndAwait(draft)
        assertEquals(result.publication, None)
        assertEquals(result.reviewedLocations, Vector.empty)
        assert(field[Timer](c, "timer").isRunning)
        assertEquals(field[Option[MenuEditDraft]](c, "pendingDraft"), Some(newer))
        assertEquals(field[Vector[(String, MenuEntryRef)]](c, "pendingReviewedLocations"), Vector(review))
      }
    }
  }

  for revoke <- Vector("cancel", "reload", "close") do
    test(s"settled receipt is revoked by $revoke") {
      withController(() => ManagedProjectSaveOutcome.Published(load)) { c =>
        SwingDispatch.onEdtAndWait {
          complete(c, draft, true)
          revoke match
            case "cancel" => c.cancelPending()
            case "reload" => c.cancelPendingAndAwait()
            case "close" => c.close()
          assertEquals(c.drainPendingForExportWithReceiptAndAwait(draft).publication, None)
        }
      }
    }

  for sameBase <- Vector(true, false) do
    test(s"matching uses base identity and ordered operations (sameBase=$sameBase)") {
      withController(() => ManagedProjectSaveOutcome.Published(load)) { c =>
        SwingDispatch.onEdtAndWait {
          complete(c, draft, true)
          val requested = draft.copy(base = if sameBase then draft.base else MenuAssignmentIndex(Vector.empty, Vector.empty))
          assertEquals(c.drainPendingForExportWithReceiptAndAwait(requested).publication.nonEmpty, sameBase)
        }
      }
    }

  test("successive equal-intent saves have distinct physical attempt identities") {
    withController(() => ManagedProjectSaveOutcome.Published(load)) { c =>
      SwingDispatch.onEdtAndWait {
        complete(c, draft, true)
        val first = c.drainPendingForExportWithReceiptAndAwait(draft).publication.get
        complete(c, draft, true)
        val second = c.drainPendingForExportWithReceiptAndAwait(draft).publication.get
        assert(!(first.attempt eq second.attempt))
      }
    }
  }

  for observer <- Vector("cancel", "close", "schedule", "drain", "throw") do
    test(s"receipt is established before reentrant $observer observer") {
      withController(() => ManagedProjectSaveOutcome.Published(load)) { c =>
        var observed = Option.empty[ManagedAutosavePublication]
        var once = true
        field[Logger](c, "logger").addHandler(new Handler:
          override def publish(record: LogRecord): Unit =
            if once then
              once = false
              observer match
                case "cancel" => c.cancelPending()
                case "close" => c.close()
                case "schedule" => c.schedule(newer, Vector(review))
                case "drain" => observed = c.drainPendingForExportWithReceiptAndAwait(draft).publication
                case "throw" => throw IllegalStateException("observer failure")
          override def flush(): Unit = ()
          override def close(): Unit = ()
        )
        SwingDispatch.onEdtAndWait {
          complete(c, draft, true)
          val result = c.drainPendingForExportWithReceiptAndAwait(draft)
          assertEquals(result.publication.nonEmpty, observer == "throw")
          assertEquals(observed.nonEmpty, observer == "drain")
          if observer == "throw" then assertEquals(field[Option[MenuEditDraft]](c, "pendingDraft"), None)
        }
      }
    }

  for revoke <- Vector("none", "cancel", "schedule") do
    test(s"running matching save is acknowledged only while drain ownership survives ($revoke)") {
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val finished = CountDownLatch(1)
      val drained = AtomicReference[ManagedExportAutosaveDrain]()
      var thread: Thread = null
      try
        withController(() =>
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS))
          ManagedProjectSaveOutcome.Published(load)) { c =>
          SwingDispatch.onEdtAndWait(start(c, draft))
          assert(entered.await(5, TimeUnit.SECONDS))
          val revision = SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision"))
          thread = Thread(() =>
            try drained.set(c.drainPendingForExportWithReceiptAndAwait(draft))
            finally finished.countDown())
          thread.start()
          val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
          while SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision")) == revision && System.nanoTime() < deadline do
            Thread.sleep(1)
          assert(SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision")) != revision)
          SwingDispatch.onEdtAndWait {
            revoke match
              case "cancel" => c.cancelPending()
              case "schedule" => c.schedule(newer, Vector(review))
              case _ => ()
          }
          release.countDown()
          assert(finished.await(5, TimeUnit.SECONDS))
          assertEquals(drained.get().publication.nonEmpty, revoke == "none")
          if revoke == "schedule" then
            assertEquals(SwingDispatch.onEdtAndWait(field[Option[MenuEditDraft]](c, "pendingDraft")), Some(newer))
        }
      finally
        release.countDown()
        if thread != null then thread.join(5000)
    }

  test("real Session publication receipt retains exact accepted load without another Store call") {
    val root = Files.createTempDirectory("sc4-autosave-receipt")
    val session = ch.jevans.sc4menu.managed.ManagedProjectSession(() => root)
    try
      withController(() => session.saveDraftOutcome(draft, Vector(review))) { c =>
        SwingDispatch.onEdtAndWait {
          complete(c, draft, true)
          val accepted = session.current.get
          val bytes = Files.readAllBytes(accepted.path).toVector
          val result = c.drainPendingForExportWithReceiptAndAwait(draft)
          assert(result.publication.get.load eq accepted)
          assertEquals(Files.readAllBytes(accepted.path).toVector, bytes)
          assertEquals(result.publication.get.attempt.reviewedLocations, Vector(review))
        }
      }
    finally
      Files.deleteIfExists(ch.jevans.sc4menu.managed.ManagedProjectStore.defaultPath(root))
      Files.deleteIfExists(root)
  }

  test("exceptional attempt cannot expose an older successful receipt") {
    var fail = false
    withController(() =>
      if fail then throw IllegalStateException("save failure")
      else ManagedProjectSaveOutcome.Published(load)) { c =>
      SwingDispatch.onEdtAndWait {
        complete(c, draft, true)
        fail = true
        val w = start(c, draft)
        intercept[java.util.concurrent.ExecutionException](w.get(5, TimeUnit.SECONDS))
        assertEquals(c.drainPendingForExportWithReceiptAndAwait(draft).publication, None)
      }
    }
  }

  test("canceled physical attempt cannot expose an older successful receipt") {
    var held = false
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val physicalDone = CountDownLatch(1)
    try
      withController(() =>
        if held then
          entered.countDown()
          try require(release.await(5, TimeUnit.SECONDS))
          finally physicalDone.countDown()
        ManagedProjectSaveOutcome.Published(load)) { c =>
        SwingDispatch.onEdtAndWait {
          complete(c, draft, true)
          held = true
          val w = start(c, draft)
          assert(entered.await(5, TimeUnit.SECONDS))
          assert(w.cancel(false))
          release.countDown()
          assert(physicalDone.await(5, TimeUnit.SECONDS))
          assertEquals(c.drainPendingForExportWithReceiptAndAwait(draft).publication, None)
        }
      }
    finally release.countDown()
  }

  test("interrupted drain retains reviews and interrupt status without acknowledgement") {
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val drained = AtomicReference[ManagedExportAutosaveDrain]()
    val interrupted = new java.util.concurrent.atomic.AtomicBoolean()
    var thread: Thread = null
    try
      withController(() =>
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS))
        ManagedProjectSaveOutcome.Published(load)) { c =>
        SwingDispatch.onEdtAndWait {
          start(c, draft)
          c.schedule(draft, Vector(review))
        }
        assert(entered.await(5, TimeUnit.SECONDS))
        val revision = SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision"))
        thread = Thread(() =>
          try
            drained.set(c.drainPendingForExportWithReceiptAndAwait(draft))
            interrupted.set(Thread.currentThread().isInterrupted)
          finally finished.countDown())
        thread.start()
        val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
        while SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision")) == revision && System.nanoTime() < deadline do
          Thread.sleep(1)
        assert(SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision")) != revision)
        thread.interrupt()
        assert(finished.await(5, TimeUnit.SECONDS))
        assert(drained.get() != null, "Interrupted wait must return its already-drained reviews")
        assertEquals(drained.get().reviewedLocations, Vector(review))
        assertEquals(drained.get().publication, None)
        assert(interrupted.get())
        release.countDown()
      }
    finally
      release.countDown()
      if thread != null then thread.join(5000)
  }

  test("interruption during acknowledgement bridge retains already-drained reviews") {
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val edtHeld = CountDownLatch(1)
    val releaseEdt = CountDownLatch(1)
    val finished = CountDownLatch(1)
    val drained = AtomicReference[ManagedExportAutosaveDrain]()
    val interrupted = new java.util.concurrent.atomic.AtomicBoolean()
    var thread: Thread = null
    try
      withController(() =>
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS))
        ManagedProjectSaveOutcome.Published(load)) { c =>
        SwingDispatch.onEdtAndWait {
          start(c, draft)
          c.schedule(draft, Vector(review))
        }
        assert(entered.await(5, TimeUnit.SECONDS))
        val revision = SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision"))
        thread = Thread(() =>
          try
            drained.set(c.drainPendingForExportWithReceiptAndAwait(draft))
            interrupted.set(Thread.currentThread().isInterrupted)
          finally finished.countDown())
        thread.start()
        val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
        while SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision")) == revision && System.nanoTime() < deadline do
          Thread.sleep(1)
        assert(SwingDispatch.onEdtAndWait(field[Long](c, "receiptRevision")) != revision)
        javax.swing.SwingUtilities.invokeLater(() =>
          edtHeld.countDown()
          require(releaseEdt.await(5, TimeUnit.SECONDS)))
        assert(edtHeld.await(5, TimeUnit.SECONDS))
        release.countDown()
        val bridgeDeadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
        while !thread.getStackTrace.exists(_.getMethodName == "invokeAndWait") && System.nanoTime() < bridgeDeadline do
          Thread.sleep(1)
        assert(thread.getStackTrace.exists(_.getMethodName == "invokeAndWait"))
        thread.interrupt()
        assert(finished.await(5, TimeUnit.SECONDS))
        // Release before any failing assertion can enter controller.close() on EDT.
        releaseEdt.countDown()
        assert(drained.get() != null)
        assertEquals(drained.get().reviewedLocations, Vector(review))
        assertEquals(drained.get().publication, None)
        assert(interrupted.get())
      }
    finally
      release.countDown()
      releaseEdt.countDown()
      if thread != null then thread.join(5000)
  }

  private def withController(outcome: () => ManagedProjectSaveOutcome)(body: ManagedProjectAutosaveController => Unit): Unit =
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val c = ManagedProjectAutosaveController((_, _) => throw IllegalStateException("legacy save"), JLabel(), logger,
      debounceMillis = 60000, saveOutcome = Some((_, _) => outcome()))
    try body(c)
    finally c.close()

  private def complete(c: ManagedProjectAutosaveController, value: MenuEditDraft, settled: Boolean): Worker =
    val w = start(c, value)
    w.get(5, TimeUnit.SECONDS)
    if settled then
      val done = w.getClass.getDeclaredMethod("done")
      done.setAccessible(true)
      done.invoke(w)
    w

  private def start(c: ManagedProjectAutosaveController, value: MenuEditDraft): Worker =
    c.schedule(value, Vector(review))
    val start = c.getClass.getDeclaredMethods.find(_.getName.endsWith("startSaveIfIdle")).get
    start.setAccessible(true)
    start.invoke(c)
    field[Option[Worker]](c, "worker").get

  private def field[A](c: ManagedProjectAutosaveController, suffix: String): A =
    val f = c.getClass.getDeclaredFields.find(_.getName.endsWith(suffix)).get
    f.setAccessible(true)
    f.get(c).asInstanceOf[A]
