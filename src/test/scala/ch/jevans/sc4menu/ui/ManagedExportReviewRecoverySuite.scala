package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.Files
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.JLabel
import java.util.concurrent.{CountDownLatch, TimeUnit}

class ManagedExportReviewRecoverySuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val review = "0xAAAA0001" -> entry
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add(review._1, entry)
  private val newer = draft.add("0xBBBB0002", entry)

  for change <- Vector("none", "newer-pending") do
    test(s"failed export restores reviews before observers without replacing current intent ($change)") {
      withFixture { f =>
        var observed = false
        f.logger.addHandler(new Handler:
          override def publish(record: LogRecord): Unit =
            observed = f.pendingReviews.contains(review)
          override def flush(): Unit = ()
          override def close(): Unit = ()
        )
        val save = f.prepare()
        f.storeHook = () =>
          if change == "newer-pending" then SwingDispatch.onEdtAndWait {
            f.liveDraft = newer
            f.hostCurrent = false
            f.autosave.schedule(newer)
          }
        val result = save(f.root.resolve("out.dat"))
        assert(result.nonEmpty)
        SwingDispatch.onEdtAndWait {
          assertEquals(f.pendingDraft, Some(if change == "none" then draft else newer))
          assertEquals(f.pendingReviews, Vector(review))
        }
        assert(observed, "Warning observers must see recovered intent")
      }
    }

  for change <- Vector("throw", "cancel", "workspace", "removed", "session-reset") do
    test(s"failed registration recovers only contained reviews with current ownership ($change)") {
      withFixture { f =>
        val save = f.prepare()
        f.storeHook = () =>
          SwingDispatch.onEdtAndWait {
            change match
              case "cancel" => f.autosave.cancelPending()
              case "workspace" => f.workspaceCurrent = false
              case "removed" => f.liveDraft = MenuEditDraft(MenuAssignmentIndex.Empty)
              case "session-reset" => f.session.clear()
              case _ => ()
          }
          if change == "throw" then throw IllegalStateException("store failed")
        if change == "throw" then intercept[IllegalStateException](save(f.root.resolve("out.dat")))
        else assert(save(f.root.resolve("out.dat")).nonEmpty)
        SwingDispatch.onEdtAndWait {
          assertEquals(f.pendingReviews, if change == "throw" then Vector(review) else Vector.empty)
          assertEquals(f.pendingDraft, if change == "throw" then Some(draft) else None)
        }
        assertEquals(f.stores, 1)
      }
    }

  for unpublished <- Vector(false, true) do
    test(s"durable export never restores drained reviews ($unpublished)") {
      withFixture { f =>
        f.durable = true
        val save = f.prepare()
        f.storeHook = () => if unpublished then SwingDispatch.onEdtAndWait { f.hostCurrent = false }
        assertEquals(save(f.root.resolve("out.dat")).nonEmpty, unpublished)
        SwingDispatch.onEdtAndWait {
          assertEquals(f.pendingDraft, None)
          assertEquals(f.pendingReviews, Vector.empty)
        }
        assert(Files.exists(f.path))
        assertEquals(f.stores, 1)
      }
    }

  test("close claims drained reviews and flushes once before export failure observers") {
    withFixture { f =>
      val save = f.prepare()
      var closed = false
      f.storeHook = () =>
        if !closed then
          closed = true
          f.liveDraft = newer
          f.hostCurrent = false
          SwingDispatch.onEdtAndWait(f.autosave.close())
      val result = save(f.root.resolve("out.dat"))
      assert(result.nonEmpty)
      assertEquals(f.stores, 2)
      SwingDispatch.onEdtAndWait {
        assertEquals(f.pendingDraft, Some(newer))
        assertEquals(f.pendingReviews, Vector(review))
      }
    }
  }

  test("recovery lease is single-use and cannot be claimed by another controller") {
    withFixture { f =>
      val drained = SwingDispatch.onEdtAndWait {
        f.autosave.schedule(draft, Vector(review))
        f.autosave.drainPendingForExportWithReceiptAndAwait(draft, () => Some(f.liveDraft))
      }
      val other = ManagedProjectAutosaveController((_, _) => Left("unused"), JLabel(), f.logger)
      other.restoreExportReviews(drained)
      SwingDispatch.onEdtAndWait { assertEquals(f.pendingDraft, None) }
      f.autosave.restoreExportReviews(drained)
      SwingDispatch.onEdtAndWait {
        assertEquals(f.pendingReviews, Vector(review))
        f.autosave.cancelPending()
      }
      f.autosave.restoreExportReviews(drained)
      SwingDispatch.onEdtAndWait { assertEquals(f.pendingDraft, None) }
      other.close()
    }
  }

  test("close during physical Store return defers finalization and preserves registration") {
    withFixture { f =>
      f.durable = true
      var completed = false
      val save = f.prepare()
      f.afterStore = () => SwingDispatch.onEdtAndWait {
        f.hostCurrent = false
        f.autosave.closeAfterExportSettles(() => completed = true)
        require(!completed, "Close must keep its lifetime alive until export settles")
      }
      val result = save(f.root.resolve("registered.dat"))
      assert(result.nonEmpty)
      SwingDispatch.onEdtAndWait { assert(completed) }
      assertEquals(f.stores, 1)
      val project = ManagedProjectStore.load(f.path).toOption.get
      assert(project.exportSets.exists(_.outputFileName == "registered.dat"))
      SwingDispatch.onEdtAndWait { assertEquals(f.pendingDraft, None) }
    }
  }

  for durable <- Vector(false, true) do
    test(s"matching active reviews transfer only when their autosave is undurable ($durable)") {
      withFixture { f =>
        f.durable = durable
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        f.storeHook = () =>
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS))
        SwingDispatch.onEdtAndWait(f.autosave.schedule(draft, Vector(review)))
        f.start()
        require(entered.await(5, TimeUnit.SECONDS))
        val drained = f.autosave.drainPendingForExportWithReceiptAndAwait(draft, () =>
          release.countDown()
          Some(f.liveDraft))
        assertEquals(drained.reviewedLocations, if durable then Vector.empty else Vector(review))
        f.autosave.restoreExportReviews(drained)
        SwingDispatch.onEdtAndWait {
          assertEquals(f.pendingReviews, if durable then Vector.empty else Vector(review))
          assertEquals(f.pendingDraft, if durable then None else Some(draft))
        }
      }
    }

  test("failed export queues reviews on current newer intent while its autosave is running") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val save = f.prepare()
      f.storeHook = () =>
        if f.stores == 1 then
          SwingDispatch.onEdtAndWait {
            f.liveDraft = newer
            f.hostCurrent = false
            f.autosave.schedule(newer)
            f.start()
          }
          require(entered.await(5, TimeUnit.SECONDS))
        else
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS))
      try
        val result = save(f.root.resolve("out.dat"))
        assert(result.nonEmpty)
        SwingDispatch.onEdtAndWait {
          assertEquals(f.pendingDraft, Some(newer))
          assertEquals(f.pendingReviews, Vector(review))
          f.autosave.cancelPending()
        }
      finally release.countDown()
    }
  }

  test("logging failure after durable export cannot recreate pending reviews") {
    withFixture { f =>
      f.durable = true
      f.logger.addHandler(new Handler:
        override def publish(record: LogRecord): Unit = throw IllegalStateException("observer failed")
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
      val save = f.prepare()
      intercept[IllegalStateException](save(f.root.resolve("out.dat")))
      SwingDispatch.onEdtAndWait {
        assertEquals(f.pendingDraft, None)
        assertEquals(f.pendingReviews, Vector.empty)
      }
      assertEquals(f.stores, 1)
      assert(Files.exists(f.path))
    }
  }

  test("cancel during deferred close clears pending intent before shutdown finalization") {
    withFixture { f =>
      var completions = 0
      SwingDispatch.onEdtAndWait(f.autosave.schedule(draft, Vector(review)))
      val owned = f.autosave.drainPendingForExportWithReceiptAndAwait(draft, () => Some(f.liveDraft))
      SwingDispatch.onEdtAndWait {
        f.liveDraft = newer
        f.autosave.schedule(newer)
        f.autosave.closeAfterExportSettles(() => completions += 1)
        require(completions == 0)
        f.autosave.cancelPending()
      }
      assertEquals(f.stores, 0)
      assertEquals(completions, 1)
      f.autosave.restoreExportReviews(owned)
      assertEquals(f.stores, 0)
    }
  }

  test("late drain during deferred close cannot claim the outstanding export lease") {
    withFixture { f =>
      var completions = 0
      SwingDispatch.onEdtAndWait(f.autosave.schedule(draft, Vector(review)))
      val owned = f.autosave.drainPendingForExportWithReceiptAndAwait(draft, () => Some(f.liveDraft))
      f.autosave.closeAfterExportSettles(() => completions += 1)
      val late = f.autosave.drainPendingForExportWithReceiptAndAwait(draft, () => Some(f.liveDraft))
      assertEquals(late.reviewedLocations, Vector.empty)
      assertEquals(late.recovery, None)
      assertEquals(completions, 0)
      f.autosave.restoreExportReviews(owned)
      SwingDispatch.onEdtAndWait {
        assertEquals(completions, 1)
        assertEquals(f.pendingReviews, Vector(review))
      }
      assertEquals(f.stores, 1)
    }
  }

  private class Fixture:
    val root = Files.createTempDirectory("sc4-review-recovery")
    val path = ManagedProjectStore.defaultPath(root)
    var liveDraft = draft
    var hostCurrent = true
    var workspaceCurrent = true
    var stores = 0
    var durable = false
    var afterStore: () => Unit = () => ()
    var storeHook: () => Unit = () => ()
    val session = ManagedProjectSession(() => root, store = (project, target, authority) =>
      stores += 1
      storeHook()
      val result = if durable then ManagedProjectStore.saveIfCurrent(project, target, authority) else Left("controlled failure")
      afterStore()
      result)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val autosave = ManagedProjectAutosaveController((_, _) => throw IllegalStateException("legacy"), JLabel(), logger,
      debounceMillis = 60000, saveOutcome = Some((d, reviews) => session.saveDraftOutcome(d, reviews)))
    val coordinator = ManagedExportSaveCoordinator(session,
      (d, recovery) => autosave.drainPendingForExportWithReceiptAndAwait(d, recovery), logger, _ => (),
      acknowledge = autosave.acknowledgeExportReviews,
      restore = autosave.restoreExportReviews)
    def prepare(): java.nio.file.Path => Vector[String] = SwingDispatch.onEdtAndWait {
      autosave.schedule(draft, Vector(review))
      coordinator.prepare(Some(draft), true, false, () => hostCurrent, () => if workspaceCurrent then Some(liveDraft) else None)
    }
    def pendingDraft: Option[MenuEditDraft] = field[Option[MenuEditDraft]]("pendingDraft")
    def pendingReviews: Vector[(String, MenuEntryRef)] = field[Vector[(String, MenuEntryRef)]]("pendingReviewedLocations")
    def start(): Unit = SwingDispatch.onEdtAndWait {
      val method = autosave.getClass.getDeclaredMethods.find(_.getName.endsWith("startSaveIfIdle")).get
      method.setAccessible(true)
      method.invoke(autosave)
    }
    def field[A](suffix: String): A =
      val value = autosave.getClass.getDeclaredFields.find(_.getName.endsWith(suffix)).get
      value.setAccessible(true)
      value.get(autosave).asInstanceOf[A]
    def close(): Unit =
      SwingDispatch.onEdtAndWait(autosave.cancelPending())
      autosave.close()
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()
