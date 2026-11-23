package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedProjectSaveOutcome, ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.{JLabel, SwingUtilities}

class ManagedSnapshotReloadSaveSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val review = "0xAAAA0001" -> entry
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add(review._1, entry)
  private val newer = draft.add("0xBBBB0002", entry)

  for change <- Vector("root", "clear", "newer-draft", "closed") do
    test(s"reload prepared before dispatch cannot adopt $change") {
      withFixture { f =>
        val request = f.prepare()
        SwingDispatch.onEdtAndWait {
          change match
            case "root" => f.root.set(f.b)
            case "clear" => f.session.clear()
            case "newer-draft" => f.liveDraft = newer; f.autosave.schedule(newer, Vector(review))
            case "closed" => f.hostOpen = false
        }
        val result = request.save()
        assert(!result.physicallySaved)
        assertEquals(f.stores, 0)
        f.settle(request, result)
        assertEquals(f.saved, 0)
        assertEquals(f.failed, 0)
        SwingDispatch.onEdtAndWait { assert(f.pendingDraft.nonEmpty) }
      }
    }

  test("changed origin root before preparation cannot legitimize the old workspace draft") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait(f.autosave.schedule(draft))
      f.root.set(f.b)
      val request = f.prepare(schedule = false)
      assert(!request.save().physicallySaved)
      assertEquals(f.stores, 0)
      assert(!Files.exists(f.pathB))
    }
  }

  for reviews <- Vector(Vector.empty, Vector(review)); success <- Vector(false, true) do
    test(s"current reload preserves normal settlement and draft recovery (reviews=${reviews.size}, success=$success)") {
      withFixture { f =>
        f.durable = success
        val request = f.prepare(reviews)
        val result = request.save()
        f.settle(request, result)
        assertEquals(f.saved, if success then 1 else 0)
        assertEquals(f.failed, if success then 0 else 1)
        assertEquals(f.stores, 1)
        SwingDispatch.onEdtAndWait {
          assertEquals(f.pendingDraft, if success then None else Some(draft))
          assertEquals(f.pendingReviews, if success then Vector.empty else reviews)
        }
      }
    }

  for success <- Vector(false, true) do
    test(s"close during physical Store return retains zero-review lifetime and completes once (success=$success)") {
      withFixture { f =>
        f.durable = success
        val request = f.prepare(Vector.empty)
        f.afterStore = () => if f.stores == 1 then SwingDispatch.onEdtAndWait {
          f.hostOpen = false
          f.autosave.closeAfterExportSettles(() => f.closed += 1)
          require(f.closed == 0)
        }
        val result = request.save()
        SwingDispatch.onEdtAndWait { assertEquals(f.closed, 1) }
        assertEquals(f.stores, if success then 1 else 2)
        f.settle(request, result)
        assertEquals(f.saved, 0)
        assertEquals(f.failed, 0)
        if success then assert(Files.exists(f.pathA))
        else SwingDispatch.onEdtAndWait { assertEquals(f.pendingDraft, Some(draft)) }
      }
    }

  test("failure merges reviews into newer pending intent without replacing its draft") {
    withFixture { f =>
      val request = f.prepare(Vector(review))
      f.beforeStore = () => SwingDispatch.onEdtAndWait {
        f.liveDraft = newer
        f.autosave.schedule(newer)
      }
      val result = request.save()
      f.settle(request, result)
      SwingDispatch.onEdtAndWait {
        assertEquals(f.pendingDraft, Some(newer))
        assertEquals(f.pendingReviews, Vector(review))
      }
      assertEquals(f.saved, 0)
      assertEquals(f.failed, 0)
    }
  }

  test("reload cannot revoke another export's outstanding recovery ownership") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait(f.autosave.schedule(draft, Vector(review)))
      val exportedReviews = f.autosave.drainPendingForExportWithReceiptAndAwait(draft, () => Some(f.liveDraft))
      val request = f.prepare(schedule = false)
      assert(!request.save().physicallySaved)
      assertEquals(f.stores, 0)
      f.autosave.restoreExportReviews(exportedReviews)
      SwingDispatch.onEdtAndWait { assertEquals(f.pendingReviews, Vector(review)) }
    }
  }

  for success <- Vector(false, true) do
    test(s"reporting observer revocation prevents stale reload continuation (success=$success)") {
      withFixture { f =>
        f.durable = success
        val request = f.prepare(Vector(review))
        val result = request.save()
        var sawRecovery = success
        f.logger.addHandler(new Handler:
          override def publish(record: LogRecord): Unit =
            if !success then sawRecovery = f.pendingReviews.contains(review)
            f.session.clear()
          override def flush(): Unit = ()
          override def close(): Unit = ()
        )
        f.settle(request, result)
        assert(sawRecovery)
        assertEquals(f.saved, 0)
        assertEquals(f.failed, 0)
        assertEquals(f.stores, 1)
      }
    }

  test("busy completion revocation prevents mode reset and snapshot reload") {
    withFixture { f =>
      f.durable = true
      val request = f.prepare()
      val result = request.save()
      SwingDispatch.onEdtAndWait {
        request.settle(result)(beforeReload = () => f.hostOpen = false,
          onSaved = _ => f.saved += 1, onFailure = _ => f.failed += 1)
      }
      assertEquals(f.saved, 0)
      assertEquals(f.failed, 0)
    }
  }

  test("logging exception after physical success cannot recreate pending draft") {
    withFixture { f =>
      f.durable = true
      val request = f.prepare(Vector(review))
      val result = request.save()
      f.logger.addHandler(new Handler:
        override def publish(record: LogRecord): Unit = throw IllegalStateException("observer failure")
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
      intercept[IllegalStateException](f.settle(request, result))
      assertEquals(f.stores, 1)
      SwingDispatch.onEdtAndWait { assertEquals(f.pendingDraft, None) }
    }
  }

  test("newer pending draft and failed active reviews survive the matching wait") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      f.beforeStore = () =>
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS))
      SwingDispatch.onEdtAndWait {
        f.autosave.schedule(draft, Vector(review))
        f.start()
      }
      require(entered.await(5, TimeUnit.SECONDS))
      val request = f.prepare(schedule = false)
      f.recoveryHook = () =>
        f.liveDraft = newer
        f.autosave.schedule(newer)
        release.countDown()
      try
        val result = request.save()
        assert(!result.physicallySaved)
        assertEquals(f.stores, 1)
        SwingDispatch.onEdtAndWait {
          assertEquals(f.pendingDraft, Some(newer))
          assertEquals(f.pendingReviews, Vector(review))
        }
      finally release.countDown()
    }
  }

  test("different pending intent refuses reload admission even when the host predicate remains true") {
    withFixture { f =>
      val request = f.prepare()
      SwingDispatch.onEdtAndWait(f.autosave.schedule(newer, Vector(review)))
      val result = request.save()
      assert(!result.physicallySaved)
      assertEquals(f.stores, 0)
      SwingDispatch.onEdtAndWait {
        assertEquals(f.pendingDraft, Some(newer))
        assertEquals(f.pendingReviews, Vector(review))
      }
    }
  }

  test("interrupted second drain cannot release the first save's shutdown lease") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait(f.autosave.schedule(draft, Vector(review)))
      val owned = f.autosave.drainPendingForExportWithReceiptAndAwait(draft, () => Some(draft))
      f.autosave.closeAfterExportSettles(() => f.closed += 1)
      val held = CountDownLatch(1)
      val release = CountDownLatch(1)
      val started = CountDownLatch(1)
      val interrupted = new java.util.concurrent.atomic.AtomicBoolean()
      SwingUtilities.invokeLater(() =>
        held.countDown()
        require(release.await(5, TimeUnit.SECONDS)))
      require(held.await(5, TimeUnit.SECONDS))
      val second = Thread(() =>
        started.countDown()
        try
          f.autosave.drainPendingForExportWithReceiptAndAwait(draft, () => Some(draft))
          ()
        catch case _: InterruptedException => interrupted.set(true))
      second.start()
      require(started.await(5, TimeUnit.SECONDS))
      second.interrupt()
      second.join(5000)
      release.countDown()
      assert(!second.isAlive)
      assert(interrupted.get())
      SwingDispatch.onEdtAndWait { assertEquals(f.closed, 0) }
      f.autosave.restoreExportReviews(owned)
      SwingDispatch.onEdtAndWait { assertEquals(f.closed, 1) }
    }
  }

  test("throwing active autosave retains reload lifetime through subsequent physical Store") {
    withFixture { f =>
      f.durable = true
      f.throwFirst = true
      SwingDispatch.onEdtAndWait {
        f.autosave.schedule(draft)
        f.start()
      }
      val request = f.prepare(schedule = false)
      f.afterStore = () => if f.stores == 2 then SwingDispatch.onEdtAndWait {
        f.hostOpen = false
        f.autosave.closeAfterExportSettles(() => f.closed += 1)
        require(f.closed == 0)
      }
      val result = request.save()
      assert(result.physicallySaved)
      SwingDispatch.onEdtAndWait { assertEquals(f.closed, 1) }
      assertEquals(f.stores, 2)
    }
  }

  for success <- Vector(false, true) do
    test(s"reload waits for matching active autosave and retains ordinary save behavior (success=$success)") {
      withFixture { f =>
        f.durable = success
        val entered = CountDownLatch(1)
        val release = CountDownLatch(1)
        f.beforeStore = () =>
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS))
        SwingDispatch.onEdtAndWait {
          f.autosave.schedule(draft, Vector(review))
          f.start()
        }
        require(entered.await(5, TimeUnit.SECONDS))
        val request = f.prepare(schedule = false)
        f.recoveryHook = () => release.countDown()
        try
          val result = request.save()
          assertEquals(result.physicallySaved, success)
          assertEquals(f.stores, 2)
          if success then assert(ManagedProjectStore.load(f.pathA).toOption.get.locationReviews.nonEmpty)
          else SwingDispatch.onEdtAndWait { assertEquals(f.pendingReviews, Vector(review)) }
        finally release.countDown()
      }
    }

  private class Fixture:
    val a = Files.createTempDirectory("sc4-reload-a")
    val b = Files.createTempDirectory("sc4-reload-b")
    val pathA = ManagedProjectStore.defaultPath(a)
    val pathB = ManagedProjectStore.defaultPath(b)
    val root = AtomicReference[Path](a)
    var liveDraft = draft
    var hostOpen = true
    var durable = false
    var throwFirst = false
    var stores = 0
    var saved = 0
    var failed = 0
    var closed = 0
    var beforeStore: () => Unit = () => ()
    var afterStore: () => Unit = () => ()
    var recoveryHook: () => Unit = () => ()
    val session = ManagedProjectSession(() => root.get(), store = (project, path, authority) =>
      stores += 1
      if throwFirst && stores == 1 then throw IllegalStateException("controlled active save failure")
      beforeStore()
      val result = if durable then ManagedProjectStore.saveIfCurrent(project, path, authority) else Left("controlled failure")
      afterStore()
      result)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val autosave = ManagedProjectAutosaveController((d, reviews) => session.saveDraft(d, reviews), JLabel(), logger,
      debounceMillis = 60000, prepareSave = Some(d => session.prepareDraftSave(d)))
    def prepare(reviews: Vector[(String, MenuEntryRef)] = Vector.empty, schedule: Boolean = true): ManagedSnapshotReloadSave =
      SwingDispatch.onEdtAndWait {
        if schedule then autosave.schedule(draft, reviews)
        ManagedSnapshotReloadSave.prepare(session, autosave, draft,
          () => hostOpen && root.get() == a && liveDraft.operations == draft.operations,
          () =>
            recoveryHook()
            if root.get() == a then Some(liveDraft) else None,
          logger)
      }
    def settle(request: ManagedSnapshotReloadSave, result: ManagedProjectSaveOutcome): Unit = SwingDispatch.onEdtAndWait {
      request.settle(result)(() => (), _ => saved += 1, _ => failed += 1)
    }
    def field[A](suffix: String): A =
      val field = autosave.getClass.getDeclaredFields.find(_.getName.endsWith(suffix)).get
      field.setAccessible(true)
      field.get(autosave).asInstanceOf[A]
    def pendingDraft: Option[MenuEditDraft] = field("pendingDraft")
    def pendingReviews: Vector[(String, MenuEntryRef)] = field("pendingReviewedLocations")
    def start(): Unit =
      val method = autosave.getClass.getDeclaredMethods.find(_.getName.endsWith("startSaveIfIdle")).get
      method.setAccessible(true)
      method.invoke(autosave)
    def cleanup(): Unit =
      SwingDispatch.onEdtAndWait(autosave.cancelPending())
      autosave.close()
      Files.deleteIfExists(pathA)
      Files.deleteIfExists(pathB)
      Files.deleteIfExists(a)
      Files.deleteIfExists(b)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.cleanup()
