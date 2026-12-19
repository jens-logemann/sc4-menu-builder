package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.Files
import java.time.{Clock, Instant, ZoneId, ZoneOffset}
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.{JLabel, SwingUtilities, SwingWorker}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicReference

class ManagedExportSaveCoordinatorSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val review = "0xAAAA0001" -> entry
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add(review._1, entry)
  private val newer = draft.add("0xBBBB0002", entry)

  for interval <- Vector("before-drain", "during-drain", "construction", "Store", "after-publication") do
    test(s"revoked host intent cannot settle export ($interval)") {
      withFixture { f =>
        val save = f.prepare()
        interval match
          case "before-drain" => f.current = false
          case "during-drain" => f.drainHook = () => SwingDispatch.onEdtAndWait { f.current = false }
          case "construction" => f.clockHook = () => SwingDispatch.onEdtAndWait { f.current = false }
          case "Store" => f.storeHook = () => SwingDispatch.onEdtAndWait { f.current = false }
          case "after-publication" => f.observe(() => SwingDispatch.onEdtAndWait { f.current = false })
        val warnings = save(f.root.resolve("out.dat"))
        assertEquals(f.accepted, 0)
        assertEquals(f.stores, if Set("Store", "after-publication")(interval) then 1 else 0)
        assertEquals(f.session.current.nonEmpty, interval == "after-publication")
        assertEquals(warnings.nonEmpty, interval != "after-publication")
        assertEquals(f.drains, if interval == "before-drain" then 0 else 1)
      }
    }

  test("ordinary export saves off EDT and settles once on EDT") {
    withFixture { f =>
      assertEquals(f.prepare()(f.root.resolve("out.dat")), Vector.empty)
      assertEquals(f.stores, 1)
      assertEquals(f.accepted, 1)
    }
  }

  for boundary <- Vector("acceptance", "session") do
    test(s"an export save that reached the disk is never reported as unsaved ($boundary)") {
      withFixture { f =>
        val error = IllegalStateException("acceptance failed")
        val replacement = ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.path, false, Vector.empty)
        if boundary == "acceptance" then f.onAccepted = () => throw error
        else f.storeHook = () => SwingDispatch.onEdtAndWait(f.session.set(replacement))
        val warnings = f.prepare()(f.root.resolve("out.dat"))
        val expected =
          if boundary == "acceptance" then ManagedSaveFollowUpFailure.message(error)
          else
            val saved = ManagedProjectLoad(ManagedMenuProject.empty("saved"), f.path, true, Vector.empty)
            ManagedSaveFollowUpFailure.unapplied(ch.jevans.sc4menu.managed.ManagedProjectSaveOutcome.Unpublished(saved)).get
        assertEquals(warnings, Vector(expected))
        assert(ManagedProjectStore.load(f.path).toOption.exists(_.changes.nonEmpty))
      }
    }

  test("session replacement after Store suppresses publication and settlement") {
    withFixture { f =>
      val save = f.prepare()
      val replacement = ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.path, false, Vector.empty)
      f.storeHook = () => SwingDispatch.onEdtAndWait(f.session.set(replacement))
      assert(save(f.root.resolve("out.dat")).nonEmpty)
      assertEquals(f.session.current, Some(replacement))
      assertEquals(f.accepted, 0)
    }
  }

  test("replacement after successful publication does not clear newer host state") {
    withFixture { f =>
      val save = f.prepare()
      val replacement = ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.path, false, Vector.empty)
      f.observe(() => SwingDispatch.onEdtAndWait(f.session.set(replacement)))
      assertEquals(save(f.root.resolve("out.dat")), Vector.empty)
      assertEquals(f.session.current, Some(replacement))
      assertEquals(f.accepted, 0)
    }
  }

  for settled <- Vector(false, true) do
    test(s"actual autosave successor is admitted even when completion preceded drain (settled=$settled)") {
      withFixture { f =>
        val autosave = ManagedProjectAutosaveController((_, _) => throw IllegalStateException("legacy"), JLabel(), f.logger,
          debounceMillis = 60000, saveOutcome = Some((d, reviews) => f.session.saveDraftOutcome(d, reviews)))
        try
          val save = f.prepare()
          SwingDispatch.onEdtAndWait {
            autosave.schedule(draft, Vector(review))
            val start = autosave.getClass.getDeclaredMethods.find(_.getName.endsWith("startSaveIfIdle")).get
            start.setAccessible(true)
            start.invoke(autosave)
            val field = autosave.getClass.getDeclaredFields.find(_.getName.endsWith("worker")).get
            field.setAccessible(true)
            val worker = field.get(autosave).asInstanceOf[Option[SwingWorker[?, ?]]].get
            worker.get(5, TimeUnit.SECONDS)
            if settled then
              val done = worker.getClass.getDeclaredMethod("done")
              done.setAccessible(true)
              done.invoke(worker)
          }
          f.drainResult = d => autosave.drainPendingForExportWithReceiptAndAwait(d)
          assertEquals(save(f.root.resolve("out.dat")), Vector.empty)
          assertEquals(f.stores, 2)
          assertEquals(f.accepted, 1)
          assert(f.session.current.get.project.locationReviews.nonEmpty)
        finally autosave.close()
      }
    }

  test("newer pending draft and reviews survive an actual matching autosave wait") {
    withFixture { f =>
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val finished = CountDownLatch(1)
      val warnings = AtomicReference[Vector[String]]()
      var thread: Thread = null
      f.storeHook = () =>
        entered.countDown()
        require(release.await(5, TimeUnit.SECONDS))
      val autosave = ManagedProjectAutosaveController((_, _) => throw IllegalStateException("legacy"), JLabel(), f.logger,
        debounceMillis = 60000, saveOutcome = Some((d, reviews) => f.session.saveDraftOutcome(d, reviews)))
      def field[A](suffix: String): A =
        val member = autosave.getClass.getDeclaredFields.find(_.getName.endsWith(suffix)).get
        member.setAccessible(true)
        member.get(autosave).asInstanceOf[A]
      try
        val save = f.prepare()
        f.drainResult = d => autosave.drainPendingForExportWithReceiptAndAwait(d)
        val running = SwingDispatch.onEdtAndWait {
          autosave.schedule(draft, Vector(review))
          val start = autosave.getClass.getDeclaredMethods.find(_.getName.endsWith("startSaveIfIdle")).get
          start.setAccessible(true)
          start.invoke(autosave)
          field[Option[SwingWorker[?, ?]]]("worker").get
        }
        if !entered.await(5, TimeUnit.SECONDS) then fail(s"Autosave did not enter Store: ${running.get(5, TimeUnit.SECONDS)}")
        val revision = SwingDispatch.onEdtAndWait(field[Long]("receiptRevision"))
        thread = Thread(() =>
          try warnings.set(save(f.root.resolve("out.dat")))
          finally finished.countDown())
        thread.start()
        val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
        while SwingDispatch.onEdtAndWait(field[Long]("receiptRevision")) == revision && System.nanoTime() < deadline do
          Thread.sleep(1)
        assert(SwingDispatch.onEdtAndWait(field[Long]("receiptRevision")) != revision)
        SwingDispatch.onEdtAndWait {
          f.current = false
          autosave.schedule(newer, Vector(review))
        }
        release.countDown()
        assert(finished.await(5, TimeUnit.SECONDS))
        assert(warnings.get().nonEmpty)
        assertEquals(f.stores, 1)
        assertEquals(f.accepted, 0)
        SwingDispatch.onEdtAndWait {
          assertEquals(field[Option[MenuEditDraft]]("pendingDraft"), Some(newer))
          assertEquals(field[Vector[(String, MenuEntryRef)]]("pendingReviewedLocations"), Vector(review))
        }
      finally
        release.countDown()
        if thread != null then thread.join(5000)
        SwingDispatch.onEdtAndWait(autosave.cancelPending())
        autosave.close()
    }
  }

  private class Fixture:
    val root = Files.createTempDirectory("sc4-export-coordinator")
    val path = ManagedProjectStore.defaultPath(root)
    var current = true
    var stores = 0
    var drains = 0
    var accepted = 0
    var onAccepted: () => Unit = () => ()
    var clockHook: () => Unit = () => ()
    var storeHook: () => Unit = () => ()
    var drainHook: () => Unit = () => ()
    var drainResult: MenuEditDraft => ManagedExportAutosaveDrain = _ => ManagedExportAutosaveDrain(Vector(review), None)
    val clock = new Clock:
      override def getZone: ZoneId = ZoneOffset.UTC
      override def withZone(zone: ZoneId): Clock = this
      override def instant(): Instant =
        clockHook()
        Instant.EPOCH
    val session = ManagedProjectSession(() => root, clock = clock, store = (project, target, authority) =>
      assert(!SwingUtilities.isEventDispatchThread)
      stores += 1
      val result = ManagedProjectStore.saveIfCurrent(project, target, authority)
      storeHook()
      result)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val coordinator = ManagedExportSaveCoordinator(session,
      (d, _) => { drains += 1; drainHook(); drainResult(d) }, logger,
      onAccepted = load =>
        assert(SwingUtilities.isEventDispatchThread)
        assert(session.current.exists(_ eq load))
        accepted += 1
        onAccepted())
    def prepare(): java.nio.file.Path => Vector[String] = SwingDispatch.onEdtAndWait {
      coordinator.prepare(Some(draft), true, false, () => current)
    }
    def observe(action: () => Unit): Unit =
      logger.addHandler(new Handler:
        override def publish(record: LogRecord): Unit = action()
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
    def close(): Unit =
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()
