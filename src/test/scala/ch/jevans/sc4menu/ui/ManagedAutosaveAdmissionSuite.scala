package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSaveOutcome, ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.Logger
import javax.swing.{JLabel, SwingWorker}

class ManagedAutosaveAdmissionSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val review = "0xAAAA0001" -> entry
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add(review._1, entry)
  private val newer = draft.add("0xBBBB0002", entry)

  for change <- Vector("root", "set", "clear"); trigger <- Vector("close", "worker") do
    test(s"scheduled autosave cannot adopt replacement $change during $trigger") {
      withFixture { f =>
        SwingDispatch.onEdtAndWait {
          f.controller.schedule(draft)
          change match
            case "root" => f.root.set(f.rootB)
            case "set" => f.session.set(ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.pathA, false, Vector.empty))
            case "clear" => f.session.clear()
        }
        val before = f.session.current
        if trigger == "close" then f.controller.close()
        else SwingDispatch.onEdtAndWait {
          f.start()
          val worker = f.worker.get
          worker.get(5, TimeUnit.SECONDS)
          f.done(worker)
        }
        assertEquals(f.stores, 0)
        assertEquals(f.session.current, before)
        assert(!Files.exists(f.pathA))
        assert(!Files.exists(f.pathB))
      }
    }

  for replacement <- Vector(false, true) do
    test(s"failed autosave retry retains schedule authority (replacement=$replacement)") {
      withFixture { f =>
        f.failFirst = true
        SwingDispatch.onEdtAndWait {
          f.controller.schedule(draft, Vector(review))
          f.start()
          val worker = f.worker.get
          worker.get(5, TimeUnit.SECONDS)
          f.done(worker)
          if replacement then f.root.set(f.rootB)
        }
        f.controller.close()
        assertEquals(f.stores, if replacement then 1 else 2)
        assertEquals(f.preparations, 1)
        assert(!Files.exists(f.pathB))
        if !replacement then assert(ManagedProjectStore.load(f.pathA).toOption.get.locationReviews.nonEmpty)
      }
    }

  test("failed old attempt preserves newer pending persistence and reviews") {
    withFixture { f =>
      f.failFirst = true
      SwingDispatch.onEdtAndWait {
        f.controller.schedule(draft, Vector(review))
        f.start()
        val worker = f.worker.get
        worker.get(5, TimeUnit.SECONDS)
        f.root.set(f.rootB)
        f.controller.schedule(newer)
        f.done(worker)
      }
      f.controller.close()
      assertEquals(f.stores, 2)
      assertEquals(f.preparations, 2)
      assert(!Files.exists(f.pathA))
      val project = ManagedProjectStore.load(f.pathB).toOption.get
      assert(project.locationReviews.nonEmpty)
      assert(project.changes.nonEmpty)
    }
  }

  test("queued draft tolerates ordinary same-lifetime save and normalized root spelling") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait(f.controller.schedule(newer, Vector(review)))
      val previous = f.session.saveDraft(draft).toOption.get
      f.session.saveProject(previous.project.withLocationReviews(Vector("0xBBBB0002" -> entry), "earlier", Instant.EPOCH))
      f.root.set(f.rootA.resolve("child").resolve(".."))
      f.controller.close()
      assertEquals(f.stores, 3)
      assertEquals(f.preparations, 1)
      assert(f.session.current.exists(load => !(load eq previous) && load.project.locationReviews.nonEmpty))
      assert(f.session.current.get.project.locationReviews.exists(review => review.parentId == "0xBBBB0002" && review.reviewedAt == Instant.EPOCH))
      assert(!Files.exists(f.pathB))
    }
  }

  test("export session rotation revokes previously scheduled autosave") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait(f.controller.schedule(draft))
      val exported = f.session.saveAfterExport(f.rootA.resolve("registered.dat"), draft).toOption.get
      val bytes = Files.readAllBytes(f.pathA).toVector
      f.controller.close()
      assertEquals(f.stores, 1)
      assert(f.session.current.exists(_ eq exported))
      assertEquals(Files.readAllBytes(f.pathA).toVector, bytes)
    }
  }

  test("preparation failure cannot pair a newer draft with old persistence") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.controller.schedule(draft)
        f.rejectPreparation = true
        f.controller.schedule(newer, Vector(review))
      }
      f.controller.close()
      assertEquals(f.stores, 0)
      SwingDispatch.onEdtAndWait {
        assertEquals(f.pendingDraft, Some(newer))
        assertEquals(f.pendingReviews, Vector(review))
      }
    }
  }

  test("recovery preparation failure preserves review intent and completes deferred close") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait(f.controller.schedule(draft, Vector(review)))
      val drained = f.controller.drainPendingForExportWithReceiptAndAwait(draft, () => Some(draft))
      var completed = false
      f.controller.closeAfterExportSettles(() => completed = true)
      f.rejectPreparation = true
      f.controller.restoreExportReviews(drained)
      SwingDispatch.onEdtAndWait {
        assert(completed)
        assertEquals(f.pendingDraft, Some(draft))
        assertEquals(f.pendingReviews, Vector(review))
      }
      assertEquals(f.stores, 0)
    }
  }

  private class Fixture:
    val rootA = Files.createTempDirectory("sc4-autosave-admission-a")
    val rootB = Files.createTempDirectory("sc4-autosave-admission-b")
    val root = AtomicReference[Path](rootA)
    val pathA = ManagedProjectStore.defaultPath(rootA)
    val pathB = ManagedProjectStore.defaultPath(rootB)
    var stores = 0
    var preparations = 0
    var failFirst = false
    var rejectPreparation = false
    val session = ManagedProjectSession(() => root.get(), store = (project, path, authority) =>
      stores += 1
      if failFirst && stores == 1 then Left("controlled failure") else ManagedProjectStore.saveIfCurrent(project, path, authority))
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val controller = ManagedProjectAutosaveController((d, reviews) => session.saveDraft(d, reviews), JLabel(), logger,
      debounceMillis = 60000, saveOutcome = Some((d, reviews) => session.saveDraftOutcome(d, reviews)),
      prepareSave = Some(d =>
        preparations += 1
        if rejectPreparation then throw IllegalStateException("controlled preparation failure")
        session.prepareDraftSave(d)))
    type Worker = SwingWorker[ManagedProjectSaveOutcome, Unit]
    def field[A](suffix: String): A =
      val field = controller.getClass.getDeclaredFields.find(_.getName.endsWith(suffix)).get
      field.setAccessible(true)
      field.get(controller).asInstanceOf[A]
    def worker: Option[Worker] = field("worker")
    def pendingDraft: Option[MenuEditDraft] = field("pendingDraft")
    def pendingReviews: Vector[(String, MenuEntryRef)] = field("pendingReviewedLocations")
    def start(): Unit =
      val method = controller.getClass.getDeclaredMethods.find(_.getName.endsWith("startSaveIfIdle")).get
      method.setAccessible(true)
      method.invoke(controller)
    def done(worker: Worker): Unit =
      val method = worker.getClass.getDeclaredMethod("done")
      method.setAccessible(true)
      method.invoke(worker)
    def close(): Unit =
      SwingDispatch.onEdtAndWait(controller.cancelPending())
      controller.close()
      Files.deleteIfExists(pathA)
      Files.deleteIfExists(pathB)
      Files.deleteIfExists(rootA)
      Files.deleteIfExists(rootB)

  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()
