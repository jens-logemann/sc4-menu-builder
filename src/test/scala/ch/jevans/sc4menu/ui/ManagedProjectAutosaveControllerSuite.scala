package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}

import java.nio.file.Files
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.{JLabel, SwingUtilities}

class ManagedProjectAutosaveControllerSuite extends munit.FunSuite:
  private val firstEntry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
  private val secondEntry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x33333333, 0x44444444), Some(8))
  private val firstReview = "0xAAAA0001" -> firstEntry
  private val secondReview = "0xBBBB0002" -> secondEntry
  private def capturedDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add(firstReview._1, firstEntry)

  private def withPendingController(body: (ManagedProjectAutosaveController, AtomicReference[(MenuEditDraft, Vector[(String, MenuEntryRef)])]) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-managed-pending-drain")
    val saved = AtomicReference[(MenuEditDraft, Vector[(String, MenuEntryRef)])]()
    val controller = ManagedProjectAutosaveController(
      save = (draft, reviews) =>
        saved.set(draft -> reviews)
        Right(ManagedProjectLoad(ManagedMenuProject.empty("pending"), root.resolve("project.properties"), true, Vector.empty)),
      statusLabel = JLabel(),
      logger = Logger.getAnonymousLogger(),
      debounceMillis = 60000
    )
    try body(controller, saved)
    finally
      SwingDispatch.onEdtAndWait(controller.close())
      Files.deleteIfExists(root)

  test("older export drain preserves a different pending draft and all reviews") {
    withPendingController { (controller, saved) =>
      val newer = capturedDraft.add(secondReview._1, secondEntry)
      SwingDispatch.onEdtAndWait(controller.schedule(newer, Vector(firstReview, secondReview)))
      val drained = controller.drainPendingForExportAndAwait(capturedDraft)
      assertEquals(drained, Vector.empty)
      SwingDispatch.onEdtAndWait(controller.close())
      assertEquals(saved.get(), newer -> Vector(firstReview, secondReview))
    }
  }

  test("drain compares full operation intent even when reviewed entries are identical") {
    withPendingController { (controller, saved) =>
      val newer = capturedDraft.copy(operations = capturedDraft.operations :+ capturedDraft.operations.head)
      SwingDispatch.onEdtAndWait(controller.schedule(newer, Vector(firstReview)))
      assertEquals(controller.drainPendingForExportAndAwait(capturedDraft), Vector.empty)
      SwingDispatch.onEdtAndWait(controller.close())
      assertEquals(saved.get(), newer -> Vector(firstReview))
    }
  }

  test("matching captured draft drains filtered distinct reviews and cancels pending save") {
    withPendingController { (controller, saved) =>
      SwingDispatch.onEdtAndWait(controller.schedule(capturedDraft, Vector(firstReview, firstReview, secondReview)))
      assertEquals(controller.drainPendingForExportAndAwait(capturedDraft.copy()), Vector(firstReview))
      SwingDispatch.onEdtAndWait(controller.close())
      assertEquals(saved.get(), null)
    }
  }

  test("equal operations on a replacement base remain pending without comparing corpus contents") {
    withPendingController { (controller, saved) =>
      val replacement = capturedDraft.copy(base = capturedDraft.base.copy())
      SwingDispatch.onEdtAndWait(controller.schedule(replacement, Vector(firstReview)))
      assertEquals(controller.drainPendingForExportAndAwait(capturedDraft), Vector.empty)
      SwingDispatch.onEdtAndWait(controller.close())
      assertEquals(saved.get(), replacement -> Vector(firstReview))
    }
  }

  test("mismatched export drain keeps the scheduled debounce active") {
    val observed = CountDownLatch(1)
    val newer = capturedDraft.add(secondReview._1, secondEntry)
    val controller = ManagedProjectAutosaveController(
      save = (draft, reviews) =>
        require(draft == newer && reviews == Vector(secondReview))
        observed.countDown()
        Right(ManagedProjectLoad(ManagedMenuProject.empty("debounced"), java.nio.file.Path.of("unused.properties"), true, Vector.empty)),
      statusLabel = JLabel(),
      logger = Logger.getAnonymousLogger(),
      debounceMillis = 1
    )
    try
      SwingDispatch.onEdtAndWait {
        controller.schedule(newer, Vector(secondReview))
        assertEquals(controller.drainPendingForExportAndAwait(capturedDraft), Vector.empty)
      }
      assert(observed.await(5, TimeUnit.SECONDS), "Preserved draft must still autosave without another schedule")
    finally SwingDispatch.onEdtAndWait(controller.close())
  }

  test("unconditional drain still discards pending draft and reviews") {
    withPendingController { (controller, saved) =>
      SwingDispatch.onEdtAndWait(controller.schedule(capturedDraft, Vector(firstReview)))
      controller.cancelPendingAndAwait()
      SwingDispatch.onEdtAndWait(controller.close())
      assertEquals(saved.get(), null)
    }
  }

  test("a transient autosave failure keeps the draft available for shutdown retry") {
    val root = Files.createTempDirectory("sc4-managed-autosave-retry")
    val path = root.resolve("managed.properties")
    val attempts = AtomicInteger()
    val firstAttempt = CountDownLatch(1)
    val savedDraft = AtomicReference[MenuEditDraft]()
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty).add(
        "0xAAAA0001",
        MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
      )
    val load = ManagedProjectLoad(ManagedMenuProject.empty("project"), path, existed = true, Vector.empty)
    val controller =
      ManagedProjectAutosaveController(
        save = (candidate, _) =>
          if attempts.incrementAndGet() == 1 then
            firstAttempt.countDown()
            Left("synthetic transient autosave failure")
          else
            savedDraft.set(candidate)
            Right(load),
        statusLabel = JLabel(),
        logger = Logger.getLogger("ManagedProjectAutosaveControllerSuite"),
        debounceMillis = 1
      )
    try
      SwingUtilities.invokeAndWait(() => controller.schedule(draft))
      assert(firstAttempt.await(5, TimeUnit.SECONDS), "Timed out waiting for the first autosave attempt")

      controller.close()
      SwingUtilities.invokeAndWait(() => ())

      assertEquals(attempts.get(), 2)
      assertEquals(savedDraft.get(), draft)
    finally
      controller.close()
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }
