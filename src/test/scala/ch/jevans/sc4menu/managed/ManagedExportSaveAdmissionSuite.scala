package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.{Files, Path}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

class ManagedExportSaveAdmissionSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
  private val newer = draft.add("0xBBBB0002", entry)

  for change <- Vector("set", "clear", "root", "non-draft-save", "newer-draft", "equal-load-set", "second-successor", "wrong-publication-root") do
    test(s"captured export cannot adopt $change") {
      withFixture { f =>
        val request = f.session.captureExportSaveRequest(draft, true, false)
        val acknowledgement = change match
          case "set" =>
            f.session.set(ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.pathA, false, Vector.empty))
            None
          case "clear" => f.session.clear(); None
          case "root" => f.root.set(f.rootB); None
          case "non-draft-save" => Some(f.session.saveProject(ManagedMenuProject.empty("newer")).toOption.get)
          case "newer-draft" => Some(f.session.saveDraft(newer).toOption.get)
          case "equal-load-set" =>
            val saved = f.session.saveDraft(draft).toOption.get
            f.session.set(saved)
            Some(saved)
          case "second-successor" =>
            f.session.saveDraft(draft)
            Some(f.session.saveDraft(draft).toOption.get)
          case "wrong-publication-root" =>
            f.root.set(f.rootB)
            val saved = f.session.saveDraft(draft).toOption.get
            f.root.set(f.rootA)
            Some(saved)
        val current = f.session.current
        val stores = f.stores.get()
        val bytesA = f.bytes(f.pathA)
        val bytesB = f.bytes(f.pathB)
        val result = f.session.saveCapturedAfterExport(request, f.rootA.resolve("out.dat"), acknowledgedLoad = acknowledgement)
        assert(result.isLeft)
        assertEquals(f.session.current, current)
        assertEquals(f.stores.get(), stores)
        assertEquals(f.bytes(f.pathA), bytesA)
        assertEquals(f.bytes(f.pathB), bytesB)
      }
    }

  for replace <- Vector(true, false); preserve <- Vector(true, false) do
    test(s"one matching draft successor retains ordinary export semantics ($replace, $preserve)") {
      withFixture { f =>
        f.session.saveDraft(draft)
        val request = f.session.captureExportSaveRequest(draft, replace, preserve)
        val review = "0xAAAA0001" -> entry
        val successor = f.session.saveDraft(draft, Vector(review)).toOption.get
        val result = f.session.saveCapturedAfterExport(request, f.rootA.resolve("custom.dat"), acknowledgedLoad = Some(successor)).toOption.get
        assertEquals(result.path, f.pathA)
        assertEquals(result.project.draftOverlay.nonEmpty, preserve)
        assert(result.project.locationReviews.nonEmpty)
        assert(result.project.exportSets.exists(_.outputFileName == "custom.dat"))
        assert(f.session.saveCapturedAfterExport(request, f.rootA.resolve("custom.dat"), acknowledgedLoad = Some(result)).isLeft)
      }
    }

  test("unchanged capture saves once and publishes through caller settlement") {
    withFixture { f =>
      val request = f.session.captureExportSaveRequest(draft, true, false)
      var publications = 0
      val result = f.session.saveCapturedAfterExport(request, f.rootA.resolve("out.dat"), publishIfCurrent = action =>
        publications += 1
        action())
      assert(result.isRight)
      assertEquals(f.stores.get(), 1)
      assertEquals(publications, 1)
    }
  }

  test("equal but distinct acknowledgement is not successor evidence") {
    withFixture { f =>
      val request = f.session.captureExportSaveRequest(draft, true, false)
      val successor = f.session.saveDraft(draft).toOption.get
      assert(f.session.saveCapturedAfterExport(request, f.rootA.resolve("out.dat"), acknowledgedLoad = Some(successor.copy())).isLeft)
      assertEquals(f.stores.get(), 1)
    }
  }

  test("request cannot be used by a different Session") {
    withFixture { f =>
      val request = f.session.captureExportSaveRequest(draft, true, false)
      val other = ManagedProjectSession(() => f.rootA)
      assert(other.saveCapturedAfterExport(request, f.rootA.resolve("out.dat")).isLeft)
      assert(!Files.exists(f.pathA))
    }
  }

  for failure <- Vector("throw", "interrupt", "unpublished") do
    test(s"physical export success survives publication failure ($failure)") {
      withFixture { f =>
        val request = f.session.captureExportSaveRequest(draft, true, false)
        val error = if failure == "interrupt" then InterruptedException("publication interrupted") else IllegalStateException("publication failed")
        var persisted = false
        try
          val result = f.session.saveCapturedAfterExportOutcome(request, f.rootA.resolve("out.dat"),
            publishIfCurrent = _ =>
              require(persisted, "Physical acknowledgement must precede publication")
              if failure == "unpublished" then false else throw error,
            onPersisted = () => persisted = true)
          assert(result.physicallySaved)
          assert(!result.retryable)
          assert(Files.exists(f.pathA))
          assertEquals(f.stores.get(), 1)
          assertEquals(f.session.current, None)
          result match
            case ManagedProjectSaveOutcome.PublicationFailed(_, actual) => assert(actual eq error)
            case ManagedProjectSaveOutcome.Unpublished(_) => assertEquals(failure, "unpublished")
            case other => fail(s"Unexpected outcome $other")
          assertEquals(Thread.currentThread().isInterrupted, failure == "interrupt")
        finally Thread.interrupted()
      }
    }

  for change <- Vector("newer-draft", "set", "clear", "root", "export") do
    test(s"review recovery accepts only the same workspace lifetime ($change)") {
      withFixture { f =>
        val request = f.session.captureExportSaveRequest(draft, true, false)
        change match
          case "newer-draft" => f.session.saveDraft(newer)
          case "set" => f.session.set(ManagedProjectLoad(ManagedMenuProject.empty("replacement"), f.pathA, false, Vector.empty))
          case "clear" => f.session.clear()
          case "root" => f.root.set(f.rootB)
          case "export" => f.session.saveCapturedAfterExport(request, f.rootA.resolve("out.dat"))
        assertEquals(f.session.canRestoreCapturedExportReviews(request), change == "newer-draft")
      }
    }

  private class Fixture:
    val rootA = Files.createTempDirectory("sc4-export-admission-a")
    val rootB = Files.createTempDirectory("sc4-export-admission-b")
    val root = AtomicReference[Path](rootA)
    val pathA = ManagedProjectStore.defaultPath(rootA)
    val pathB = ManagedProjectStore.defaultPath(rootB)
    val stores = AtomicInteger()
    val session = ManagedProjectSession(() => root.get(), store = (project, target, authority) =>
      stores.incrementAndGet()
      ManagedProjectStore.saveIfCurrent(project, target, authority))
    def bytes(path: Path): Option[Vector[Byte]] = if Files.exists(path) then Some(Files.readAllBytes(path).toVector) else None
    def close(): Unit =
      Files.deleteIfExists(pathA)
      Files.deleteIfExists(pathB)
      Files.deleteIfExists(rootA)
      Files.deleteIfExists(rootB)
  private def withFixture(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally f.close()
