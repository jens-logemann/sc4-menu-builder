package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft}
import java.nio.file.{Files, Path}

class ManagedProjectSaveOriginSuite extends munit.FunSuite:
  private val draft = MenuEditDraft(MenuAssignmentIndex.Empty)

  test("captured restore persists its project after multiple ordinary autosaves") {
    fixture { (session, root, _) =>
      val request = session.captureProjectSaveRequest(session.current.get.project, allowDraftSuccessors = true)
      assert(session.saveDraft(draft).isRight)
      assert(session.saveDraft(draft).isRight)
      assert(session.isProjectSaveOriginCurrent(request))
      assert(session.saveCapturedProjectOutcome(request).toEither.isRight)
      assertEquals(ManagedProjectStore.load(ManagedProjectStore.defaultPath(root)), Right(request.project))
      assert(!session.isProjectSaveOriginCurrent(request), "Explicit restore consumes its origin lineage")
    }
  }

  test("strict repair rejects an intervening autosave without replacing its bytes") {
    fixture { (session, root, _) =>
      val request = session.captureProjectSaveRequest(session.current.get.project)
      assert(session.saveDraft(draft).isRight)
      val before = Files.readAllBytes(ManagedProjectStore.defaultPath(root)).toVector
      assert(session.saveCapturedProjectOutcome(request).isInstanceOf[ManagedProjectSaveOutcome.Rejected])
      assertEquals(Files.readAllBytes(ManagedProjectStore.defaultPath(root)).toVector, before)
    }
  }

  for change <- Vector("set", "clear", "root", "explicit", "explicit-then-draft", "export") do
    test(s"captured restore rejects $change without writing either destination") {
      fixture { (session, root, moveRoot) =>
        val request = session.captureProjectSaveRequest(session.current.get.project, allowDraftSuccessors = true)
        val other = Files.createTempDirectory("sc4-project-origin-other")
        try
          change match
            case "set" => session.set(session.current.get)
            case "clear" => session.clear()
            case "root" => moveRoot(other)
            case "explicit" => assert(session.saveProject(request.project).isRight)
            case "explicit-then-draft" =>
              assert(session.saveProject(request.project).isRight)
              assert(session.saveDraft(draft).isRight)
            case "export" => assert(session.saveAfterExport(root.resolve("output.dat"), draft).isRight)
          val before = Files.readAllBytes(ManagedProjectStore.defaultPath(root)).toVector
          assert(!session.isProjectSaveOriginCurrent(request))
          assert(session.saveCapturedProjectOutcome(request).isInstanceOf[ManagedProjectSaveOutcome.Rejected])
          assertEquals(Files.readAllBytes(ManagedProjectStore.defaultPath(root)).toVector, before)
          assert(!Files.exists(ManagedProjectStore.defaultPath(other)))
        finally Files.delete(other)
      }
    }

  test("foreign owner and mismatched target project never acquire write authority") {
    fixture { (session, root, _) =>
      val request = session.captureProjectSaveRequest(session.current.get.project)
      val foreign = ManagedProjectSession(() => root)
      foreign.set(session.current.get)
      assert(foreign.saveCapturedProjectOutcome(request).isInstanceOf[ManagedProjectSaveOutcome.Rejected])
      val wrong = session.captureProjectSaveRequest(ManagedMenuProject.empty("wrong"))
      assert(session.saveCapturedProjectOutcome(wrong).isInstanceOf[ManagedProjectSaveOutcome.Rejected])
      assertEquals(ManagedProjectStore.load(ManagedProjectStore.defaultPath(root)), Right(request.project))
    }
  }

  test("failed explicit save does not retire an eligible captured restore") {
    fixture { (session, _, _) =>
      val request = session.captureProjectSaveRequest(session.current.get.project, allowDraftSuccessors = true)
      val failed = ManagedProjectSession(() => request.context.outputRoot, store = (_, _, _) => Left("failed"))
      failed.set(session.current.get)
      val own = failed.captureProjectSaveRequest(request.project, allowDraftSuccessors = true)
      assert(failed.saveProject(request.project).isLeft)
      assert(failed.isProjectSaveOriginCurrent(own))
    }
  }

  private def fixture(body: (ManagedProjectSession, Path, Path => Unit) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-project-origin")
    var output = root
    val session = ManagedProjectSession(() => output)
    val project = ManagedMenuProject.empty(ManagedProjectStore.projectIdFor(root))
    val path = ManagedProjectStore.defaultPath(root)
    try
      assert(ManagedProjectStore.save(project, path).isRight)
      session.set(ManagedProjectLoad(project, path, true, Vector.empty))
      body(session, root, next => output = next)
    finally
      Files.deleteIfExists(path)
      Files.delete(root)
