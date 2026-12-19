package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft}
import java.nio.file.{Files, Path}
import java.util.logging.Logger

class SavedDraftRebuildSuite extends munit.FunSuite:
  private final class Fixture:
    val state = EntryDraftState()
    val transitions = WorkspaceTransitionState()
    val old = MenuEditDraft(MenuAssignmentIndex.Empty)
    state.draft = Some(old)
    state.replacesSession = true
    var open = true
    var withdrawals = 0
    var reloads = 0
    var scans = Vector.empty[Boolean]
    var queued = Vector.empty[Runnable]
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val owner = SavedDraftRebuild(state, transitions, () => withdrawals += 1, forced => { reloads += 1; scans :+= forced }, () => open, logger,
      task => queued :+= task)
    def fail(reloadOnFailure: Boolean): Unit =
      val error = IllegalStateException("rebuild failed")
      val thrown =
        try { owner.run(reloadOnFailure)(throw error); None }
        catch case caught: IllegalStateException => Some(caught)
      require(thrown.exists(_ eq error), "the original failure must reach the caller")
  private def fixture(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait(run(new Fixture))

  test("a successful rebuild leaves publication to its caller") {
    fixture { f =>
      val revision = f.state.revision
      val rebuilt = MenuEditDraft(MenuAssignmentIndex.Empty)
      assert(f.owner.run(reloadOnFailure = true)(rebuilt) eq rebuilt)
      assert(f.state.draft.exists(_ eq f.old))
      assertEquals(f.state.revision, revision)
      assertEquals(f.transitions.generation, 0L)
      assertEquals(f.withdrawals, 0)
      assertEquals(f.queued, Vector.empty)
    }
  }

  for reload <- Vector(true, false) do
    test(s"a failed rebuild leaves no draft and makes running work obsolete (reload=$reload)") {
      fixture { f =>
        val revision = f.state.revision
        f.fail(reload)
        assertEquals(f.state.draft, None)
        assert(!f.state.replacesSession && !f.state.canUndo && !f.state.canRedo)
        assert(f.state.revision > revision)
        assertEquals(f.transitions.generation, 1L)
        assertEquals(f.withdrawals, 1)
        assertEquals(f.queued.size, if reload then 1 else 0)
      }
    }

  test("withdrawing a partly loaded workspace drops its draft without queueing a reload") {
    fixture { f =>
      f.owner.withdraw()
      assertEquals(f.state.draft, None)
      assert(!f.state.replacesSession)
      assertEquals(f.transitions.generation, 1L)
      assertEquals(f.withdrawals, 1)
      assertEquals(f.queued, Vector.empty)
    }
  }

  test("a refresh that fails partway is replaced by one queued reload") {
    fixture { f =>
      var installed = 0
      f.owner.refresh { installed += 1 }
      assertEquals((installed, f.withdrawals, f.queued.size), (1, 0, 0))
      f.owner.refresh { throw IllegalStateException("stores failed") }
      assertEquals(f.state.draft, None)
      assertEquals((f.withdrawals, f.queued.size), (1, 1))
      f.queued.foreach(_.run())
      assertEquals(f.scans, Vector(true))
    }
  }

  test("a failed draft rebuild inside a refresh does not reload twice") {
    fixture { f =>
      f.owner.refresh { f.owner.run(reloadOnFailure = true)(throw IllegalStateException("rebuild failed")); () }
      assertEquals((f.withdrawals, f.queued.size), (1, 1))
      f.queued.foreach(_.run())
      assertEquals(f.scans, Vector(true))
    }
  }

  test("the reload waits until the failed command has returned") {
    fixture { f =>
      f.fail(reloadOnFailure = true)
      assertEquals(f.reloads, 0)
      f.queued.foreach(_.run())
      assertEquals(f.scans, Vector(false))
    }
  }

  test("a newer workspace or a closed window suppresses the queued reload") {
    fixture { f =>
      f.fail(reloadOnFailure = true)
      f.transitions.advanceGeneration()
      f.queued.foreach(_.run())
      assertEquals(f.reloads, 0)
    }
    fixture { f =>
      f.fail(reloadOnFailure = true)
      f.open = false
      f.queued.foreach(_.run())
      assertEquals(f.reloads, 0)
    }
  }

  // Source checks only: the main window cannot be built headlessly.
  test("the main window routes draft rebuilds, writes and export refreshes through the guards") {
    val main = Files.readString(Path.of(System.getProperty("user.dir")).resolve("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    assertEquals("restoredManagedInitialDraft\\(".r.findAllIn(main).size, 2) // Definition and the guarded call.
    assert(main.contains("savedDraftRebuild.run(reloadOnFailure)(restoredManagedInitialDraft(value))"))
    assert(main.contains("rebuildSavedDraft(value, reloadOnFailure = !startup)"))
    val write = main.substring(main.indexOf("private def writeExport("))
    val confirmation = write.indexOf("if !confirmCachedSnapshotExportSafe(")
    val missingBefore = write.indexOf("if snapshot.isEmpty then")
    val missingAfter = write.indexOf("if snapshot.isEmpty then return", confirmation)
    assert(missingBefore >= 0 && missingBefore < confirmation)
    assert(missingAfter > confirmation && missingAfter < write.indexOf("val capturedDraft ="))
    val apply = main.substring(main.indexOf("private def applyPostExportGeneratedOutputRefresh("))
    val guarded = apply.indexOf("savedDraftRebuild.refresh {")
    assert(guarded >= 0 && guarded < apply.indexOf("snapshot = Some(value)"))
    assert(main.contains("def withdrawWorkspace(): Unit = savedDraftRebuild.withdraw()"))
    val delta = main.substring(main.indexOf("private def onExportWritten("))
    val unsaved = delta.indexOf("if draftReplacesManagedSession then")
    assert(unsaved >= 0 && unsaved < delta.indexOf("applyPostExportGeneratedOutputRefresh(value)"))
  }
end SavedDraftRebuildSuite
