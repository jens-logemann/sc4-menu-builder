package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedMenuProject
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.ui.ManagedProjectUndoHistory

class ManagedProjectUndoHistorySuite extends munit.FunSuite:
  test("records previous managed project snapshots for undo and redo") {
    val beforeRemoval = projectWithAssignment("0xAAAA0001")
    val afterRemoval = ManagedMenuProject.empty("project")
    val recorded = ManagedProjectUndoHistory.Empty.record(Some(beforeRemoval))

    assert(recorded.canUndo)

    val (undoProject, undoHistory) = recorded.undo(Some(afterRemoval)).getOrElse(fail("missing undo snapshot"))
    assertEquals(undoProject, beforeRemoval)
    assert(!undoHistory.canUndo)
    assert(undoHistory.canRedo)

    val (redoProject, redoHistory) = undoHistory.redo(Some(undoProject)).getOrElse(fail("missing redo snapshot"))
    assertEquals(redoProject, afterRemoval)
    assert(redoHistory.canUndo)
    assert(!redoHistory.canRedo)
  }

  test("new recorded removal clears stale redo snapshots") {
    val firstBeforeRemoval = projectWithAssignment("0xAAAA0001")
    val firstAfterRemoval = ManagedMenuProject.empty("project")
    val secondBeforeRemoval = projectWithAssignment("0xBBBB0002")
    val (_, undoHistory) =
      ManagedProjectUndoHistory.Empty
        .record(Some(firstBeforeRemoval))
        .undo(Some(firstAfterRemoval))
        .getOrElse(fail("missing undo snapshot"))

    val nextHistory = undoHistory.record(Some(secondBeforeRemoval))

    assert(nextHistory.canUndo)
    assert(!nextHistory.canRedo)
  }

  test("ignores empty snapshots") {
    assertEquals(ManagedProjectUndoHistory.Empty.record(None), ManagedProjectUndoHistory.Empty)
  }

  private def projectWithAssignment(parentId: String): ManagedMenuProject =
    ManagedMenuProject.fromDraft(
      "project",
      MenuEditDraft(MenuAssignmentIndex.Empty).add(parentId, entry)
    )

  private val entry: MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xD3A3E650, 0xA66D2090), Some(8))
end ManagedProjectUndoHistorySuite
