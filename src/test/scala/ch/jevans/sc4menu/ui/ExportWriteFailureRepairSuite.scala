package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuExportPlan,
  MenuExportTargetKey,
  MenuExportWriteFailure,
  MenuExportWriteIssue,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.ui.{ExportPreviewModel, ExportWriteFailureRepair}

import java.nio.file.Path

class ExportWriteFailureRepairSuite extends munit.FunSuite:
  test("finds alias repair rows for all failing staged scalar copy targets") {
    val flora = floraEntry(0x19620270)
    val base = assignmentIndex(assignment("0xAAAA0001", flora))
    val draft = MenuEditDraft(base).copyPreservingSource("0xAAAA0001", "0xBBBB0002", flora)
    val plan = MenuExportPlan.fromDraft(draft)
    val row = previewRows(plan).head
    val failure =
      MenuExportWriteFailure(
        Vector(MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(row.target.key, Vector("0xAAAA0001", "0xBBBB0002")))
      )

    assertEquals(ExportWriteFailureRepair.aliasRowsFor(failure, previewRows(plan)).map(_.map(_.target.key)), Some(Vector(row.target.key)))
  }

  test("requires every multiple-parent failure to have a convertible preview row") {
    val flora = floraEntry(0x19620270)
    val otherFlora = floraEntry(0x19620271)
    val base = assignmentIndex(assignment("0xAAAA0001", flora))
    val draft = MenuEditDraft(base).copyPreservingSource("0xAAAA0001", "0xBBBB0002", flora)
    val plan = MenuExportPlan.fromDraft(draft)
    val row = previewRows(plan).head
    val missingKey = MenuExportTargetKey.forEntry(otherFlora, Sc4SubmenuProperties.ItemSubmenuParentId)
    val failure =
      MenuExportWriteFailure(
        Vector(
          MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(row.target.key, Vector("0xAAAA0001", "0xBBBB0002")),
          MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(missingKey, Vector("0xAAAA0001", "0xBBBB0002"))
        )
      )

    assertEquals(ExportWriteFailureRepair.aliasRowsFor(failure, previewRows(plan)), None)
  }

  test("does not offer alias repair for mixed write failures") {
    val flora = floraEntry(0x19620270)
    val key = MenuExportTargetKey.forEntry(flora, Sc4SubmenuProperties.ItemSubmenuParentId)
    val failure =
      MenuExportWriteFailure(
        Vector(
          MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(key, Vector("0xAAAA0001", "0xBBBB0002")),
          MenuExportWriteIssue.NoChangedTargets
        )
      )

    assertEquals(ExportWriteFailureRepair.aliasRowsFor(failure, Vector.empty), None)
  }

  private def previewRows(plan: MenuExportPlan) =
    ExportPreviewModel
      .fromPlan(
        plan,
        entryLabel = _ => "Palm trees.",
        parentLabel = {
          case "0xAAAA0001" => "Trees"
          case "0xBBBB0002" => "mmp Evergreen Trees"
          case other        => other
        }
      )
      .rows

  private def assignmentIndex(assignments: MenuEntryAssignment*): MenuAssignmentIndex =
    MenuAssignmentIndex(assignments.toVector, Vector.empty)

  private def assignment(parentId: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )

  private def floraEntry(instance: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xe83e0437, instance), Some(4))
end ExportWriteFailureRepairSuite
