package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{
  DraftChangeImpact,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.ui.DraftAnalysisInvalidation

import java.nio.file.Path

class DraftAnalysisInvalidationSuite extends munit.FunSuite:
  test("moving an existing assignment invalidates only source and target scopes") {
    val entry = buildingEntry()
    val base = MenuAssignmentIndex(Vector(assignment("0xAAAA0001", entry)), Vector.empty)
    val before = MenuEditDraft(base)
    val after = before.move("0xAAAA0001", "0xBBBB0002", entry)

    val invalidation = DraftAnalysisInvalidation.forDraftChange(before, after, DraftChangeImpact.combine(after.operations))

    assertEquals(
      invalidation,
      DraftAnalysisInvalidation.Partial(Set(Some("0xAAAA0001"), Some("0xBBBB0002")))
    )
  }

  test("adding a new patched target invalidates only the affected parent when impact is known") {
    val entry = buildingEntry()
    val before = MenuEditDraft(MenuAssignmentIndex.Empty)
    val after = before.add("0xAAAA0001", entry)

    val invalidation = DraftAnalysisInvalidation.forDraftChange(before, after, DraftChangeImpact.combine(after.operations))

    assertEquals(invalidation, DraftAnalysisInvalidation.Partial(Set(Some("0xAAAA0001"))))
  }

  test("copying from an implicit source invalidates only source and target scopes") {
    val entry = buildingEntry()
    val before = MenuEditDraft(MenuAssignmentIndex.Empty)
    val after = before.copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)

    val invalidation = DraftAnalysisInvalidation.forDraftChange(before, after, DraftChangeImpact.combine(after.operations))

    assertEquals(
      invalidation,
      DraftAnalysisInvalidation.Partial(Set(Some("0xAAAA0001"), Some("0xBBBB0002")))
    )
  }

  test("missing operation impact falls back to full invalidation") {
    val entry = buildingEntry()
    val before = MenuEditDraft(MenuAssignmentIndex.Empty)
    val after = before.add("0xAAAA0001", entry)

    assertEquals(DraftAnalysisInvalidation.forDraftChange(before, after, DraftChangeImpact.Empty), DraftAnalysisInvalidation.Full)
  }

  private def buildingEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))

  private def assignment(parentId: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )
end DraftAnalysisInvalidationSuite
