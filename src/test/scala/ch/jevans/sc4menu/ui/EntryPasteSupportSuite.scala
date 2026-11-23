package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{
  DraftAssignmentState,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEditOperation,
  MenuEntryAssignment,
  MenuEntryRef,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

import java.nio.file.Path

class EntryPasteSupportSuite extends munit.FunSuite:
  private val parent = "0xAAAA0001"
  private val otherParent = "0xBBBB0002"
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))

  test("same-menu drag rows remain effective reorder candidates") {
    val before = MenuEditDraft(MenuAssignmentIndex.Empty).add(parent, entry)
    val transfer = EntryTransferEntry(parent, entry, "Entry", None)
    val payload = EntryTransferPayload(Vector(transfer), EntryTransferMode.Move)

    val effective = EntryPasteSupport.effectiveEntries(parent, payload, before, Some(1))
    val afterMembership = EntryPasteSupport.applyMembership(before, parent, payload, effective)

    assertEquals(effective, Vector(transfer))
    assert(!EntryPasteSupport.changesMembership(parent, payload, effective, before))
    assertEquals(afterMembership, before)
  }

  test("same-menu cut paste without a row drop is still a no-op") {
    val before = MenuEditDraft(MenuAssignmentIndex.Empty).add(parent, entry)
    val transfer = EntryTransferEntry(parent, entry, "Entry", None)
    val payload = EntryTransferPayload(Vector(transfer), EntryTransferMode.Move)

    assertEquals(EntryPasteSupport.effectiveEntries(parent, payload, before, None), Vector.empty)
  }

  test("cross-menu moves still change membership") {
    val before = MenuEditDraft(MenuAssignmentIndex.Empty).add(parent, entry)
    val transfer = EntryTransferEntry(parent, entry, "Entry", None)
    val payload = EntryTransferPayload(Vector(transfer), EntryTransferMode.Move)
    val effective = EntryPasteSupport.effectiveEntries(otherParent, payload, before, Some(0))

    val after = EntryPasteSupport.applyMembership(before, otherParent, payload, effective)

    assert(EntryPasteSupport.changesMembership(otherParent, payload, effective, before))
    assertEquals(after.visibleAssignmentsForParent(parent), Vector.empty)
    assertEquals(after.visibleAssignmentsForParent(otherParent).map(_.entry), Vector(entry))
  }

  test("stale generated-output target does not block moving an implicit source entry") {
    val before = MenuEditDraft(assignmentIndex(otherParent, entry))
    val membershipDraft = MenuEditDraft(MenuAssignmentIndex.Empty)
    val transfer = EntryTransferEntry(parent, entry, "Entry", None)
    val payload = EntryTransferPayload(Vector(transfer), EntryTransferMode.Move)

    val effective = EntryPasteSupport.effectiveEntries(otherParent, payload, before, None, membershipDraft)
    val after = EntryPasteSupport.applyMembership(before, otherParent, payload, effective, membershipDraft)

    assertEquals(effective, Vector(transfer))
    assert(EntryPasteSupport.changesMembership(otherParent, payload, effective, before, membershipDraft))
    assertEquals(after.operations.drop(before.operations.size), Vector(MenuEditOperation.Move(parent, otherParent, entry)))
    assertEquals(
      after.visibleAssignmentsForParent(otherParent).map(assignment => assignment.entry -> assignment.state),
      Vector(entry -> DraftAssignmentState.Moved)
    )
  }

  test("stale generated-output target does not block copying an implicit source entry") {
    val before = MenuEditDraft(assignmentIndex(otherParent, entry))
    val membershipDraft = MenuEditDraft(MenuAssignmentIndex.Empty)
    val transfer = EntryTransferEntry(parent, entry, "Entry", None)
    val payload = EntryTransferPayload(Vector(transfer), EntryTransferMode.Copy)

    val effective = EntryPasteSupport.effectiveEntries(otherParent, payload, before, None, membershipDraft)
    val after = EntryPasteSupport.applyMembership(before, otherParent, payload, effective, membershipDraft)

    assertEquals(effective, Vector(transfer))
    assert(EntryPasteSupport.changesMembership(otherParent, payload, effective, before, membershipDraft))
    assertEquals(
      after.operations.drop(before.operations.size),
      Vector(
        MenuEditOperation.CopySource(parent, entry),
        MenuEditOperation.CopyTo(otherParent, entry)
      )
    )
  }

  test("moving a same-parent stale generated-output row adopts it as managed intent") {
    val before = MenuEditDraft(assignmentIndex(otherParent, entry))
    val membershipDraft = MenuEditDraft(MenuAssignmentIndex.Empty)
    val transfer = EntryTransferEntry(otherParent, entry, "Entry", Some(staleOutputRow(otherParent, entry)))
    val payload = EntryTransferPayload(Vector(transfer), EntryTransferMode.Move)

    val effective = EntryPasteSupport.effectiveEntries(otherParent, payload, before, None, membershipDraft)
    val after = EntryPasteSupport.applyMembership(before, otherParent, payload, effective, membershipDraft)

    assertEquals(effective, Vector(transfer))
    assert(EntryPasteSupport.changesMembership(otherParent, payload, effective, before, membershipDraft))
    assertEquals(after.operations.drop(before.operations.size), Vector(MenuEditOperation.Add(otherParent, entry)))
  }

  private def assignmentIndex(parentId: String, entry: MenuEntryRef): MenuAssignmentIndex =
    MenuAssignmentIndex(Vector(assignment(parentId, entry)), Vector.empty)

  private def assignment(parentId: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0x00000000, 0x00000001),
      patchFile = Path.of("zz_sc4-menu-builder/sc4-menu-builder-patches.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )

  private def staleOutputRow(parentId: String, entry: MenuEntryRef): EntryTableRow =
    EntryTableRow.patch(
      entryLabel = "Entry",
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      sourceLoadOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      menuLabel = s"Menu $parentId",
      assignment = assignment(parentId, entry),
      managedOutputState = Some(ManagedOutputResidueState.StaleOutput)
    )
end EntryPasteSupportSuite
