package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.menu.{
  DraftAssignmentState,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEditOperation,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuEntrySourceOrder,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

import java.nio.file.Path

class MenuEditDraftSuite extends munit.FunSuite:
  test("move changes the visible parent without mutating the base index") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val base = MenuAssignmentIndex(
      Vector(
        MenuEntryAssignment(
          parentId = "0xAAAA0001",
          itemKind = entry.itemKind,
          buttonClass = Some(8),
          target = entry.target,
          patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
          patchFile = Path.of("source.dat"),
          sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
        )
      ),
      Vector.empty
    )

    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", entry)

    assertEquals(base.assignmentCount("0xAAAA0001"), 1)
    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001"), Vector.empty)
    assertEquals(draft.visibleAssignmentsForParent("0xBBBB0002").map(_.state), Vector(DraftAssignmentState.Moved))
  }

  test("move to the same parent is a no-op") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)

    assertEquals(draft.move("0xAAAA0001", "0xAAAA0001", entry), draft)
  }

  test("add and remove are represented as draft intent") {
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x33333333, 0x44444444))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", entry)
      .remove("0xAAAA0001", entry)

    assertEquals(draft.operations.size, 2)
    assertEquals(draft.visibleAssignments, Vector.empty)
  }

  test("copy preserves the source assignment and adds a second parent") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val base = MenuAssignmentIndex(
      Vector(
        MenuEntryAssignment(
          parentId = "0xAAAA0001",
          itemKind = entry.itemKind,
          buttonClass = Some(8),
          target = entry.target,
          patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
          patchFile = Path.of("source.dat"),
          sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
        )
      ),
      Vector.empty
    )

    val draft = MenuEditDraft(base).copyTo("0xBBBB0002", entry)

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001").map(_.state), Vector(DraftAssignmentState.Existing))
    assertEquals(draft.visibleAssignmentsForParent("0xBBBB0002").map(_.state), Vector(DraftAssignmentState.CopiedTarget))
  }

  test("copy from an implicit source preserves that source as an explicit draft assignment") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001").map(_.state), Vector(DraftAssignmentState.CopiedSource))
    assertEquals(draft.visibleAssignmentsForParent("0xBBBB0002").map(_.state), Vector(DraftAssignmentState.CopiedTarget))
  }

  test("copy from an existing source marks source and target roles separately") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val base = MenuAssignmentIndex(
      Vector(
        MenuEntryAssignment(
          parentId = "0xAAAA0001",
          itemKind = entry.itemKind,
          buttonClass = Some(8),
          target = entry.target,
          patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
          patchFile = Path.of("source.dat"),
          sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
        )
      ),
      Vector.empty
    )
    val draft = MenuEditDraft(base).copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001").map(_.state), Vector(DraftAssignmentState.CopiedSource))
    assertEquals(draft.visibleAssignmentsForParent("0xBBBB0002").map(_.state), Vector(DraftAssignmentState.CopiedTarget))
  }

  test("removing a copied source keeps the copied target assignment") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val base = MenuAssignmentIndex(
      Vector(
        MenuEntryAssignment(
          parentId = "0xAAAA0001",
          itemKind = entry.itemKind,
          buttonClass = Some(8),
          target = entry.target,
          patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
          patchFile = Path.of("source.dat"),
          sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
        )
      ),
      Vector.empty
    )
    val draft = MenuEditDraft(base)
      .copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)
      .remove("0xAAAA0001", entry)

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001"), Vector.empty)
    assertEquals(draft.visibleAssignmentsForParent("0xBBBB0002").map(_.state), Vector(DraftAssignmentState.CopiedTarget))
    assertEquals(draft.hiddenAssignmentsForScope(Some("0xAAAA0001")).map(_.state), Vector(DraftAssignmentState.Removed))
  }

  test("copy to the same implicit parent is a no-op") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .copyPreservingSource("0xAAAA0001", "0xAAAA0001", entry)

    assertEquals(draft.operations, Vector.empty)
    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001"), Vector.empty)
  }

  test("managed copy replay preserves intent after the copied target already exists") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val base = MenuAssignmentIndex(
      Vector(
        MenuEntryAssignment(
          parentId = "0xAAAA0001",
          itemKind = entry.itemKind,
          buttonClass = entry.buttonClass,
          target = entry.target,
          patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
          patchFile = Path.of("source.dat"),
          sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
        ),
        MenuEntryAssignment(
          parentId = "0xBBBB0002",
          itemKind = entry.itemKind,
          buttonClass = entry.buttonClass,
          target = entry.target,
          patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
          patchFile = Path.of("managed.dat"),
          sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
        )
      ),
      Vector.empty
    )

    val liveCopy = MenuEditDraft(base).copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)
    val managedReplay = MenuEditDraft(base).managedCopyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)

    assertEquals(liveCopy.operations, Vector.empty)
    assertEquals(
      managedReplay.operations,
      Vector(MenuEditOperation.CopySource("0xAAAA0001", entry), MenuEditOperation.CopyTo("0xBBBB0002", entry))
    )
    assertEquals(managedReplay.visibleAssignmentsForParent("0xAAAA0001").map(_.state), Vector(DraftAssignmentState.CopiedSource))
    assertEquals(managedReplay.visibleAssignmentsForParent("0xBBBB0002").map(_.state), Vector(DraftAssignmentState.CopiedTarget))
  }

  test("contains matches parent entry pairs with preserved button class") {
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x33333333, 0x44444444), Some(1))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)

    assert(draft.contains("0xAAAA0001", entry))
    assert(!draft.contains("0xAAAA0001", entry.copy(buttonClass = None)))
  }

  test("building draft identity ignores button class for submenu assignments") {
    val baseEntry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    val movedEntry = baseEntry.copy(buttonClass = None)
    val base = MenuAssignmentIndex(
      Vector(
        MenuEntryAssignment(
          parentId = "0xAAAA0001",
          itemKind = baseEntry.itemKind,
          buttonClass = baseEntry.buttonClass,
          target = baseEntry.target,
          patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
          patchFile = Path.of("source.dat"),
          sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
        )
      ),
      Vector.empty
    )

    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", movedEntry)

    assert(!draft.contains("0xAAAA0001", baseEntry))
    assert(draft.contains("0xBBBB0002", baseEntry))
    assertEquals(draft.hiddenAssignmentsForScope(Some("0xAAAA0001")).map(_.entry), Vector(movedEntry))
  }

  test("reorder stores stable order hints for a parent") {
    val first = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x33333333, 0x44444444))
    val second = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x55555555, 0x66666666))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", first)
      .add("0xAAAA0001", second)
      .reorder("0xAAAA0001", Vector(second, first), Set(first, second), Vector(-96, -95))

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001").map(_.entry), Vector(second, first))
    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001").flatMap(_.orderHint), Vector(-96, -95))
    assert(draft.visibleAssignmentsForParent("0xAAAA0001").forall(_.orderChanged))
    assertEquals(draft.orderHint("0xAAAA0001", second), Some(-96))
    assertEquals(draft.orderHint("0xAAAA0001", first), Some(-95))
  }

  test("order hints can apply to entries that are not explicit submenu assignments") {
    val vanillaOnly = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x77777777, 0x88888888))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .reorder("0xAAAA0001", Vector(vanillaOnly), Set(vanillaOnly))

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001"), Vector.empty)
    assertEquals(draft.orderHint("0xAAAA0001", vanillaOnly), Some(0))
    assert(draft.orderChanged("0xAAAA0001", vanillaOnly))
  }

  test("reorder can keep sort hints for unchanged entries without marking them changed") {
    val first = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val second = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x33333333, 0x44444444))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .reorder("0xAAAA0001", Vector(second, first), Set(second))

    assertEquals(draft.orderHint("0xAAAA0001", second), Some(0))
    assertEquals(draft.orderHint("0xAAAA0001", first), Some(1))
    assert(draft.orderChanged("0xAAAA0001", second))
    assert(!draft.orderChanged("0xAAAA0001", first))
  }

  test("membership changes clear stale order hints for affected parents") {
    val first = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val second = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x33333333, 0x44444444))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", first)
      .add("0xAAAA0001", second)
      .reorder("0xAAAA0001", Vector(second, first), Set(first, second))
      .move("0xAAAA0001", "0xBBBB0002", second)

    assertEquals(draft.orderHint("0xAAAA0001", first), None)
    assertEquals(draft.orderHint("0xAAAA0001", second), None)
    assert(!draft.orderChanged("0xAAAA0001", first))
    assert(!draft.orderChanged("0xAAAA0001", second))
    assertEquals(draft.orderHint("0xBBBB0002", second), None)
    assert(!draft.orderChanged("0xBBBB0002", second))
  }

  test("hidden assignments expose draft move and remove placeholders for UI display") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val moved = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", entry)
      .move("0xAAAA0001", "0xBBBB0002", entry)
    val removed = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", entry)
      .remove("0xAAAA0001", entry)

    assertEquals(moved.hiddenAssignmentsForScope(Some("0xAAAA0001")).map(_.state), Vector(DraftAssignmentState.Moved))
    assertEquals(removed.hiddenAssignmentsForScope(Some("0xAAAA0001")).map(_.state), Vector(DraftAssignmentState.Removed))
  }

  test("selected parent query preserves raw base replay order") {
    val firstInRawOrder = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0xBBBB0002))
    val secondInRawOrder = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0xAAAA0001))
    val otherParent = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0xCCCC0003))
    val base = MenuAssignmentIndex(
      Vector(
        assignment("0xAAAA0001", firstInRawOrder, "first.dat", MenuEntrySourceOrder(9, 0, 0, 0)),
        assignment("0xBBBB0002", otherParent, "other.dat", MenuEntrySourceOrder(0, 0, 0, 0)),
        assignment("0xAAAA0001", secondInRawOrder, "second.dat", MenuEntrySourceOrder(0, 0, 0, 0))
      ),
      Vector.empty
    )
    val draft = MenuEditDraft(base)

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001"), legacyVisibleForParent(draft, "0xAAAA0001"))
    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001").map(_.entry), Vector(firstInRawOrder, secondInRawOrder))
  }

  test("selected parent query matches full replay for mixed move copy remove reorder chains") {
    val first = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0xAAAA0001))
    val second = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0xBBBB0002))
    val third = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0xCCCC0003))
    val base = MenuAssignmentIndex(
      Vector(
        assignment("0xAAAA0001", first, "first.dat"),
        assignment("0xAAAA0001", second, "second.dat"),
        assignment("0xBBBB0002", third, "third.dat")
      ),
      Vector.empty
    )
    val draft = MenuEditDraft(base)
      .reorder("0xAAAA0001", Vector(second, first), Set(second), Vector(-90, -80))
      .move("0xAAAA0001", "0xBBBB0002", second)
      .copyPreservingSource("0xBBBB0002", "0xAAAA0001", third)
      .remove("0xBBBB0002", second)
      .reorder("0xAAAA0001", Vector(third, first), Set(third), Vector(-70, -60))

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001"), legacyVisibleForParent(draft, "0xAAAA0001"))
    assertEquals(draft.visibleAssignmentsForParent("0xBBBB0002"), legacyVisibleForParent(draft, "0xBBBB0002"))
    assertEquals(draft.hiddenAssignmentsForScope(Some("0xBBBB0002")).map(_.state), Vector(DraftAssignmentState.Removed))
  }

  test("selected parent query preserves building-normalized copy source files") {
    val baseEntry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0xAAAA0001), Some(8))
    val copiedEntry = baseEntry.copy(buttonClass = None)
    val base = MenuAssignmentIndex(
      Vector(assignment("0xAAAA0001", baseEntry, "source.dat")),
      Vector.empty
    )
    val draft = MenuEditDraft(base).copyPreservingSource("0xAAAA0001", "0xBBBB0002", copiedEntry)

    val sourceRows = draft.visibleAssignmentsForParent("0xAAAA0001")
    assertEquals(sourceRows, legacyVisibleForParent(draft, "0xAAAA0001"))
    assertEquals(sourceRows.map(_.entry), Vector(copiedEntry))
    assertEquals(sourceRows.map(_.sourcePatchFile), Vector(Some(Path.of("source.dat"))))
    assertEquals(sourceRows.map(_.state), Vector(DraftAssignmentState.CopiedSource))
  }

  test("selected parent query keeps non-building button-class identities distinct") {
    val first = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x33333333, 0xAAAA0001), Some(1))
    val second = first.copy(buttonClass = Some(2))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", first)
      .add("0xAAAA0001", second)
      .remove("0xAAAA0001", first)

    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001"), legacyVisibleForParent(draft, "0xAAAA0001"))
    assertEquals(draft.visibleAssignmentsForParent("0xAAAA0001").map(_.entry), Vector(second))
    assertEquals(draft.hiddenAssignmentsForScope(Some("0xAAAA0001")).map(_.entry), Vector(first))
  }

  private def legacyVisibleForParent(draft: MenuEditDraft, parentId: String): Vector[ch.jevans.sc4menu.menu.DraftMenuAssignment] =
    draft.visibleAssignments
      .filter(_.parentId == parentId)
      .zipWithIndex
      .sortBy { case (assignment, index) => (assignment.orderHint.getOrElse(Int.MaxValue), index) }
      .map(_._1)

  private def assignment(
      parentId: String,
      entry: MenuEntryRef,
      file: String,
      sourceOrder: MenuEntrySourceOrder = MenuEntrySourceOrder.Unspecified
  ): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, entry.target.instanceId),
      patchFile = Path.of(file),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus,
      sourceOrder = sourceOrder
    )
end MenuEditDraftSuite
