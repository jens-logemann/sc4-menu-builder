package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedOutputPath
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import java.nio.file.Path

class EntryPastePlanSuite extends munit.FunSuite:
  private val source = "0xAAAA0001"
  private val target = "0xBBBB0002"
  private val root = Path.of("/synthetic")
  private val file = root.resolve("output.dat")
  private val entries = (1 to 3).map(id => MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, id), Some(8))).toVector

  test("same-parent positional move uses captured order and writes real signed values") {
    val index = MenuAssignmentIndex(entries.map(assignment(source, _)), Vector.empty)
    val snapshot = PerformanceScenarioTestSnapshot.snapshot(root).copy(assignmentIndex = index)
    val rows = entries.zipWithIndex.map { (entry, position) => row(source, entry, Some(position - 10)) }
    val payload = EntryTransferPayload(Vector(EntryTransferEntry(source, entries.head, "first", Some(rows.head))), EntryTransferMode.Move)
    val before = MenuEditDraft(index)
    val result = EntryPastePlan.build(EntryPastePlan.Input(snapshot, before, ManagedOutputUiState.Empty,
      FloraCycleIndex.Empty, source, payload, Some(3), Some(3 -> rows)))
    assert(!result.changesMembership)
    assertEquals(result.draft.operations, Vector(MenuEditOperation.Reorder(source,
      Vector(entries(1), entries(2), entries(0)), entries.toSet, Vector(-10, -9, -8), MenuReorderOrigin.Explicit)))
    assertEquals(before.operations, Vector.empty)
  }

  test("same-parent cut without a positional drop is a no-op") {
    val index = MenuAssignmentIndex(Vector(assignment(source, entries.head)), Vector.empty)
    val snapshot = PerformanceScenarioTestSnapshot.snapshot(root).copy(assignmentIndex = index)
    val before = MenuEditDraft(index)
    val payload = EntryTransferPayload(Vector(EntryTransferEntry(source, entries.head, "first", None)), EntryTransferMode.Move)
    val result = EntryPastePlan.build(EntryPastePlan.Input(snapshot, before, ManagedOutputUiState.Empty,
      FloraCycleIndex.Empty, source, payload, None, None))
    assertEquals(result.entries, Vector.empty)
    assertEquals(result.draft, before)
    assert(!result.changesMembership)
  }

  for mode <- Vector(EntryTransferMode.Copy, EntryTransferMode.Move) do
    test(s"stale generated assignment does not block implicit-source placement: $mode") {
      val index = MenuAssignmentIndex(Vector(assignment(target, entries.head)), Vector.empty)
      val snapshot = PerformanceScenarioTestSnapshot.snapshot(root).copy(assignmentIndex = index)
      val before = MenuEditDraft(index)
      val payload = EntryTransferPayload(Vector(EntryTransferEntry(source, entries.head, "entry", None)), mode)
      val output = ManagedOutputUiState(Some(ManagedOutputPath.matcher(Vector(file), root)), Set.empty)
      val result = EntryPastePlan.build(EntryPastePlan.Input(snapshot, before, output,
        FloraCycleIndex.Empty, target, payload, None, None))
      assertEquals(result.entries, payload.entries)
      assert(result.changesMembership)
      assert(result.draft.operations.nonEmpty)
      val managed = EntryPastePlan.build(EntryPastePlan.Input(snapshot, before,
        ManagedOutputUiState(Some(ManagedOutputPath.matcher(Vector(file), root)),
          Set(MenuExportGeneratedTargetKey.forAssignment(index.assignments.head))),
        FloraCycleIndex.Empty, target, payload, None, None))
      assertEquals(managed.entries, Vector.empty)
      assertEquals(managed.draft, before)
    }

  test("cross-parent insertion records placement-derived order and preserves source copy") {
    val sourceEntry = entries.head
    val targetEntry = entries(1)
    val index = MenuAssignmentIndex(Vector(assignment(source, sourceEntry), assignment(target, targetEntry)), Vector.empty)
    val snapshot = PerformanceScenarioTestSnapshot.snapshot(root).copy(assignmentIndex = index)
    val transferred = row(source, sourceEntry, Some(5))
    val payload = EntryTransferPayload(Vector(EntryTransferEntry(source, sourceEntry, "entry", Some(transferred))), EntryTransferMode.Copy)
    val result = EntryPastePlan.build(EntryPastePlan.Input(snapshot, MenuEditDraft(index), ManagedOutputUiState.Empty,
      FloraCycleIndex.Empty, target, payload, Some(0), Some(0 -> Vector(row(target, targetEntry, Some(10))))))
    assert(result.changesMembership)
    assert(result.draft.contains(source, sourceEntry))
    assert(result.draft.contains(target, sourceEntry))
    assertEquals(result.draft.operations.last, MenuEditOperation.Reorder(target,
      Vector(sourceEntry, targetEntry), Set(targetEntry), Vector(5, 6),
      MenuReorderOrigin.DerivedFromPlacement(Vector(MenuPlacementOrderTrigger(MenuPlacementChangeKind.Copy, source, target, sourceEntry)))))
  }

  private def assignment(parent: String, entry: MenuEntryRef): MenuEntryAssignment =
    MenuEntryAssignment(parent, entry.itemKind, entry.buttonClass, entry.target,
      TgiKey(TgiKey.CohortType, 0, entry.target.instanceId), file, Sc4SubmenuProperties.BuildingSubmenus)

  private def row(parent: String, entry: MenuEntryRef, order: Option[Int]): EntryTableRow =
    EntryTableRow.patch(entryLabel = "Entry", description = None, icon = None, itemOrder = order,
      installed = Some(true), sourceLoadOrder = None, nativeTieOrder = None, plopCost = None, worth = None,
      catalogLotSize = None, menuLabel = parent, assignment = assignment(parent, entry))
