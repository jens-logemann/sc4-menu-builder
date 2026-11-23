package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

/** Captured membership and placement computation; no window reads or application writes. */
object EntryPastePlan:
  final case class Input(
      snapshot: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      outputState: ManagedOutputUiState,
      flora: FloraCycleIndex,
      parentId: String,
      payload: EntryTransferPayload,
      insertIndex: Option[Int],
      placement: Option[(Int, Vector[EntryTableRow])]
  )
  final case class Result(draft: MenuEditDraft, entries: Vector[EntryTransferEntry], changesMembership: Boolean)

  def build(input: Input): Result =
    import input.*
    val membership = membershipDraft(snapshot, draft, outputState, flora)
    val effective = EntryPasteSupport.effectiveEntries(parentId, payload, draft, insertIndex, membership)
    val effectivePayload = payload.copy(entries = effective)
    val changed = EntryPasteSupport.applyMembership(draft, parentId, effectivePayload, effective, membership)
    val after = placement match
      case Some((index, rows)) if effective.nonEmpty =>
        val movedRefs = effective.map(_.entry).toSet
        val selectedBefore = rows.take(index).count(row => movedRefs.contains(MenuEntryUiKeys.entryRef(row)))
        val remaining = rows.filterNot(row => movedRefs.contains(MenuEntryUiKeys.entryRef(row)))
        val insertion = (index - selectedBefore).max(0).min(remaining.size)
        val byEntry = scala.collection.mutable.LinkedHashMap.empty[MenuEntryRef, EntryTableRow]
        (remaining.take(insertion) ++ effective.flatMap(_.row) ++ remaining.drop(insertion)).foreach { row =>
          byEntry.getOrElseUpdate(MenuEntryUiKeys.entryRef(row), row)
        }
        def orderRow(row: EntryTableRow): MenuOrderPlanner.Row =
          MenuOrderPlanner.Row(MenuEntryUiKeys.entryRef(row), row.itemKind, row.itemOrder)
        val order = MenuOrderPlanner.plan(byEntry.valuesIterator.map(orderRow).toVector, rows.sortBy(_.menuSortKey).map(orderRow))
        if order.changedEntries.isEmpty then changed
        else changed.reorder(parentId, order.entries, order.changedEntries, order.orderValues, origin(effectivePayload, parentId, draft))
      case _ => changed
    Result(after, effective, EntryPasteSupport.changesMembership(parentId, payload, effective, draft, membership))

  private def membershipDraft(snapshot: MenuBuilderSnapshot, draft: MenuEditDraft,
      outputState: ManagedOutputUiState, flora: FloraCycleIndex): MenuEditDraft =
    if outputState.outputMatcher.isEmpty then draft
    else
      val active = snapshot.assignmentIndex.assignments.filter { assignment =>
        outputState.entryState(assignment, flora) != Some(ManagedOutputResidueState.StaleOutput)
      }
      if active.size == snapshot.assignmentIndex.assignments.size then draft
      else MenuEditDraft(snapshot.assignmentIndex.copy(assignments = active), draft.operations)

  private def origin(payload: EntryTransferPayload, parentId: String, before: MenuEditDraft): MenuReorderOrigin =
    val triggers = payload.entries.flatMap { entry =>
      payload.mode match
        case EntryTransferMode.Move if entry.parentId != parentId =>
          Some(MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, entry.parentId, parentId, entry.entry))
        case EntryTransferMode.Copy if !before.contains(parentId, entry.entry) =>
          Some(MenuPlacementOrderTrigger(MenuPlacementChangeKind.Copy, entry.parentId, parentId, entry.entry))
        case _ => None
    }.distinct
    if triggers.isEmpty then MenuReorderOrigin.Explicit else MenuReorderOrigin.DerivedFromPlacement(triggers)
