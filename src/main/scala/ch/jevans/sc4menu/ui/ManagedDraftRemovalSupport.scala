package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeRemoval, ManagedChangeScope, ManagedMenuOperation}
import ch.jevans.sc4menu.menu.{DraftAssignmentState, MenuEntryRef}

object ManagedDraftRemovalSupport:
  def removalForRows(rows: Vector[EntryTableRow], entryRef: EntryTableRow => MenuEntryRef): Option[ManagedChangeRemoval] =
    removalForParentDraftStates(
      rows.flatMap(row => row.draftAssignment.map(assignment => (row.parentId, entryRef(row), assignment.state))),
      expectedCount = rows.size
    )

  def removalForDraftStates(
      states: Vector[(MenuEntryRef, DraftAssignmentState)],
      expectedCount: Int
  ): Option[ManagedChangeRemoval] =
    val candidates = states.flatMap { case (entry, state) => removalKind(state).map(entry -> _) }
    Option.when(expectedCount > 0 && candidates.size == expectedCount) {
      val entries = distinctEntries(candidates.map(_._1))
      val kinds = candidates.map(_._2).toSet
      val scope =
        if entries.size == 1 then ManagedChangeScope.Entry(entries.head)
        else ManagedChangeScope.Entries(entries.toSet)
      ManagedChangeRemoval(scope, kinds)
    }

  def removalForParentDraftStates(
      states: Vector[(String, MenuEntryRef, DraftAssignmentState)],
      expectedCount: Int
  ): Option[ManagedChangeRemoval] =
    val candidates = states.flatMap { case (parentId, entry, state) => removalKind(state).map(kind => (parentId, entry, kind)) }
    Option.when(expectedCount > 0 && candidates.size == expectedCount) {
      val entries = distinctEntries(candidates.map(_._2))
      val kinds = candidates.map(_._3).toSet
      val parentIds = candidates.map(_._1).distinct
      val scope =
        if parentIds.size == 1 then ManagedChangeScope.Menu(parentIds.head, entries.toSet)
        else if entries.size == 1 then ManagedChangeScope.Entry(entries.head)
        else ManagedChangeScope.Entries(entries.toSet)
      ManagedChangeRemoval(scope, kinds)
    }

  def removalKind(state: DraftAssignmentState): Option[ManagedChangeKind] =
    state match
      case DraftAssignmentState.Added        => Some(ManagedChangeKind.Add)
      case DraftAssignmentState.Moved        => Some(ManagedChangeKind.Move)
      case DraftAssignmentState.CopiedSource => Some(ManagedChangeKind.Copy)
      case DraftAssignmentState.CopiedTarget => Some(ManagedChangeKind.Copy)
      case DraftAssignmentState.Removed      => Some(ManagedChangeKind.Remove)
      case DraftAssignmentState.Existing     => None

  private def distinctEntries(entries: Vector[MenuEntryRef]): Vector[MenuEntryRef] =
    entries.foldLeft(Vector.empty[MenuEntryRef]) { (distinct, entry) =>
      if distinct.exists(ManagedMenuOperation.sameEntry(_, entry)) then distinct else distinct :+ entry
    }
