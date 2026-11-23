package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedChangeRemoval
import ch.jevans.sc4menu.menu.{DraftAssignmentState, MenuEntryRef, PatchedItemKind}
import ch.jevans.sc4menu.model.Sc4SubmenuProperties

object EntryRowRemovalSupport:
  enum RemovalAction:
    case RemoveFromMenu
    case RemoveManagedDraft(removal: ManagedChangeRemoval)
    case Unavailable

  def actionForRows(rows: Vector[EntryTableRow], entryRef: EntryTableRow => MenuEntryRef): RemovalAction =
    if rows.isEmpty then RemovalAction.Unavailable
    else if rows.forall(canRemoveFromMenu) then RemovalAction.RemoveFromMenu
    else if rows.exists(canRemoveFromMenu) then RemovalAction.Unavailable
    else
      ManagedDraftRemovalSupport.removalForRows(rows, entryRef) match
        case Some(removal) => RemovalAction.RemoveManagedDraft(removal)
        case None          => RemovalAction.Unavailable

  def canRemoveFromMenu(row: EntryTableRow): Boolean =
    row.menuEditable &&
      !row.draftSourcePlaceholder &&
      (row.draftAssignment match
        case Some(assignment) =>
          assignment.state match
            case DraftAssignmentState.CopiedSource =>
              true
            case DraftAssignmentState.Existing =>
              row.patchAssignment.nonEmpty || canRemoveImplicitBuildingParent(row)
            case DraftAssignmentState.Added | DraftAssignmentState.Moved | DraftAssignmentState.CopiedTarget | DraftAssignmentState.Removed =>
              false
        case None =>
          row.patchAssignment.nonEmpty || canRemoveImplicitBuildingParent(row))

  private def canRemoveImplicitBuildingParent(row: EntryTableRow): Boolean =
    row.patchAssignment.isEmpty &&
      row.vanillaEntry.exists(entry =>
        entry.itemKind == PatchedItemKind.Building &&
          entry.sourcePropertyId == Sc4SubmenuProperties.OccupantGroups
      ) &&
      row.menuRelationship.selectableLocations.exists(location => !location.parentId.equalsIgnoreCase(row.parentId))
end EntryRowRemovalSupport
