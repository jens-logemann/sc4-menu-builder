package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuEditDraft

object EntryPasteSupport:
  def effectiveEntries(
      targetParentId: String,
      payload: EntryTransferPayload,
      beforeDraft: MenuEditDraft,
      insertIndex: Option[Int]
  ): Vector[EntryTransferEntry] =
    effectiveEntries(targetParentId, payload, beforeDraft, insertIndex, beforeDraft)

  def effectiveEntries(
      targetParentId: String,
      payload: EntryTransferPayload,
      beforeDraft: MenuEditDraft,
      insertIndex: Option[Int],
      membershipDraft: MenuEditDraft
  ): Vector[EntryTransferEntry] =
    payload.entries.filter { entry =>
      payload.mode match
        case EntryTransferMode.Move =>
          if entry.parentId == targetParentId then insertIndex.nonEmpty || isStaleManagedOutput(entry)
          else membershipDraft.contains(entry.parentId, entry.entry) || !membershipDraft.contains(targetParentId, entry.entry)
        case EntryTransferMode.Copy =>
          !membershipDraft.contains(targetParentId, entry.entry) || (entry.parentId == targetParentId && isStaleManagedOutput(entry))
    }

  def changesMembership(
      targetParentId: String,
      payload: EntryTransferPayload,
      effectiveEntries: Vector[EntryTransferEntry],
      beforeDraft: MenuEditDraft
  ): Boolean =
    changesMembership(targetParentId, payload, effectiveEntries, beforeDraft, beforeDraft)

  def changesMembership(
      targetParentId: String,
      payload: EntryTransferPayload,
      effectiveEntries: Vector[EntryTransferEntry],
      beforeDraft: MenuEditDraft,
      membershipDraft: MenuEditDraft
  ): Boolean =
    effectiveEntries.exists { entry =>
      payload.mode match
        case EntryTransferMode.Move => entry.parentId != targetParentId || isStaleManagedOutput(entry)
        case EntryTransferMode.Copy => !membershipDraft.contains(targetParentId, entry.entry) || isStaleManagedOutput(entry)
    }

  def applyMembership(
      draft: MenuEditDraft,
      targetParentId: String,
      payload: EntryTransferPayload,
      effectiveEntries: Vector[EntryTransferEntry]
  ): MenuEditDraft =
    applyMembership(draft, targetParentId, payload, effectiveEntries, draft)

  def applyMembership(
      draft: MenuEditDraft,
      targetParentId: String,
      payload: EntryTransferPayload,
      effectiveEntries: Vector[EntryTransferEntry],
      membershipDraft: MenuEditDraft
  ): MenuEditDraft =
    effectiveEntries.foldLeft(draft) { (next, entry) =>
      payload.mode match
        case EntryTransferMode.Move if entry.parentId == targetParentId && isStaleManagedOutput(entry) =>
          next.add(targetParentId, entry.entry)
        case EntryTransferMode.Move if entry.parentId == targetParentId =>
          next
        case EntryTransferMode.Move =>
          next.move(entry.parentId, targetParentId, entry.entry)
        case EntryTransferMode.Copy if entry.parentId == targetParentId && isStaleManagedOutput(entry) =>
          next.add(targetParentId, entry.entry)
        case EntryTransferMode.Copy =>
          if membershipDraft.contains(targetParentId, entry.entry) then next
          else next.managedCopyPreservingSource(entry.parentId, targetParentId, entry.entry)
    }

  private def isStaleManagedOutput(entry: EntryTransferEntry): Boolean =
    entry.row.exists(_.staleManagedOutput)
