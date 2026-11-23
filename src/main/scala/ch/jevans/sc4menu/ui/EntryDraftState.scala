package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuEditDraft

/** Window edit intent and monotonic publication fence, including undo/redo ABA. */
final class EntryDraftState:
  private var value: Option[MenuEditDraft] = None
  private var replacement = false
  private var epoch = 0L
  private var undoStack = Vector.empty[MenuEditDraft]
  private var redoStack = Vector.empty[MenuEditDraft]

  def draft: Option[MenuEditDraft] = value
  def replacesSession: Boolean = replacement
  def revision: Long = epoch
  def canUndo: Boolean = undoStack.nonEmpty
  def canRedo: Boolean = redoStack.nonEmpty

  /** Reset history independently of draft publication, as on snapshot/managed load. */
  def clearHistory(): Unit =
    undoStack = Vector.empty
    redoStack = Vector.empty

  /** Record an already computed change and publish exactly one successor epoch. */
  def applyChange(before: MenuEditDraft, after: MenuEditDraft): Boolean =
    if after == before then false
    else
      undoStack = undoStack :+ before
      redoStack = Vector.empty
      replaceDraft(after)
      true

  def undo(): Option[MenuEditDraft] =
    undoStack.lastOption.map { previous =>
      value.foreach(current => redoStack = redoStack :+ current)
      undoStack = undoStack.dropRight(1)
      draft = Some(previous)
      replacesSession = true
      previous
    }

  def redo(): Option[MenuEditDraft] =
    redoStack.lastOption.map { next =>
      value.foreach(current => undoStack = undoStack :+ current)
      redoStack = redoStack.dropRight(1)
      draft = Some(next)
      replacesSession = true
      next
    }

  def invalidate(): Unit = epoch += 1

  def draft_=(next: Option[MenuEditDraft]): Unit =
    value = next
    epoch += 1

  def replacesSession_=(next: Boolean): Unit =
    replacement = next
    epoch += 1

  /** One logical publication used by the paste successor fence. */
  def replaceDraft(next: MenuEditDraft): Unit =
    value = Some(next)
    replacement = true
    epoch += 1
