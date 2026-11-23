package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{DraftChangeImpact, MenuEditDraft, MenuEditOperation, MenuEntryRef}

private[ui] object DraftChangeController:
  trait Host[A]:
    def snapshot: Option[A]
    def currentDraft(value: A): MenuEditDraft
    def showNoChange(): Unit
    def clearManagedHistory(): Unit
    def invalidateAnalysis(invalidation: DraftAnalysisInvalidation, message: String): Unit
    def rememberDisplayRows(rows: Vector[EntryTableRow]): Unit
    def updateSummary(operations: Vector[MenuEditOperation], rows: Vector[EntryTableRow]): Unit
    def schedule(draft: MenuEditDraft, reviews: Vector[(String, MenuEntryRef)]): Unit
    def treeFiltersActive: Boolean
    def refresh(value: A, request: MainWindowRefreshRequest): Unit
    def clearSummary(): Unit
    def resetAnalysis(message: String): Unit
    def undoManaged(): Unit
    def redoManaged(): Unit

/** Ordered local draft effects; physical autosave and managed restoration retain their owners. */
private[ui] final class DraftChangeController[A](state: EntryDraftState, host: DraftChangeController.Host[A]):
  def applyChange(label: String, rows: Vector[EntryTableRow], invalidateAnalysis: Boolean,
      reviews: Vector[(String, MenuEntryRef)])(change: MenuEditDraft => MenuEditDraft): Unit =
    host.snapshot.foreach { value =>
      val before = host.currentDraft(value)
      val after = change(before)
      if after == before then host.showNoChange()
      else
        host.clearManagedHistory()
        state.applyChange(before, after)
        val appended =
          if after.operations.startsWith(before.operations) then after.operations.drop(before.operations.size)
          else Vector.empty
        val impact = DraftChangeImpact.combine(appended)
        val invalidation = Option.when(invalidateAnalysis)(DraftAnalysisInvalidation.forDraftChange(before, after, impact))
        invalidation.foreach(host.invalidateAnalysis(_, I18n.text("draft.status.analysisRefreshNeeded")))
        host.rememberDisplayRows(rows)
        host.updateSummary(appended, rows)
        host.schedule(after, reviews)
        host.refresh(value, MainWindowRefreshRequest.draftChanged(
          I18n.text("draft.status.autosavePending", label), MainWindowMutationDelta.fromDraftImpact(impact),
          treeFiltersActive = host.treeFiltersActive, analysisInvalidation = invalidation))
    }

  def undo(): Unit = state.undo() match
    case None => host.undoManaged()
    case Some(previous) =>
      host.clearSummary()
      host.resetAnalysis(I18n.text("draft.status.undoAnalysisRefreshNeeded"))
      host.schedule(previous, Vector.empty)
      host.snapshot.foreach(value => host.refresh(value,
        MainWindowRefreshRequest.draftChanged(I18n.text("draft.status.undidChange"), refreshTree = true)))

  def redo(): Unit = state.redo() match
    case None => host.redoManaged()
    case Some(next) =>
      host.clearSummary()
      host.resetAnalysis(I18n.text("draft.status.redoAnalysisRefreshNeeded"))
      host.schedule(next, Vector.empty)
      host.snapshot.foreach(value => host.refresh(value,
        MainWindowRefreshRequest.draftChanged(I18n.text("draft.status.redidChange"), refreshTree = true)))
