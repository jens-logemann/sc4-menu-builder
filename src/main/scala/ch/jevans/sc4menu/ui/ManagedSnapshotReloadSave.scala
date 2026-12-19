package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedDraftSaveRequest, ManagedProjectLoad, ManagedProjectSaveOutcome, ManagedProjectSession}
import ch.jevans.sc4menu.menu.MenuEditDraft
import ch.jevans.sc4menu.i18n.I18n
import java.util.logging.Logger
import javax.swing.SwingUtilities

/** Owns one reload save; physical work remains on the caller's existing background worker. */
private[ui] final class ManagedSnapshotReloadSave private (
    session: ManagedProjectSession,
    autosave: ManagedProjectAutosaveController,
    request: ManagedDraftSaveRequest,
    isHostCurrent: () => Boolean,
    currentRecoveryDraft: () => Option[MenuEditDraft],
    logger: Logger
):
  def isCurrent: Boolean = SwingDispatch.onEdtAndWait {
    isHostCurrent() && session.isDraftSaveOriginCurrent(request)
  }

  def save(): ManagedProjectSaveOutcome =
    require(!SwingUtilities.isEventDispatchThread, "Reload persistence must stay off EDT")
    if !isCurrent then return rejected()
    val drained = autosave.drainPendingForExportWithReceiptAndAwait(request.draft,
      () => if session.isDraftSaveOriginCurrent(request) then currentRecoveryDraft() else None,
      restoreDraft = true)
    var physicallySaved = false
    try
      if !drained.admitted || !isCurrent then rejected()
      else
        val result = session.saveCapturedDraftOutcome(request, drained.reviewedLocations,
          isIntentCurrent = () => isCurrent,
          publishIfCurrent = action => SwingDispatch.onEdtAndWait { if isHostCurrent() then action() else false },
          onPersisted = () =>
            physicallySaved = true
            drained.recovery.foreach(_.acknowledge()))
        physicallySaved = result.physicallySaved
        result
    finally
      if physicallySaved then autosave.acknowledgeExportReviews(drained)
      else autosave.restoreExportReviews(drained)

  /** Recheck after reporting: observers may close or replace the workspace. */
  def settle(result: ManagedProjectSaveOutcome)(beforeReload: () => Unit,
      onSaved: ManagedProjectLoad => Unit, onFailure: String => Unit): Unit =
    require(SwingUtilities.isEventDispatchThread, "Reload completion must settle on EDT")
    result match
      case ManagedProjectSaveOutcome.Published(load) =>
        logger.info(s"Saved managed project state before snapshot reload to ${load.path} with ${load.project.changes.size} changes")
        if isCurrent && session.isCurrentLoad(load) then
          beforeReload()
          if isCurrent && session.isCurrentLoad(load) then onSaved(load)
      case _ =>
        val message = result.toEither.swap.toOption.get
        val reason = if result.physicallySaved then "could not be applied" else "failed"
        logger.warning(s"Snapshot reload aborted because managed project autosave $reason: $message")
        if isCurrent then onFailure(message)

  private def rejected(): ManagedProjectSaveOutcome =
    ManagedProjectSaveOutcome.Rejected(I18n.text("managedProject.reload.rejected"))

private[ui] object ManagedSnapshotReloadSave:
  def prepare(session: ManagedProjectSession, autosave: ManagedProjectAutosaveController, draft: MenuEditDraft,
      isHostCurrent: () => Boolean, currentRecoveryDraft: () => Option[MenuEditDraft],
      logger: Logger): ManagedSnapshotReloadSave =
    require(SwingUtilities.isEventDispatchThread, "Reload save intent must be captured before dispatch on EDT")
    ManagedSnapshotReloadSave(session, autosave, session.captureDraftSaveRequest(draft),
      isHostCurrent, currentRecoveryDraft, logger)
