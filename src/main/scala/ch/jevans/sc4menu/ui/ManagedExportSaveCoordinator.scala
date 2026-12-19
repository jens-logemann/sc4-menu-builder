package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedProjectLoad, ManagedProjectSession, ManagedProjectSaveOutcome}
import ch.jevans.sc4menu.menu.MenuEditDraft
import java.nio.file.Path
import java.util.logging.{Level, Logger}
import javax.swing.SwingUtilities
import scala.util.control.NonFatal

/** Captures on EDT, persists in the background, and settles only current host intent on EDT. */
private[ui] final class ManagedExportSaveCoordinator(
    session: ManagedProjectSession,
    drain: (MenuEditDraft, () => Option[MenuEditDraft]) => ManagedExportAutosaveDrain,
    logger: Logger,
    onAccepted: ManagedProjectLoad => Unit,
    acknowledge: ManagedExportAutosaveDrain => Unit = _ => (),
    restore: ManagedExportAutosaveDrain => Unit = _ => ()
):
  def prepare(draft: Option[MenuEditDraft], replaceCurrentSession: Boolean, preserveDraftOverlay: Boolean,
      isHostCurrent: () => Boolean,
      currentRecoveryDraft: () => Option[MenuEditDraft] = () => None): Path => Vector[String] =
    require(SwingUtilities.isEventDispatchThread, "Export save intent must be captured on EDT")
    val request = draft.map(value => session.captureExportSaveRequest(value, replaceCurrentSession, preserveDraftOverlay))
    def current(): Boolean = SwingDispatch.onEdtAndWait(isHostCurrent())
    output =>
      require(!SwingUtilities.isEventDispatchThread, "Export project persistence must stay off EDT")
      request match
        case None => Vector(I18n.text("managedProject.saveAfterExport.noSnapshot"))
        case Some(captured) =>
          if !current() then rejected()
          else
            val drained = drain(captured.draft, () =>
              if session.canRestoreCapturedExportReviews(captured) then currentRecoveryDraft() else None)
            var physicallySaved = false
            var recoveryPrepared = false
            def recover(): Unit =
              if !physicallySaved && !recoveryPrepared then
                recoveryPrepared = true
                restore(drained)
            try
              if !drained.admitted || !current() then
                recover()
                rejected()
              else
                val acknowledged = drained.publication.filter { publication =>
                  val before = publication.attempt.draft
                  (before eq captured.draft) || ((before.base eq captured.draft.base) && before.operations == captured.draft.operations)
                }.map(_.load)
                val result = session.saveCapturedAfterExportOutcome(captured, output, drained.reviewedLocations, acknowledged,
                  isIntentCurrent = () => current(),
                  publishIfCurrent = action => SwingDispatch.onEdtAndWait { if isHostCurrent() then action() else false },
                  onPersisted = () =>
                    physicallySaved = true
                    drained.recovery.foreach(_.acknowledge()))
                physicallySaved = result.physicallySaved
                if physicallySaved then acknowledge(drained) else recover()
                result match
                  case ManagedProjectSaveOutcome.Published(load) =>
                    logger.info(s"Saved managed project state to ${load.path} with ${load.project.changes.size} changes")
                    try
                      SwingDispatch.onEdtAndWait {
                        if isHostCurrent() && session.isCurrentLoad(load) then onAccepted(load)
                      }
                      Vector.empty
                    catch
                      case NonFatal(error) =>
                        logger.log(Level.WARNING, "Managed project was saved after export, but a later step failed", error)
                        Vector(ManagedSaveFollowUpFailure.message(error))
                  case ManagedProjectSaveOutcome.PublicationFailed(_, error) =>
                    logger.log(Level.WARNING, "Managed export publication failed after persistence", error)
                    ManagedSaveFollowUpFailure.unapplied(result).toVector
                  case ManagedProjectSaveOutcome.Unpublished(_) =>
                    logger.warning(result.toEither.swap.toOption.get)
                    ManagedSaveFollowUpFailure.unapplied(result).toVector
                  case _ => warning(result.toEither.swap.toOption.get)
            finally recover()

  private def rejected(): Vector[String] =
    warning("Managed export registration was rejected because its captured workspace intent changed.")

  private def warning(message: String): Vector[String] =
    logger.warning(message)
    Vector(I18n.text("managedProject.saveAfterExport.failed", message))
