package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuEditDraft
import java.util.logging.{Level, Logger}
import javax.swing.SwingUtilities
import scala.util.control.NonFatal

/** Guards every rebuild of the editable draft from the saved project.
  *
  * Saving replaces the session's placements with the draft, so an obsolete or empty draft must never stay editable
  * when the rebuild fails. The workspace is withdrawn until a reload restores it from disk.
  */
private[ui] final class SavedDraftRebuild(state: EntryDraftState, transitions: WorkspaceTransitionState,
    withdrawWorkspace: () => Unit, reload: () => Unit, isOpen: () => Boolean, logger: Logger,
    schedule: Runnable => Unit = task => SwingUtilities.invokeLater(task)):
  /** A failed full load passes `reloadOnFailure = false`, so a persistent failure cannot reload forever. */
  def run(reloadOnFailure: Boolean)(rebuild: => MenuEditDraft): MenuEditDraft =
    try rebuild
    catch
      case NonFatal(error) =>
        logger.log(Level.WARNING, s"Saved draft could not be rebuilt; editing is blocked; reload=$reloadOnFailure", error)
        val generation = dropDraft()
        // Queued so the failed command can report its result before the reload resets the session.
        if reloadOnFailure then schedule(() => if isOpen() && generation == transitions.generation then reload())
        withdrawWorkspace()
        throw error

  /** For a load that failed before its draft could be restored. */
  def withdraw(): Unit =
    dropDraft()
    withdrawWorkspace()

  private def dropDraft(): Long =
    state.draft = None
    state.replacesSession = false
    state.clearHistory()
    // A reload can be refused, so running work must become obsolete here or it could restore the workspace.
    transitions.advanceGeneration()
