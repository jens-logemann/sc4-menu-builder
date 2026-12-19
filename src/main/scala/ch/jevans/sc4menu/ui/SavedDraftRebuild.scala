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
    withdrawWorkspace: () => Unit, reload: Boolean => Unit, isOpen: () => Boolean, logger: Logger,
    schedule: Runnable => Unit = task => SwingUtilities.invokeLater(task)):
  private var refreshing = false

  /** A failed full load passes `reloadOnFailure = false`, so a persistent failure cannot reload forever. */
  def run(reloadOnFailure: Boolean)(rebuild: => MenuEditDraft): MenuEditDraft =
    try rebuild
    catch
      case NonFatal(error) =>
        fail(s"Saved draft could not be rebuilt; editing is blocked; reload=$reloadOnFailure", error, reloadOnFailure)
        throw error

  /** Installs a refreshed snapshot whose edits are all saved; a partly installed one is replaced by a reload.
    *
    * That reload scans Plugins again, because the cached file list may not include the new output yet.
    */
  def refresh(install: => Unit): Unit =
    val generation = transitions.generation
    refreshing = true
    try install
    catch
      case NonFatal(error) =>
        // A moved generation means the workspace was already withdrawn or replaced.
        if generation == transitions.generation then
          fail("Refreshed snapshot could not be installed; reloading", error, reloadOnFailure = true)
        else logger.log(Level.WARNING, "Snapshot refresh stopped after the workspace had already changed", error)
    finally refreshing = false

  /** For a load that failed before its draft could be restored. */
  def withdraw(): Unit =
    dropDraft()
    withdrawWorkspace()

  private def fail(message: String, error: Throwable, reloadOnFailure: Boolean): Unit =
    logger.log(Level.WARNING, message, error)
    val generation = dropDraft()
    val forcePluginScan = refreshing
    // Queued so the failed command can report its result before the reload resets the session.
    if reloadOnFailure then schedule(() => if isOpen() && generation == transitions.generation then reload(forcePluginScan))
    withdrawWorkspace()

  private def dropDraft(): Long =
    state.draft = None
    state.replacesSession = false
    state.clearHistory()
    // A reload can be refused, so running work must become obsolete here or it could restore the workspace.
    transitions.advanceGeneration()
