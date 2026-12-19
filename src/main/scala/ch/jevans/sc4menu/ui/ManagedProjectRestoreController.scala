package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSaveOutcome, ManagedProjectSession, ManagedProjectSaveRequest}
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

/** Captures history intent before draining autosave; physical IO never runs on EDT. */
private[ui] final class ManagedProjectRestoreController(
    session: ManagedProjectSession,
    drainAutosave: () => Unit,
    busy: MainWindowBusySlot,
    isOpen: () => Boolean,
    logger: Logger,
    execute: Option[SwingWorker[ManagedProjectSaveOutcome, Unit] => Unit] = None
):
  private val worker = GeneratedOutputRefreshWorker[ManagedProjectSaveOutcome](busy, isOpen, execute)
  private var revision = 0L

  def retire(): Unit =
    requireEdt()
    revision += 1
    worker.retire()

  def start(project: ManagedMenuProject, message: String, isHostCurrent: () => Boolean,
      onAccepted: (ManagedProjectLoad, () => Boolean) => Unit,
      onFailure: (ManagedProjectRestoreFailure, () => Boolean) => Unit): Boolean =
    prepare(project, message, isHostCurrent, onAccepted, onFailure, allowDraftSuccessors = true)()

  /** Strict repairs capture before confirmation; dispatch cannot acquire a newer workspace. */
  def prepare(project: ManagedMenuProject, message: String, isHostCurrent: () => Boolean,
      onAccepted: (ManagedProjectLoad, () => Boolean) => Unit, onFailure: (ManagedProjectRestoreFailure, () => Boolean) => Unit,
      allowDraftSuccessors: Boolean = false): () => Boolean =
    requireEdt()
    val request = session.captureProjectSaveRequest(project, allowDraftSuccessors)
    () => startCaptured(request, message, isHostCurrent, onAccepted, onFailure)

  private def startCaptured(request: ManagedProjectSaveRequest, message: String, isHostCurrent: () => Boolean,
      onAccepted: (ManagedProjectLoad, () => Boolean) => Unit, onFailure: (ManagedProjectRestoreFailure, () => Boolean) => Unit): Boolean =
    requireEdt()
    if !isOpen() || !isHostCurrent() || !session.isProjectSaveOriginCurrent(request) then return false
    revision += 1
    val capturedRevision = revision
    def current(): Boolean = capturedRevision == revision && isOpen() && isHostCurrent()
    var saved = false
    val unreported = AtomicReference[Option[ManagedProjectSaveOutcome]](None)
    def reportUnapplied(): Unit = unreported.getAndSet(None).foreach {
      case ManagedProjectSaveOutcome.PublicationFailed(load, error) =>
        logger.log(Level.WARNING, s"Managed restore was saved to ${load.path}, but could not be applied", error)
      case ManagedProjectSaveOutcome.Published(load) => logUnapplied(load)
      case ManagedProjectSaveOutcome.Unpublished(load) => logUnapplied(load)
      case _ => ()
    }
    worker.start(message,
      build = () =>
        def check(): Boolean = SwingDispatch.onEdtAndWait(current())
        if !check() || !session.isProjectSaveOriginCurrent(request) then
          ManagedProjectSaveOutcome.Rejected("Managed restore origin changed before autosave drain.")
        else
          drainAutosave()
          val outcome = session.saveCapturedProjectOutcome(request, isIntentCurrent = () => check(),
            publishIfCurrent = action => SwingDispatch.onEdtAndWait { if current() then action() else false })
          if outcome.physicallySaved then unreported.set(Some(outcome))
          outcome,
      isCurrent = () => current(),
      onResult = (result, guard) =>
        saved = result.physicallySaved
        result match
          case ManagedProjectSaveOutcome.Published(load) =>
            if guard() && session.isCurrentLoad(load) then
              unreported.set(None)
              try onAccepted(load, () => guard() && session.isCurrentLoad(load))
              catch
                // Acceptance may already have advanced the host draft, so only the window and saved load decide presentation.
                case NonFatal(error) => onFailure(ManagedProjectRestoreFailure.AfterSave(error),
                  () => capturedRevision == revision && isOpen() && session.isCurrentLoad(load))
          case _ => if guard() then
            unreported.set(None)
            ManagedProjectRestoreFailure.from(result).foreach(onFailure(_, guard)),
      onFailure = (error, guard) =>
        if guard() then onFailure(
          if saved then ManagedProjectRestoreFailure.AfterSave(error)
          else ManagedProjectRestoreFailure.NotSaved(Option(error.getMessage).getOrElse(error.getClass.getSimpleName)), guard),
      // Runs after every settlement, including obsolete results that never reach the callbacks above.
      abandonQueued = () => reportUnapplied())

  private def logUnapplied(load: ManagedProjectLoad): Unit =
    logger.info(s"Managed restore was saved to ${load.path}, but the window or session changed before it could be applied")

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Managed restore lifecycle must run on EDT")
