package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSaveOutcome, ManagedProjectSession, ManagedProjectSaveRequest}
import javax.swing.{SwingUtilities, SwingWorker}

/** Captures history intent before draining autosave; physical IO never runs on EDT. */
private[ui] final class ManagedProjectRestoreController(
    session: ManagedProjectSession,
    drainAutosave: () => Unit,
    busy: MainWindowBusySlot,
    isOpen: () => Boolean,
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
      onFailure: (String, () => Boolean) => Unit): Boolean =
    prepare(project, message, isHostCurrent, onAccepted, onFailure, allowDraftSuccessors = true)()

  /** Strict repairs capture before confirmation; dispatch cannot acquire a newer workspace. */
  def prepare(project: ManagedMenuProject, message: String, isHostCurrent: () => Boolean,
      onAccepted: (ManagedProjectLoad, () => Boolean) => Unit, onFailure: (String, () => Boolean) => Unit,
      allowDraftSuccessors: Boolean = false): () => Boolean =
    requireEdt()
    val request = session.captureProjectSaveRequest(project, allowDraftSuccessors)
    () => startCaptured(request, message, isHostCurrent, onAccepted, onFailure)

  private def startCaptured(request: ManagedProjectSaveRequest, message: String, isHostCurrent: () => Boolean,
      onAccepted: (ManagedProjectLoad, () => Boolean) => Unit, onFailure: (String, () => Boolean) => Unit): Boolean =
    requireEdt()
    if !isOpen() || !isHostCurrent() || !session.isProjectSaveOriginCurrent(request) then return false
    revision += 1
    val capturedRevision = revision
    def current(): Boolean = capturedRevision == revision && isOpen() && isHostCurrent()
    worker.start(message,
      build = () =>
        def check(): Boolean = SwingDispatch.onEdtAndWait(current())
        if !check() || !session.isProjectSaveOriginCurrent(request) then
          ManagedProjectSaveOutcome.Rejected("Managed restore origin changed before autosave drain.")
        else
          drainAutosave()
          session.saveCapturedProjectOutcome(request, isIntentCurrent = () => check(),
            publishIfCurrent = action => SwingDispatch.onEdtAndWait { if current() then action() else false }),
      isCurrent = () => current(),
      onResult = (result, guard) => result match
        case ManagedProjectSaveOutcome.Published(load) =>
          if guard() && session.isCurrentLoad(load) then onAccepted(load, () => guard() && session.isCurrentLoad(load))
        case _ => if guard() then onFailure(result.toEither.swap.toOption.get, guard),
      onFailure = (error, guard) =>
        if guard() then onFailure(Option(error.getMessage).getOrElse(error.getClass.getSimpleName), guard))

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Managed restore lifecycle must run on EDT")
