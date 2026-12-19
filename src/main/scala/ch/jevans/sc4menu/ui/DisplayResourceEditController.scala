package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{
  ManagedChangeKind,
  ManagedChangeRemoval,
  ManagedChangeRemovalResult,
  ManagedChangeRemovalSaveOutcome,
  ManagedChangeScope,
  ManagedProjectLoad,
  ManagedProjectSession,
  ManagedProjectSaveOutcome
}
import ch.jevans.sc4menu.menu.MenuEditDraft
import ch.jevans.sc4menu.resource.DisplayResourceTarget
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.control.NonFatal
import java.util.concurrent.ExecutionException
import java.util.logging.{Level, Logger}
import javax.swing.{JFrame, JLabel, JOptionPane, SwingUtilities, SwingWorker}

final class DisplayResourceEditController(
    owner: JFrame,
    managedProjects: ManagedProjectSession,
    currentSnapshot: () => Option[MenuBuilderSnapshot],
    currentDraft: MenuBuilderSnapshot => MenuEditDraft,
    draftReplacesManagedSession: () => Boolean,
    cancelPendingAutosave: () => Unit,
    statusLabel: JLabel,
    logger: Logger,
    captureIsCurrent: Option[() => (() => Boolean)] = None,
    executeSave: Option[SwingWorker[ManagedProjectSaveOutcome, Unit] => Unit] = None,
    executeClear: Option[SwingWorker[ManagedChangeRemovalSaveOutcome, Unit] => Unit] = None,
    showWarning: (JFrame, String, String) => Unit = (owner, message, title) =>
      JOptionPane.showMessageDialog(owner, message, title, JOptionPane.WARNING_MESSAGE),
    isOpen: () => Boolean = () => true
):
  def save(
      request: DisplayResourceEditRequest,
      onComplete: Boolean => Unit,
      refreshAfterSave: () => Unit
  ): Unit =
    currentSnapshot() match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
        onComplete(false)
      case Some(value) =>
        val capturedDraft = currentDraft(value)
        val requestOrigin = managedProjects.captureDisplayResourceSaveRequest(request.target, request.binding,
          request.edits, capturedDraft, draftReplacesManagedSession())
        val capturedHost = captureIsCurrent.fold(() => currentSnapshot().exists(_ eq value))(_())
        val physical = QueuedWorkAdmission(None)
        val launchFailed = AtomicBoolean(false)
        var completed = false
        def complete(saved: Boolean): Unit =
          if !completed then
            completed = true
            onComplete(saved)
        def hostCurrent(): Boolean = !launchFailed.get() && capturedHost()
        def originCurrent(): Boolean = hostCurrent() && managedProjects.isDisplayResourceSaveOriginCurrent(requestOrigin)
        def failAfterSave(error: Throwable, current: () => Boolean): Unit =
          val message = ManagedSaveFollowUpFailure.message(error)
          logger.log(Level.WARNING, "Display edit was saved, but a later step failed", error)
          if current() then statusLabel.setText(message)
          if current() then showWarning(owner, message, I18n.text("displayEditor.displayEdit.title"))
        // Completion and refresh may move the captured host, so only the window and saved load decide presentation.
        def failAfterPublication(error: Throwable, load: ManagedProjectLoad): Unit =
          failAfterSave(error, () => !launchFailed.get() && isOpen() &&
            managedProjects.isDisplayResourceSavePublicationCurrent(requestOrigin, load))
        val worker = new SwingWorker[ManagedProjectSaveOutcome, Unit]:
          override def doInBackground(): ManagedProjectSaveOutcome =
            if !physical.begin() then return ManagedProjectSaveOutcome.Rejected("Display edit dispatch was rejected before execution.")
            try
              def checkHost(): Boolean = SwingDispatch.onEdtAndWait(hostCurrent())
              if !checkHost() || !managedProjects.isDisplayResourceSaveOriginCurrent(requestOrigin) then
                ManagedProjectSaveOutcome.Rejected("Display edit origin changed before autosave drain.")
              else
                cancelPendingAutosave()
                managedProjects.saveCapturedDisplayResourceOutcome(requestOrigin, checkHost,
                  action => SwingDispatch.onEdtAndWait { if hostCurrent() then action() else false })
            finally physical.complete()

          override def done(): Unit =
            var current: () => Boolean = () => originCurrent()
            var savedLoad: Option[ManagedProjectLoad] = None
            def fail(message: String): Unit =
              if current() then showWarning(owner, message, I18n.text("displayEditor.displayEdit.title"))
              if current() then statusLabel.setText(I18n.text("displayEditor.status.notSaved"))
            try
              get() match
                case ManagedProjectSaveOutcome.Published(load) =>
                  savedLoad = Some(load)
                  current = () => hostCurrent() && managedProjects.isDisplayResourceSavePublicationCurrent(requestOrigin, load)
                  if current() then logger.info(s"Saved managed display resource edit for ${request.target.targetTgi.display} at ${load.path}")
                  if current() then complete(true)
                  if current() then SwingUtilities.invokeLater(() =>
                    try if current() then refreshAfterSave()
                    catch case NonFatal(error) => failAfterPublication(error, load))
                case ManagedProjectSaveOutcome.Failed(message) =>
                  if current() then logger.warning(message)
                  fail(message)
                case ManagedProjectSaveOutcome.PublicationFailed(_, error) => failAfterSave(error, current)
                case saved if saved.physicallySaved => logger.info(saved.toEither.swap.toOption.get)
                case _ => ()
            catch
              case NonFatal(error) if savedLoad.nonEmpty => savedLoad.foreach(failAfterPublication(error, _))
              case error: ExecutionException =>
                val cause = Option(error.getCause).getOrElse(error)
                if current() then logger.log(Level.WARNING, "Display edit was not saved", cause)
                fail(Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName))
              case _: InterruptedException =>
                Thread.currentThread().interrupt()
                if current() then statusLabel.setText(I18n.text("displayEditor.status.interrupted"))
            finally complete(false)
        def rejectLaunch(error: Throwable): Nothing =
          launchFailed.set(true)
          physical.abandonQueued()
          if !physical.isRunning then
            try complete(false)
            catch
              case cleanup: InterruptedException =>
                Thread.currentThread().interrupt()
                error.addSuppressed(cleanup)
              case NonFatal(cleanup) => error.addSuppressed(cleanup)
          throw error
        try
          executeSave match
            case Some(dispatch) => dispatch(worker)
            case None => worker.execute()
        catch
          case error: InterruptedException =>
            Thread.currentThread().interrupt()
            rejectLaunch(error)
          case NonFatal(error) => rejectLaunch(error)

  def clear(
      target: DisplayResourceTarget,
      successMessage: String,
      emptyMessage: String,
      onCleared: (MenuBuilderSnapshot, ManagedChangeRemovalResult, String) => Unit
  ): Unit =
    currentSnapshot() match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(value) =>
        val removal = ManagedChangeRemoval(
          ManagedChangeScope.ResourceTarget(target),
          Set(ManagedChangeKind.ResourceEdit)
        )
        val draft = currentDraft(value)
        val replaceCurrentSession = draftReplacesManagedSession()
        val request = managedProjects.captureChangeRemovalSaveRequest(removal, draft, replaceCurrentSession)
        val capturedHost = captureIsCurrent.fold(() => currentSnapshot().exists(_ eq value))(_())
        val physical = QueuedWorkAdmission(None)
        val launchFailed = AtomicBoolean(false)
        def hostCurrent(): Boolean = !launchFailed.get() && capturedHost()
        def originCurrent(): Boolean = hostCurrent() && managedProjects.isChangeRemovalSaveOriginCurrent(request)
        statusLabel.setText(I18n.text("displayEditor.status.clearing"))
        def failAfterSave(error: Throwable, load: ManagedProjectLoad): Unit =
          // The callback may already have withdrawn the workspace, so only the window and saved load decide presentation.
          def presentable(): Boolean = !launchFailed.get() && isOpen() &&
            managedProjects.isChangeRemovalSavePublicationCurrent(request, load)
          val message = ManagedSaveFollowUpFailure.message(error)
          logger.log(Level.WARNING, "Display edit was cleared, but a later step failed", error)
          if presentable() then statusLabel.setText(message)
          if presentable() then showWarning(owner, message, I18n.text("displayEditor.displayEdit.title"))
        val worker = new SwingWorker[ManagedChangeRemovalSaveOutcome, Unit]:
          override def doInBackground(): ManagedChangeRemovalSaveOutcome =
            if !physical.begin() then return ManagedChangeRemovalSaveOutcome.Rejected("Display clear dispatch was rejected before execution.")
            try
              def checkHost(): Boolean = SwingDispatch.onEdtAndWait(hostCurrent())
              if !checkHost() || !managedProjects.isChangeRemovalSaveOriginCurrent(request) then
                ManagedChangeRemovalSaveOutcome.Rejected("Display clear origin changed before autosave drain.")
              else
                cancelPendingAutosave()
                managedProjects.saveCapturedChangeRemovalOutcome(request, checkHost,
                  action => SwingDispatch.onEdtAndWait { if hostCurrent() then action() else false })
            finally physical.complete()

          override def done(): Unit =
            var current: () => Boolean = () => originCurrent()
            var savedLoad: Option[ManagedProjectLoad] = None
            def fail(message: String): Unit =
              if current() then showWarning(owner, message, I18n.text("displayEditor.displayEdit.title"))
              if current() then statusLabel.setText(I18n.text("displayEditor.status.notCleared"))
            try
              get() match
                case ManagedChangeRemovalSaveOutcome.Saved(ManagedProjectSaveOutcome.Published(load), result) =>
                  savedLoad = Some(load)
                  current = () => hostCurrent() && managedProjects.isChangeRemovalSavePublicationCurrent(request, load)
                  if current() then logger.info(s"Cleared managed display resource edit for ${target.targetTgi.display}; affected=${result.affectedChanges}")
                  if current() then onCleared(value, result.copy(project = load.project), successMessage)
                case ManagedChangeRemovalSaveOutcome.Unchanged(_) =>
                  if current() then statusLabel.setText(emptyMessage)
                case ManagedChangeRemovalSaveOutcome.Saved(ManagedProjectSaveOutcome.Failed(message), _) =>
                  if current() then logger.warning(message)
                  fail(message)
                case ManagedChangeRemovalSaveOutcome.Saved(saved, _) if saved.physicallySaved =>
                  logger.info(saved.toEither.swap.toOption.get)
                case _ => ()
            catch
              case NonFatal(error) if savedLoad.nonEmpty => savedLoad.foreach(failAfterSave(error, _))
              case error: ExecutionException =>
                val cause = Option(error.getCause).getOrElse(error)
                if current() then logger.log(Level.WARNING, "Display edit was not cleared", cause)
                fail(Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName))
              case _: InterruptedException =>
                Thread.currentThread().interrupt()
                if current() then statusLabel.setText(I18n.text("displayEditor.status.clearInterrupted"))
        def rejectLaunch(error: Throwable): Nothing =
          launchFailed.set(true)
          physical.abandonQueued()
          throw error
        try
          executeClear match
            case Some(dispatch) => dispatch(worker)
            case None => worker.execute()
        catch
          case error: InterruptedException =>
            Thread.currentThread().interrupt()
            rejectLaunch(error)
          case NonFatal(error) => rejectLaunch(error)
