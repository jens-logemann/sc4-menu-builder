package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedProjectSaveOutcome, ManagedProjectSession}
import ch.jevans.sc4menu.menu.MenuEditDraft
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.util.concurrent.atomic.AtomicBoolean
import java.awt.Component
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

private[ui] object WorkspaceReloadAdmission:
  trait Host:
    def isOpen: Boolean
    def snapshot: Option[MenuBuilderSnapshot]
    def config: AppConfig
    def editDraft: Option[MenuEditDraft]
    def replacesSession: Boolean
    def currentDraft(value: MenuBuilderSnapshot): MenuEditDraft
    def retireGeneratedOutput(): Unit
    def beginSave(): MainWindowBusyOperation
    def maintenanceAvailable(): Unit
    def reportFailure(message: String): Unit
    def clearReplacement(): Unit
    def loadNow(forcePluginScan: Boolean): Unit

/** Shared original-intent settings/reload admission; existing owners retain physical persistence. */
private[ui] final class WorkspaceReloadAdmission(transitions: WorkspaceTransitionState,
    session: ManagedProjectSession, autosave: ManagedProjectAutosaveController, logger: Logger,
    host: WorkspaceReloadAdmission.Host,
    presentSettingsSave: (Component, ManagedSnapshotReloadSave, Logger) => Either[String, Unit] = ManagedWorkspaceChangeSave.run,
    execute: Option[SwingWorker[ManagedProjectSaveOutcome, Unit] => Unit] = None):
  private enum Paths:
    case Workspace, OutputAndPlugins
  private final case class Captured(snapshot: Option[MenuBuilderSnapshot], generation: Long, config: AppConfig, paths: Paths):
    def matches(candidate: AppConfig): Boolean = paths match
      case Paths.Workspace => !ManagedWorkspaceChangeSave.pathsChanged(config, candidate)
      case Paths.OutputAndPlugins =>
        config.outputFolder.toAbsolutePath.normalize() == candidate.outputFolder.toAbsolutePath.normalize() &&
          config.pluginsFolder.toAbsolutePath.normalize() == candidate.pluginsFolder.toAbsolutePath.normalize()
    def originMatches: Boolean = snapshot.exists(value => matches(value.config))
    def generationAndPathsCurrent: Boolean = generation == transitions.generation && matches(host.config)
    def workspaceCurrent(fence: transitions.Fence): Boolean =
      transitions.owns(fence) && generation == transitions.generation &&
        snapshot.zip(host.snapshot).exists { (before, now) => before eq now } && matches(host.config)
    def prepare(fence: transitions.Fence, draft: MenuEditDraft,
        admitted: () => Boolean = () => true): ManagedSnapshotReloadSave =
      def current: Boolean = host.isOpen && admitted() && workspaceCurrent(fence) && host.replacesSession &&
        host.snapshot.map(host.currentDraft).exists(value => (value eq draft) ||
          ((value.base eq draft.base) && value.operations == draft.operations))
      ManagedSnapshotReloadSave.prepare(session, autosave, draft, () => current,
        () => if workspaceCurrent(fence) then host.snapshot.map(host.currentDraft) else None, logger)

  private def capture(paths: Paths): Captured = Captured(host.snapshot, transitions.generation, host.config, paths)

  def saveBeforeWorkspaceChange(owner: Component): Either[String, Boolean] =
    requireEdt()
    if !host.isOpen || transitions.isFenced then return Left(I18n.text("managedProject.reload.rejected"))
    if !host.replacesSession || host.editDraft.isEmpty then return Right(false)
    val draft = host.editDraft.get
    val captured = capture(Paths.Workspace)
    if !captured.originMatches then return Left(I18n.text("managedProject.reload.workspaceChanged"))
    val fence = transitions.acquireFence()
    try presentSettingsSave(owner, captured.prepare(fence, draft), logger).map(_ => true)
    finally transitions.release(fence)

  def load(forcePluginScan: Boolean): Unit =
    requireEdt()
    if !host.isOpen then return
    host.retireGeneratedOutput()
    if transitions.isFenced then return
    if host.replacesSession then
      host.editDraft match
        case Some(draft) =>
          saveBeforeReload(forcePluginScan, draft)
          return
        case None => ()
    host.loadNow(forcePluginScan)

  private def saveBeforeReload(forcePluginScan: Boolean, draft: MenuEditDraft): Unit =
    val captured = capture(Paths.OutputAndPlugins)
    if !captured.originMatches then
      val message = I18n.text("managedProject.reload.workspaceChanged")
      logger.warning(message)
      if host.isOpen && captured.generationAndPathsCurrent then
        host.reportFailure(I18n.text("managedProject.status.autosaveFailed", message))
      return
    val fence = transitions.acquireFence()
    val physical = QueuedWorkAdmission(None)
    val launchFailed = AtomicBoolean(false)
    var busy: Option[MainWindowBusyOperation] = None
    def finishFailed(): Unit =
      try
        if host.isOpen && captured.workspaceCurrent(fence) then host.maintenanceAvailable()
      finally
        try transitions.release(fence)
        finally busy.foreach(_.finish())
    try
      val request = captured.prepare(fence, draft, () => !launchFailed.get())
      val operation = host.beginSave()
      busy = Some(operation)
      val worker = new SwingWorker[ManagedProjectSaveOutcome, Unit]:
        override def doInBackground(): ManagedProjectSaveOutcome =
          if !physical.begin() then return ManagedProjectSaveOutcome.Rejected(I18n.text("managedProject.reload.rejected"))
          try request.save()
          finally physical.complete()
        override def done(): Unit =
          if launchFailed.get() then finishFailed()
          else
            var saved = false
            try
              val outcome = get()
              saved = outcome.physicallySaved
              request.settle(outcome)(
                beforeReload = () => operation.finish(I18n.text("managedProject.status.autosaved")),
                onSaved = _ =>
                  host.clearReplacement()
                  host.loadNow(forcePluginScan),
                onFailure = _ =>
                  if request.isCurrent then host.maintenanceAvailable()
                  val status = ManagedSaveFollowUpFailure.autosaveStatus(outcome)
                  if request.isCurrent then host.reportFailure(status)
                  if request.isCurrent then operation.finish(status))
            catch
              case NonFatal(error) =>
                val root = Option(error.getCause).getOrElse(error)
                logger.log(Level.WARNING, if saved then "Managed project was saved, but the snapshot reload failed"
                  else "Snapshot reload aborted because managed project autosave failed", root)
                // The save already cleared the replacement intent, so only the window and fence decide presentation.
                if saved && host.isOpen && transitions.owns(fence) then
                  host.maintenanceAvailable()
                  host.reportFailure(ManagedSaveFollowUpFailure.message(root))
                if request.isCurrent then host.maintenanceAvailable()
            finally
              transitions.release(fence)
              operation.finish()
      execute match
        case Some(dispatch) => dispatch(worker)
        case None => worker.execute()
    catch
      case error: InterruptedException =>
        Thread.currentThread().interrupt()
        abandonFailedLaunch(error, launchFailed, physical, () => finishFailed())
      case NonFatal(error) => abandonFailedLaunch(error, launchFailed, physical, () => finishFailed())

  private def abandonFailedLaunch(error: Throwable, failed: AtomicBoolean, physical: QueuedWorkAdmission,
      finish: () => Unit): Nothing =
    failed.set(true)
    physical.abandonQueued()
    // Dispatch can throw after starting the worker. Its completion retains running physical ownership.
    if !physical.isRunning then
      try finish()
      catch
        case cleanup: InterruptedException =>
          Thread.currentThread().interrupt()
          error.addSuppressed(cleanup)
        case NonFatal(cleanup) => error.addSuppressed(cleanup)
    throw error

  private def requireEdt(): Unit = require(SwingUtilities.isEventDispatchThread, "Workspace reload admission belongs to EDT")
