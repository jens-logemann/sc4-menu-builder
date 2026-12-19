package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{
  ManagedButtonRemovalDisposition,
  ManagedButtonRemovalResult,
  ManagedChangeRemoval,
  ManagedChangeRemovalPreview,
  ManagedChangeRemovalResult,
  ManagedChangeRemovalSaveOutcome,
  ManagedCreatedButtonRemovalSaveOutcome,
  ManagedProjectLoad,
  ManagedProjectSaveOutcome,
  ManagedChangeScope,
  ManagedProjectSession
}
import ch.jevans.sc4menu.menu.{MenuButtonRef, MenuEditDraft}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.control.NonFatal
import java.util.concurrent.ExecutionException
import java.util.logging.{Level, Logger}
import javax.swing.{JFrame, JOptionPane, SwingWorker}

final class ManagedChangeRemovalController(
    owner: JFrame,
    managedProjects: ManagedProjectSession,
    currentSnapshot: () => Option[MenuBuilderSnapshot],
    currentDraft: MenuBuilderSnapshot => MenuEditDraft,
    draftReplacesManagedSession: () => Boolean,
    cancelPendingAutosave: () => Unit,
    parentLabel: (MenuBuilderSnapshot, String) => String,
    onRemoved: (MenuBuilderSnapshot, ManagedChangeRemovalResult) => Unit,
    statusLabel: PulsingLabel,
    logger: Logger,
    confirmRemoval: (JFrame, ManagedChangeRemoval, String, ManagedChangeRemovalPreview) => Boolean =
      (owner, removal, scopeLabel, preview) => ManagedChangeRemovalDialog.confirm(owner, removal, scopeLabel, preview),
    executeSave: Option[SwingWorker[ManagedChangeRemovalSaveOutcome, Unit] => Unit] = None,
    captureIsCurrent: Option[() => (() => Boolean)] = None,
    beginBusy: Option[String => (Option[String] => Unit)] = None,
    chooseButtonRemoval: (JFrame, String, ManagedButtonRemovalResult, ManagedButtonRemovalResult) => Option[ManagedButtonRemovalDisposition] =
      ManagedCreatedButtonRemovalDialog.choose,
    showWarning: (JFrame, String, String) => Unit = (owner, message, title) =>
      JOptionPane.showMessageDialog(owner, message, title, JOptionPane.WARNING_MESSAGE),
    isOpen: () => Boolean = () => true
):
  def preview(removal: ManagedChangeRemoval): ManagedChangeRemovalPreview =
    currentSnapshot() match
      case None =>
        ManagedChangeRemovalPreview.Empty
      case Some(snapshot) =>
        managedProjects.previewRemoveChanges(
          removal,
          currentDraft(snapshot),
          replaceCurrentSession = draftReplacesManagedSession()
        )

  def remove(removal: ManagedChangeRemoval, scopeLabel: String): Unit =
    currentSnapshot() match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(snapshot) =>
        val draft = currentDraft(snapshot)
        val replaceCurrentSession = draftReplacesManagedSession()
        val request = managedProjects.captureChangeRemovalSaveRequest(removal, draft, replaceCurrentSession)
        val hostCurrent = captureHost(snapshot)
        def originCurrent(): Boolean = hostCurrent() && managedProjects.isChangeRemovalSaveOriginCurrent(request)
        val previewResult = managedProjects.previewRemoveChanges(removal, draft, replaceCurrentSession)
        if previewResult.affectedChanges == 0 then
          if originCurrent() then statusLabel.setText(I18n.text("managedChange.status.noMatchingChanges"))
        else if confirmRemoval(owner, removal, scopeLabelFor(snapshot, removal.scope, scopeLabel), previewResult) && originCurrent() then
          runManagedSave(snapshot, hostCurrent, () => managedProjects.isChangeRemovalSaveOriginCurrent(request),
            load => managedProjects.isChangeRemovalSavePublicationCurrent(request, load),
            I18n.text("managedChange.status.removing"), I18n.text("managedChange.confirm.title"),
            I18n.text("managedChange.status.noMatchingChanges"))(
            (checkHost, publish) => managedProjects.saveCapturedChangeRemovalOutcome(request, checkHost, publish)) { result =>
            logger.info(
              s"Removed ${result.affectedChanges} managed change(s); " +
                s"removed=${result.removedChanges.size}; updated=${result.updatedChanges.size}")
          }

  def removeCreatedButton(button: MenuButtonRef, buttonLabel: String): Unit =
    currentSnapshot() match
      case None =>
        statusLabel.setText(I18n.text("status.noMenuSnapshot"))
      case Some(snapshot) =>
        val draft = currentDraft(snapshot)
        val replaceCurrentSession = draftReplacesManagedSession()
        val request = managedProjects.captureCreatedButtonRemovalSaveRequest(button, draft, replaceCurrentSession)
        val hostCurrent = captureHost(snapshot)
        def originCurrent(): Boolean = hostCurrent() && managedProjects.isCreatedButtonRemovalSaveOriginCurrent(request)
        val removePreview = managedProjects.previewRemoveCreatedButton(
          button, ManagedButtonRemovalDisposition.RemoveContainedChanges, draft, replaceCurrentSession)
        if removePreview.directMatches == 0 then
          if originCurrent() then statusLabel.setText(I18n.text("managedChange.status.buttonNotManagedCreation"))
          return
        val orphanPreview = managedProjects.previewRemoveCreatedButton(
          button, ManagedButtonRemovalDisposition.OrphanContainedEntries, draft, replaceCurrentSession)
        chooseButtonRemoval(owner, buttonLabel, removePreview, orphanPreview) match
          case Some(disposition) if originCurrent() =>
            runManagedSave(snapshot, hostCurrent, () => managedProjects.isCreatedButtonRemovalSaveOriginCurrent(request),
              load => managedProjects.isCreatedButtonRemovalSavePublicationCurrent(request, load),
              I18n.text("managedButtonRemove.status.removing"), I18n.text("managedButtonRemove.title"),
              I18n.text("managedChange.status.noMatchingButton"))((checkHost, publish) =>
              managedProjects.saveCapturedCreatedButtonRemovalOutcome(request, disposition, checkHost, publish) match
                case ManagedCreatedButtonRemovalSaveOutcome.Saved(persistence, result) =>
                  ManagedChangeRemovalSaveOutcome.Saved(persistence, changeRemovalResult(result))
                case ManagedCreatedButtonRemovalSaveOutcome.Unchanged(result) =>
                  ManagedChangeRemovalSaveOutcome.Unchanged(changeRemovalResult(result))
                case ManagedCreatedButtonRemovalSaveOutcome.Rejected(message) =>
                  ManagedChangeRemovalSaveOutcome.Rejected(message)) { result =>
              logger.info(
                s"Removed managed created button ${button.entryTgi.display}; " +
                  s"removed=${result.removedChanges.size}; orphaned=${result.updatedChanges.size}; disposition=$disposition")
            }
          case _ => ()

  private def scopeLabelFor(snapshot: MenuBuilderSnapshot, scope: ManagedChangeScope, fallback: String): String =
    ManagedChangeUi.removalScopeLabel(scope, fallback, parentId => parentLabel(snapshot, parentId))

  private def changeRemovalResult(result: ManagedButtonRemovalResult): ManagedChangeRemovalResult =
    ManagedChangeRemovalResult(
      project = result.project,
      removedChanges = result.removedChanges,
      updatedChanges = result.orphanedChanges,
      directMatches = result.directMatches,
      previousProject = result.previousProject
    )

  private def captureHost(snapshot: MenuBuilderSnapshot): () => Boolean =
    captureIsCurrent.fold(() => currentSnapshot().exists(_ eq snapshot))(_())

  private def runManagedSave(snapshot: MenuBuilderSnapshot, capturedHost: () => Boolean,
      capturedOrigin: () => Boolean, publicationCurrent: ManagedProjectLoad => Boolean,
      busyMessage: String, dialogTitle: String, emptyMessage: String)(
      save: (() => Boolean, (() => Boolean) => Boolean) => ManagedChangeRemovalSaveOutcome)(
      logSaved: ManagedChangeRemovalResult => Unit): Unit =
    val finish = beginBusy match
      case Some(begin) => begin(busyMessage)
      case None =>
        statusLabel.setText(busyMessage)
        statusLabel.setBusy(true)
        (message: Option[String]) =>
          statusLabel.setBusy(false)
          message.foreach(statusLabel.setText)
    val physical = QueuedWorkAdmission(None)
    val launchFailed = AtomicBoolean(false)
    var finished = false
    def settle(message: Option[String]): Unit =
      if !finished then
        finished = true
        finish(message)
    def hostCurrent(): Boolean = !launchFailed.get() && capturedHost()
    def originCurrent(): Boolean = hostCurrent() && capturedOrigin()
    def failAfterSave(error: Throwable, load: ManagedProjectLoad): Unit =
      // The callback may already have withdrawn the workspace, so only the window and saved load decide presentation.
      def presentable(): Boolean = !launchFailed.get() && isOpen() && publicationCurrent(load)
      val message = ManagedSaveFollowUpFailure.message(error)
      logger.log(Level.WARNING, "Managed change was saved, but a later step failed", error)
      if presentable() then settle(Some(message))
      if presentable() then showWarning(owner, message, dialogTitle)
    val worker = new SwingWorker[ManagedChangeRemovalSaveOutcome, Unit]:
      override def doInBackground(): ManagedChangeRemovalSaveOutcome =
        if !physical.begin() then return ManagedChangeRemovalSaveOutcome.Rejected("Managed removal dispatch was rejected before execution.")
        try
          def checkHost(): Boolean = SwingDispatch.onEdtAndWait(hostCurrent())
          if !checkHost() || !capturedOrigin() then
            ManagedChangeRemovalSaveOutcome.Rejected("Managed removal origin changed before autosave drain.")
          else
            cancelPendingAutosave()
            save(checkHost, action => SwingDispatch.onEdtAndWait { if hostCurrent() then action() else false })
        finally physical.complete()

      override def done(): Unit =
        var current: () => Boolean = () => originCurrent()
        var savedLoad: Option[ManagedProjectLoad] = None
        def fail(message: String): Unit =
          if current() then settle(Some(I18n.text("managedChange.status.notSaved")))
          if current() then showWarning(owner, I18n.text("managedChange.error.couldNotSave", message), dialogTitle)
        try
          get() match
            case ManagedChangeRemovalSaveOutcome.Saved(ManagedProjectSaveOutcome.Published(load), result) =>
              savedLoad = Some(load)
              current = () => hostCurrent() && publicationCurrent(load)
              if current() then logSaved(result)
              if current() then onRemoved(snapshot, result.copy(project = load.project))
            case ManagedChangeRemovalSaveOutcome.Unchanged(_) =>
              if current() then settle(Some(emptyMessage))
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
            val message = Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName)
            if current() then logger.log(Level.WARNING, "Managed change save failed", cause)
            fail(message)
          case _: InterruptedException =>
            Thread.currentThread().interrupt()
            if current() then settle(Some(I18n.text("managedChange.status.interrupted", dialogTitle)))
        finally settle(None)
    def rejectLaunch(error: Throwable): Nothing =
      launchFailed.set(true)
      physical.abandonQueued()
      if !physical.isRunning then
        try settle(None)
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

private[ui] final case class ManagedCreatedButtonRemovalChoice(
    labelKey: String,
    disposition: Option[ManagedButtonRemovalDisposition]
)

private[ui] final case class ManagedCreatedButtonRemovalChoiceModel(
    messageKey: String,
    containedChanges: Int,
    orphanedEntries: Int,
    choices: Vector[ManagedCreatedButtonRemovalChoice]
)

private[ui] object ManagedCreatedButtonRemovalDialog:
  def choose(
      owner: JFrame,
      buttonLabel: String,
      removePreview: ManagedButtonRemovalResult,
      orphanPreview: ManagedButtonRemovalResult
  ): Option[ManagedButtonRemovalDisposition] =
    val model = choiceModel(removePreview, orphanPreview)
    val message = I18n.text(model.messageKey, buttonLabel, model.containedChanges, model.orphanedEntries)
    val options = model.choices.map(choice => I18n.text(choice.labelKey)).toArray[AnyRef]
    JOptionPane.showOptionDialog(
      owner,
      message,
      I18n.text("managedButtonRemove.title"),
      JOptionPane.DEFAULT_OPTION,
      JOptionPane.WARNING_MESSAGE,
      null,
      options,
      options(0)
    ) match
      case index if index >= 0 && index < model.choices.size =>
        model.choices(index).disposition
      case _ => None

  def choiceModel(
      removePreview: ManagedButtonRemovalResult,
      orphanPreview: ManagedButtonRemovalResult
  ): ManagedCreatedButtonRemovalChoiceModel =
    choiceModel(containedChangeCount(removePreview), orphanPreview.orphanedChanges.size)

  def choiceModel(containedChanges: Int, orphanedEntries: Int): ManagedCreatedButtonRemovalChoiceModel =
    if containedChanges <= 0 then
      ManagedCreatedButtonRemovalChoiceModel(
        messageKey = "managedButtonRemove.confirm.message.noContained",
        containedChanges = 0,
        orphanedEntries = 0,
        choices = Vector(
          ManagedCreatedButtonRemovalChoice(
            "managedButtonRemove.option.removeButton",
            Some(ManagedButtonRemovalDisposition.RemoveContainedChanges)
          ),
          ManagedCreatedButtonRemovalChoice("common.cancel", None)
        )
      )
    else
      ManagedCreatedButtonRemovalChoiceModel(
        messageKey = "managedButtonRemove.confirm.message",
        containedChanges = containedChanges,
        orphanedEntries = orphanedEntries,
        choices = Vector(
          ManagedCreatedButtonRemovalChoice(
            "managedButtonRemove.option.removeContained",
            Some(ManagedButtonRemovalDisposition.RemoveContainedChanges)
          ),
          ManagedCreatedButtonRemovalChoice(
            "managedButtonRemove.option.orphanEntries",
            Some(ManagedButtonRemovalDisposition.OrphanContainedEntries)
          ),
          ManagedCreatedButtonRemovalChoice("common.cancel", None)
        )
      )

  def statusText(result: ManagedButtonRemovalResult): String =
    result.disposition match
      case ManagedButtonRemovalDisposition.RemoveContainedChanges =>
        I18n.text("managedButtonRemove.status.removedContained", containedChangeCount(result))
      case ManagedButtonRemovalDisposition.OrphanContainedEntries =>
        I18n.text("managedButtonRemove.status.orphanedEntries", result.orphanedChanges.size)

  private def containedChangeCount(result: ManagedButtonRemovalResult): Int =
    (result.removedChanges.size - result.directMatches).max(0)
