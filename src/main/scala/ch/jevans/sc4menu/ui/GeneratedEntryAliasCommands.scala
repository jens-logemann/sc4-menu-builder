package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedMenuOperation, ManagedProjectLoad, ManagedProjectSaveOutcome, ManagedProjectSession}
import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, MenuEditDraft}
import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.control.NonFatal
import java.util.logging.{Level, Logger}
import javax.swing.SwingWorker

private[ui] object GeneratedEntryAliasCommands:
  final case class Input[A, R](snapshot: A, alias: GeneratedEntryAlias, draft: MenuEditDraft,
      replaceCurrentSession: Boolean, fallback: R, isCurrent: () => Boolean)
  trait View[A, R]:
    def begin(message: String): Option[String] => Unit
    def acceptSaved(alias: GeneratedEntryAlias, load: ManagedProjectLoad, fallback: R, originalCurrent: () => Boolean): Option[() => Boolean]
    def treeFiltersActive: Boolean
    def refresh(snapshot: A, request: MainWindowRefreshRequest): Unit
    def showFailure(message: String, title: String): Unit

/** Alias save lifecycle; source lookup, allocation and fallback construction remain caller-owned. */
private[ui] final class GeneratedEntryAliasCommands[A, R](session: ManagedProjectSession,
    drainAutosave: () => Unit, view: GeneratedEntryAliasCommands.View[A, R], logger: Logger,
    execute: Option[SwingWorker[ManagedProjectSaveOutcome, Unit] => Unit] = None):
  def save(input: GeneratedEntryAliasCommands.Input[A, R]): Unit =
    val request = session.captureGeneratedEntryAliasSaveRequest(input.alias, input.draft, input.replaceCurrentSession)
    val finish = view.begin(I18n.text("entryEdit.status.aliasCreating"))
    val physical = QueuedWorkAdmission(None)
    val launchFailed = AtomicBoolean(false)
    var finished = false
    def settle(message: Option[String]): Unit =
      if !finished then
        finished = true
        finish(message)
    def hostCurrent(): Boolean = !launchFailed.get() && input.isCurrent()
    def originCurrent(): Boolean = hostCurrent() && session.isGeneratedEntryAliasSaveOriginCurrent(request)
    val worker = new SwingWorker[ManagedProjectSaveOutcome, Unit]:
      override def doInBackground(): ManagedProjectSaveOutcome =
        if !physical.begin() then return ManagedProjectSaveOutcome.Rejected("Generated entry alias dispatch was rejected before execution.")
        try
          def checkHost(): Boolean = SwingDispatch.onEdtAndWait(hostCurrent())
          if !checkHost() || !session.isGeneratedEntryAliasSaveOriginCurrent(request) then
            ManagedProjectSaveOutcome.Rejected("Generated entry alias origin changed before autosave drain.")
          else
            drainAutosave()
            session.saveCapturedGeneratedEntryAliasOutcome(request, checkHost,
              action => SwingDispatch.onEdtAndWait { if hostCurrent() then action() else false })
        finally physical.complete()
      override def done(): Unit =
        var current: () => Boolean = () => originCurrent()
        var saved = false
        def fail(message: String): Unit =
          if current() then settle(Some(I18n.text("entryEdit.status.aliasNotCreated")))
          if current() then view.showFailure(message, I18n.text("entryEdit.action.createAliasHere.title"))
        def failAfterSave(error: Throwable): Unit =
          logger.log(Level.WARNING, "Generated entry alias was saved, but a later step failed", error)
          if current() then settle(Some(I18n.text("entryEdit.status.aliasSaved")))
          if current() then view.showFailure(ManagedSaveFollowUpFailure.message(error), I18n.text("entryEdit.action.createAliasHere.title"))
        try
          get() match
            case ManagedProjectSaveOutcome.Published(load) =>
              saved = true
              current = () => hostCurrent() && session.isGeneratedEntryAliasSavePublicationCurrent(request, load)
              if current() then logger.info(s"Saved generated entry alias ${input.alias.entryTgi.display} at ${load.path}")
              if current() then view.acceptSaved(input.alias, load, input.fallback, current).foreach { receipt =>
                current = () => !launchFailed.get() && receipt() && session.isGeneratedEntryAliasSavePublicationCurrent(request, load)
                if current() then settle(Some(I18n.text("entryEdit.status.aliasSaved")))
                if current() then
                  val filters = view.treeFiltersActive
                  if current() then view.refresh(input.snapshot, MainWindowRefreshRequest.managedChangesRemoved(
                    I18n.text("entryEdit.status.aliasCreated", input.alias.label),
                    MainWindowMutationDelta.fromManagedOperation(ManagedMenuOperation.CreateEntryAlias(input.alias)),
                    treeFiltersActive = filters))
              }
            case ManagedProjectSaveOutcome.Failed(message) =>
              if current() then logger.warning(message)
              fail(message)
            case outcome if outcome.physicallySaved => logger.info(outcome.toEither.swap.toOption.get)
            case _ => ()
        catch
          case error: Exception if saved => failAfterSave(error)
          case error: Exception =>
            if current() then logger.log(Level.WARNING, "Generated entry alias was not saved", error)
            fail(Option(error.getCause).flatMap(error => Option(error.getMessage)).getOrElse(error.getMessage))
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
      execute match
        case Some(dispatch) => dispatch(worker)
        case None => worker.execute()
    catch
      case error: InterruptedException =>
        Thread.currentThread().interrupt()
        rejectLaunch(error)
      case NonFatal(error) => rejectLaunch(error)
