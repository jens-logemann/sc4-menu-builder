package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedChangeRemoval, ManagedChangeRemovalResult, ManagedAliasConversionSaveOutcome, ManagedMenuOperation, ManagedProjectSaveOutcome, ManagedProjectSession}
import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, MenuEditDraft, MenuEntryRef, MenuExportPlan}
import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.control.NonFatal
import java.util.logging.{Level, Logger}
import javax.swing.SwingWorker

private[ui] object ExportAliasConversionCommands:
  final case class Prepared[R](copyRemovals: Vector[ManagedChangeRemoval], aliases: Vector[GeneratedEntryAlias],
      fallbackRows: Vector[(MenuEntryRef, R)])
  final case class Completed[R](prepared: Prepared[R], result: ManagedChangeRemovalResult)
  enum Outcome[R]:
    case Ready(prepared: Prepared[R], save: ManagedAliasConversionSaveOutcome)
    case PreparationFailed(message: String)
    case Rejected(message: String)
  final case class Input[A, R](snapshot: A, draft: MenuEditDraft, replaceCurrentSession: Boolean,
      prepare: () => Either[String, Prepared[R]], continueWrite: Boolean, isCurrent: () => Boolean)
  trait View[A, R]:
    def begin(message: String): Option[String] => Unit
    def accept(snapshot: A, completed: Completed[R], originalCurrent: () => Boolean, sessionCurrent: () => Boolean): Option[() => Boolean]
    def isOpen: Boolean
    def treeFiltersActive: Boolean
    def refresh(snapshot: A, request: MainWindowRefreshRequest, onPublishedPlan: Option[MenuExportPlan => Unit]): Unit
    def write(plan: MenuExportPlan): Unit
    def showFailure(message: String, title: String): Unit

/** Lazy conversion preparation and command completion; source lookup stays in the captured builder. */
private[ui] final class ExportAliasConversionCommands[A, R](session: ManagedProjectSession,
    drainAutosave: () => Unit, view: ExportAliasConversionCommands.View[A, R], logger: Logger,
    execute: Option[SwingWorker[ExportAliasConversionCommands.Outcome[R], Unit] => Unit] = None):
  import ExportAliasConversionCommands.*
  def convert(input: Input[A, R]): Unit =
    val request = session.captureAliasConversionSaveRequest(input.draft, input.replaceCurrentSession)
    val finish = view.begin(I18n.text("export.alias.status.converting"))
    val physical = QueuedWorkAdmission(None)
    val launchFailed = AtomicBoolean(false)
    var finished = false
    def settle(message: Option[String]): Unit =
      if !finished then
        finished = true
        finish(message)
    def hostCurrent(): Boolean = !launchFailed.get() && input.isCurrent()
    def originCurrent(): Boolean = hostCurrent() && session.isAliasConversionSaveOriginCurrent(request)
    def failAfterSave(error: Throwable, aliasCount: Int, sessionCurrent: () => Boolean): Unit =
      // Adoption may already have advanced the host draft, so only the window and saved load decide presentation.
      def presentable(): Boolean = !launchFailed.get() && view.isOpen && sessionCurrent()
      logger.log(Level.WARNING, "Export copy alias conversion was saved, but a later step failed", error)
      if presentable() then settle(Some(I18n.text("export.alias.status.converted", aliasCount)))
      if presentable() then view.showFailure(ManagedSaveFollowUpFailure.message(error), I18n.text("export.alias.title"))
    val worker = new SwingWorker[Outcome[R], Unit]:
      override def doInBackground(): Outcome[R] =
        if !physical.begin() then return Outcome.Rejected("Alias conversion dispatch was rejected before execution.")
        try
          def checkHost(): Boolean = SwingDispatch.onEdtAndWait(hostCurrent())
          def originCurrent(): Boolean = checkHost() && session.isAliasConversionSaveOriginCurrent(request)
          if !originCurrent() then Outcome.Rejected("Alias conversion origin changed before autosave drain.")
          else
            drainAutosave()
            if !originCurrent() then Outcome.Rejected("Alias conversion origin changed before source preparation.")
            else input.prepare() match
              case Left(message) => Outcome.PreparationFailed(message)
              case Right(prepared) => Outcome.Ready(prepared, session.saveCapturedAliasConversionOutcome(request,
                prepared.copyRemovals, prepared.aliases, checkHost,
                action => SwingDispatch.onEdtAndWait { if hostCurrent() then action() else false }))
        finally physical.complete()
      override def done(): Unit =
        var current: () => Boolean = () => originCurrent()
        var afterSaveFailure: Option[Throwable => Unit] = None
        def fail(message: String): Unit =
          if current() then settle(Some(I18n.text("export.alias.status.notConverted")))
          if current() then view.showFailure(message, I18n.text("export.alias.title"))
        def accept(prepared: Prepared[R], result: ManagedChangeRemovalResult, sessionCurrent: () => Boolean): Unit =
          current = () => hostCurrent() && sessionCurrent()
          if current() then view.accept(input.snapshot, Completed(prepared, result), current, sessionCurrent).foreach { receipt =>
            current = () => !launchFailed.get() && receipt() && sessionCurrent()
            if current() then
              val delta = MainWindowMutationDelta.fromManagedChanges(result.removedChanges ++ result.updatedChanges) +
                prepared.aliases.foldLeft(MainWindowMutationDelta.Empty) { (current, alias) =>
                  current + MainWindowMutationDelta.fromManagedOperation(ManagedMenuOperation.CreateEntryAlias(alias))
                }
              val message = I18n.text("export.alias.status.converted", prepared.aliases.size)
              if current() then settle(Some(message))
              if current() then
                val filters = view.treeFiltersActive
                if current() then view.refresh(input.snapshot, MainWindowRefreshRequest.managedChangesRemoved(message, delta,
                  treeFiltersActive = filters), Option.when(input.continueWrite) { plan =>
                    if current() then ExportWriteFailureRepair.continueWriteAfterRefresh(plan, refreshed => if current() then view.write(refreshed))
                  })
          }
        try
          val outcome = get()
          outcome match
            case Outcome.Ready(prepared, ManagedAliasConversionSaveOutcome.Saved(ManagedProjectSaveOutcome.Published(load), result)) =>
              val sessionCurrent = () => session.isAliasConversionSavePublicationCurrent(request, load)
              afterSaveFailure = Some(failAfterSave(_, prepared.aliases.size, sessionCurrent))
              accept(prepared, result, sessionCurrent)
            case Outcome.Ready(prepared, ManagedAliasConversionSaveOutcome.Unchanged(result)) =>
              accept(prepared, result, () => session.isAliasConversionSaveOriginCurrent(request))
            case Outcome.Ready(_, ManagedAliasConversionSaveOutcome.Saved(ManagedProjectSaveOutcome.Failed(message), _)) =>
              if current() then logger.warning(message)
              fail(message)
            case Outcome.PreparationFailed(message) =>
              if current() then logger.warning(message)
              fail(message)
            case Outcome.Ready(_, ManagedAliasConversionSaveOutcome.Saved(outcome, _)) if outcome.physicallySaved => logger.info(outcome.toEither.swap.toOption.get)
            case _ => ()
        catch
          case error: Exception if afterSaveFailure.nonEmpty => afterSaveFailure.foreach(_(error))
          case error: Exception =>
            if current() then logger.log(Level.WARNING, "Export copy alias conversion failed", error)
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
