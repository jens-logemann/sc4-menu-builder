package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedGeneratedButtonSaveRequest, ManagedProjectLoad, ManagedProjectSaveOutcome, ManagedProjectSession}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, MenuEditDraft}
import ch.jevans.sc4menu.model.Hex
import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.control.NonFatal
import java.util.logging.{Level, Logger}
import javax.swing.SwingWorker

private[ui] object GeneratedMenuButtonCommands:
  final case class Input[A](snapshot: A, button: GeneratedMenuButton, draft: MenuEditDraft,
      replaceCurrentSession: Boolean, selectParent: Option[String], isCurrent: () => Boolean)
  trait View[A]:
    def beginCreate(message: String): Option[String] => Unit
    /** Contiguous owned mutations return a receipt for their own revision successor. */
    def acceptSaved(load: ManagedProjectLoad, originalCurrent: () => Boolean): Option[() => Boolean]
    def refresh(snapshot: A, request: MainWindowRefreshRequest): Unit
    def showFailure(message: String, title: String): Unit

/** Captured button intent; physical persistence finishes while current receipts govern presentation. */
private[ui] final class GeneratedMenuButtonCommands[A](session: ManagedProjectSession,
    drainAutosave: () => Unit, view: GeneratedMenuButtonCommands.View[A], logger: Logger,
    execute: Option[SwingWorker[ManagedProjectSaveOutcome, Unit] => Unit] = None):
  import GeneratedMenuButtonCommands.Input

  def create(input: Input[A]): Unit =
    val request = session.captureGeneratedButtonSaveRequest(input.button, input.draft, input.replaceCurrentSession)
    val finish = view.beginCreate(I18n.text("generatedButton.status.creating"))
    start(input, request, Some(finish), None)

  def saveOrder(input: Input[A], onComplete: Boolean => Unit): Unit =
    val request = session.captureGeneratedButtonSaveRequest(input.button, input.draft, input.replaceCurrentSession)
    start(input, request, None, Some(onComplete))

  private def start(input: Input[A], request: ManagedGeneratedButtonSaveRequest,
      finish: Option[Option[String] => Unit], onComplete: Option[Boolean => Unit]): Unit =
    val order = onComplete.nonEmpty
    val physical = QueuedWorkAdmission(None)
    val launchFailed = AtomicBoolean(false)
    var finished = false
    def settle(message: Option[String]): Unit =
      if !finished then
        finished = true
        finish.foreach(_(message))
    def hostCurrent(): Boolean = !launchFailed.get() && input.isCurrent()
    def originCurrent(): Boolean = hostCurrent() && session.isGeneratedButtonSaveOriginCurrent(request)
    val worker = new SwingWorker[ManagedProjectSaveOutcome, Unit]:
      override def doInBackground(): ManagedProjectSaveOutcome =
        if !physical.begin() then return ManagedProjectSaveOutcome.Rejected("Generated button dispatch was rejected before execution.")
        try
          def checkHost(): Boolean = SwingDispatch.onEdtAndWait(hostCurrent())
          if !checkHost() || !session.isGeneratedButtonSaveOriginCurrent(request) then
            ManagedProjectSaveOutcome.Rejected("Generated button origin changed before autosave drain.")
          else
            drainAutosave()
            session.saveCapturedGeneratedButtonOutcome(request, checkHost,
              action => SwingDispatch.onEdtAndWait { if hostCurrent() then action() else false })
        finally physical.complete()

      override def done(): Unit =
        var current: () => Boolean = () => originCurrent()
        var saved = false
        var refreshFailure: Option[Throwable] = None
        def fail(message: String): Unit =
          if current() then
            settle(Some(I18n.text("generatedButton.status.notCreated")))
            if current() then view.showFailure(message, I18n.text("generatedButton.dialogTitle"))
            if current() then onComplete.foreach(_(false))
        def failAfterSave(error: Throwable): Unit =
          logger.log(Level.WARNING, "Generated submenu button was saved, but a later step failed", error)
          if current() then settle(Some(I18n.text("generatedButton.status.saved")))
          if current() then view.showFailure(ManagedSaveFollowUpFailure.message(error), I18n.text("generatedButton.dialogTitle"))
        try
          get() match
            case ManagedProjectSaveOutcome.Published(load) =>
              saved = true
              current = () => hostCurrent() && session.isGeneratedButtonSavePublicationCurrent(request, load)
              if current() then
                if order then logger.info(s"Updated generated submenu button order for ${input.button.buttonIdHex} at ${load.path}")
                else logger.info(s"Saved generated submenu button ${input.button.buttonIdHex} at ${load.path}")
                if current() then view.acceptSaved(load, current).foreach { receipt =>
                  current = () => !launchFailed.get() && receipt() && session.isGeneratedButtonSavePublicationCurrent(request, load)
                  if current() then settle(Some(I18n.text("generatedButton.status.saved")))
                  if current() then
                    try view.refresh(input.snapshot, MainWindowRefreshRequest.generatedMenuButtonCreated(
                      input.button.buttonIdHex, input.button.spec.name,
                      selectTreeParentId = if order then Some(input.button.buttonIdHex) else input.selectParent,
                      expandTreeParentId = Some(Hex.u32(input.button.spec.parentId))))
                    catch case NonFatal(error) => refreshFailure = Some(error)
                  // The order callback continues the remaining saves, so a refresh warning must not stop or delay it.
                  try if current() then onComplete.foreach(_(true))
                  finally refreshFailure.foreach(failAfterSave)
                }
            case ManagedProjectSaveOutcome.Failed(message) =>
              if current() then logger.warning(message)
              fail(message)
            case result if result.physicallySaved =>
              logger.info(result.toEither.swap.toOption.get)
            case _ => ()
        catch
          case error: Exception if saved =>
            failAfterSave(error)
            if current() then onComplete.foreach(_(false))
          case error: Exception =>
            if current() then
              logger.log(Level.WARNING,
                if order then "Generated submenu button order was not saved" else "Generated submenu button was not saved", error)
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
