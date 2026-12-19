package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedLocationReviewIntent, ManagedLocationReviewSaveOutcome, ManagedMenuProject, ManagedProjectLoad, ManagedProjectSaveOutcome, ManagedProjectSession}
import ch.jevans.sc4menu.menu.MenuEntryRef
import ch.jevans.sc4menu.util.QueuedWorkAdmission
import java.util.concurrent.ExecutionException
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.control.NonFatal
import java.util.logging.{Level, Logger}
import javax.swing.SwingWorker

private[ui] object EntryLocationReviewCommands:
  final case class Input[A](snapshot: A, intent: ManagedLocationReviewIntent, targets: Vector[(String, MenuEntryRef)],
      busyMessage: String, successMessage: Int => String, isCurrent: () => Boolean)
  trait View[A]:
    def isOpen: Boolean
    def currentSnapshot: Option[A]
    def begin(message: String): Option[String] => Unit
    /** The owned Session installation returns its fixed successor lifetime receipt. */
    def applyLoad(snapshot: A, load: ManagedProjectLoad, originalCurrent: () => Boolean): Option[() => Boolean]
    def recordHistory(previous: Option[ManagedMenuProject]): Unit
    def refreshRows(): Unit
    def showFailure(message: String, title: String): Unit

/** Captured review intent and guarded adoption; admitted persistence retains its physical outcome. */
private[ui] final class EntryLocationReviewCommands[A](session: ManagedProjectSession, drainAutosave: () => Unit,
    draftState: EntryDraftState, view: EntryLocationReviewCommands.View[A], logger: Logger,
    execute: Option[SwingWorker[ManagedLocationReviewSaveOutcome, Unit] => Unit] = None):
  def save(input: EntryLocationReviewCommands.Input[A]): Unit =
    val request = session.captureLocationReviewSaveRequest(input.intent, input.targets)
    val finish = view.begin(input.busyMessage)
    val physical = QueuedWorkAdmission(None)
    val launchFailed = AtomicBoolean(false)
    var finished = false
    def settle(message: Option[String]): Unit =
      if !finished then
        finished = true
        finish(message)
    def hostCurrent(): Boolean = !launchFailed.get() && input.isCurrent()
    def originCurrent(): Boolean = hostCurrent() && session.isLocationReviewSaveOriginCurrent(request)
    def failAfterSave(error: Throwable, current: () => Boolean): Unit =
      val message = ManagedSaveFollowUpFailure.message(error)
      logger.log(Level.WARNING, "Location review was saved, but a later step failed", error)
      if current() then settle(Some(message))
      if current() then view.showFailure(message, I18n.text("locationReview.title"))
    val worker = new SwingWorker[ManagedLocationReviewSaveOutcome, Unit]:
      override def doInBackground(): ManagedLocationReviewSaveOutcome =
        if !physical.begin() then
          return ManagedLocationReviewSaveOutcome(ManagedProjectSaveOutcome.Rejected("Location review dispatch was rejected before execution."), None)
        try
          def checkHost(): Boolean = SwingDispatch.onEdtAndWait(hostCurrent())
          if !checkHost() || !session.isLocationReviewSaveOriginCurrent(request) then
            ManagedLocationReviewSaveOutcome(ManagedProjectSaveOutcome.Rejected("Location review origin changed before autosave drain."), None)
          else
            drainAutosave()
            session.saveCapturedLocationReviewOutcome(request, checkHost,
              action => SwingDispatch.onEdtAndWait { if hostCurrent() then action() else false })
        finally physical.complete()

      override def done(): Unit =
        var current: () => Boolean = () => originCurrent()
        var savedLoad: Option[ManagedProjectLoad] = None
        def fail(message: String): Unit =
          if current() then settle(Some(I18n.text("locationReview.status.notSaved")))
          if current() then view.showFailure(message, I18n.text("locationReview.title"))
        try
          val result = get()
          result.persistence match
            case ManagedProjectSaveOutcome.Published(load) =>
              savedLoad = Some(load)
              current = () => hostCurrent() && session.isLocationReviewSavePublicationCurrent(request, load)
              if current() then logger.info(s"Saved ${input.targets.size} entry location review marker(s) at ${load.path}")
              if current() then
                val snapshot = view.currentSnapshot.getOrElse(input.snapshot)
                if current() then view.applyLoad(snapshot, load, current).foreach { receipt =>
                  current = () => !launchFailed.get() && receipt()
                  if current() then view.recordHistory(result.previousProject)
                  if current() then draftState.clearHistory()
                  if current() then settle(Some(input.successMessage(input.targets.size)))
                  if current() then view.refreshRows()
                }
            case ManagedProjectSaveOutcome.Failed(message) =>
              if current() then logger.warning(message)
              fail(message)
            case ManagedProjectSaveOutcome.PublicationFailed(_, error) => failAfterSave(error, current)
            case saved if saved.physicallySaved => logger.info(saved.toEither.swap.toOption.get)
            case _ => ()
        catch
          case NonFatal(error) if savedLoad.nonEmpty =>
            // Adoption may already have moved the captured receipts, so only the window and saved load decide presentation.
            failAfterSave(error, () => !launchFailed.get() && view.isOpen && savedLoad.exists(session.isCurrentLoad))
          case error: ExecutionException =>
            val cause = Option(error.getCause).getOrElse(error)
            val message = Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName)
            if current() then logger.log(Level.WARNING, "Location review was not saved", cause)
            fail(message)
          case _: InterruptedException =>
            Thread.currentThread().interrupt()
            if current() then settle(Some(I18n.text("locationReview.status.interrupted")))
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
