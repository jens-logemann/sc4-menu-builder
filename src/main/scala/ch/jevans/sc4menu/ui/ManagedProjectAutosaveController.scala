package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedProjectLoad, ManagedProjectSaveOutcome}
import ch.jevans.sc4menu.menu.{MenuEditDraft, MenuEntryRef}

import java.util.concurrent.{CancellationException, ExecutionException}
import java.util.concurrent.atomic.AtomicReference
import java.util.logging.{Level, Logger}
import javax.swing.{JLabel, SwingUtilities, SwingWorker, Timer}
import scala.util.control.NonFatal

final class ManagedProjectAutosaveController(
    save: (MenuEditDraft, Vector[(String, MenuEntryRef)]) => Either[String, ManagedProjectLoad],
    statusLabel: JLabel,
    logger: Logger,
    debounceMillis: Int = 900,
    saveOutcome: Option[(MenuEditDraft, Vector[(String, MenuEntryRef)]) => ManagedProjectSaveOutcome] = None,
    prepareSave: Option[MenuEditDraft => (Vector[(String, MenuEntryRef)] => ManagedProjectSaveOutcome)] = None
):
  private type Persistence = Vector[(String, MenuEntryRef)] => ManagedProjectSaveOutcome
  private final case class SaveAttempt(
      draft: MenuEditDraft,
      reviewedLocations: Vector[(String, MenuEntryRef)],
      generation: Long,
      persist: Persistence
  ):
    val identity = ManagedAutosaveAttempt(draft, reviewedLocations)

  private var pendingDraft: Option[MenuEditDraft] = None
  private var pendingPersistence: Option[Persistence] = None
  private var pendingReviewedLocations = Vector.empty[(String, MenuEntryRef)]
  private var worker: Option[SwingWorker[ManagedProjectSaveOutcome, Unit]] = None
  private var inFlightAttempt: Option[SaveAttempt] = None
  private var generation = 0L
  private var closed = false
  private var closeCompletion: Option[() => Unit] = None
  private var settling = false
  private var lastPublication: Option[ManagedAutosavePublication] = None
  private var receiptRevision = 0L
  private var exportReviewRecovery: Option[ManagedExportReviewRecovery] = None
  private val timer = Timer(debounceMillis, _ => startSaveIfIdle())
  timer.setRepeats(false)

  def schedule(draft: MenuEditDraft, reviewedLocations: Vector[(String, MenuEntryRef)] = Vector.empty): Unit =
    onEdt {
      if !closed && closeCompletion.isEmpty then
        val persist = preparePersistence(draft)
        invalidateReceipt()
        pendingDraft = Some(draft)
        pendingPersistence = Some(persist)
        pendingReviewedLocations = (pendingReviewedLocations ++ reviewedLocations).distinct
        timer.restart()
    }

  def cancelPending(): Unit =
    onEdt {
      discardExportRecovery()
      invalidateReceipt()
      generation += 1
      pendingDraft = None
      pendingPersistence = None
      pendingReviewedLocations = Vector.empty
      timer.stop()
      finishCloseIfReady()
    }

  /** Drains only the exported draft; a different pending intent keeps its reviews and debounce. */
  def drainPendingForExportAndAwait(draft: MenuEditDraft): Vector[(String, MenuEntryRef)] =
    drainPendingForExportWithReceiptAndAwait(draft).reviewedLocations

  /** Publication provenance only; this does not authorize a later save into a changed Session/root. */
  private[ui] def drainPendingForExportWithReceiptAndAwait(draft: MenuEditDraft,
      recoveryDraft: () => Option[MenuEditDraft] = () => None,
      restoreDraft: Boolean = false): ManagedExportAutosaveDrain =
    val createdRecovery = AtomicReference[ManagedExportReviewRecovery]()
    try drainWithRecovery(draft, recoveryDraft, restoreDraft, createdRecovery)
    catch
      case error: InterruptedException =>
        Thread.currentThread().interrupt()
        onEdt(Option(createdRecovery.get()).foreach(restoreExportReviewLease))
        throw error
      case NonFatal(error) =>
        onEdt(Option(createdRecovery.get()).foreach(restoreExportReviewLease))
        throw error

  private def drainWithRecovery(draft: MenuEditDraft,
      recoveryDraft: () => Option[MenuEditDraft], restoreDraft: Boolean,
      createdRecovery: AtomicReference[ManagedExportReviewRecovery]): ManagedExportAutosaveDrain =
    val captured = SwingDispatch.onEdtAndWait {
      val eligible = !closed && closeCompletion.isEmpty && !pendingDraft.exists(value => !sameDraftIntent(value, draft))
      if exportReviewRecovery.nonEmpty || closed || closeCompletion.nonEmpty || (restoreDraft && !eligible) then None
      else Some {
        val matchingAttempt = inFlightAttempt.filter(value => eligible && value.generation == generation && sameDraftIntent(value.draft, draft))
        val settled = lastPublication.filter(value => eligible && sameDraftIntent(value.attempt.draft, draft))
        val (running, reviews) = cancelPendingOnEdt(Some(draft), preserveDifferentDraft = true)
        val activeReviews = matchingAttempt.map(_.reviewedLocations).getOrElse(Vector.empty)
        val recovery = Option.when(eligible && (restoreDraft || reviews.nonEmpty || activeReviews.nonEmpty) && recoveryDraft().nonEmpty) {
          ManagedExportReviewRecovery(this, generation, reviews, activeReviews,
            () => running.exists(value => value.isDone && durableResult(value)), recoveryDraft, restoreDraft)
        }
        recovery.foreach { value =>
          exportReviewRecovery = Some(value)
          createdRecovery.set(value)
        }
        (running, matchingAttempt, settled, reviews, receiptRevision, recovery)
      }
    }
    if captured.isEmpty then return ManagedExportAutosaveDrain(Vector.empty, None, admitted = false)
    val (running, attempt, settled, reviews, revision, recovery) = captured.get
    val publication = running match
      case Some(value) =>
        // Read completed work too: its EDT done callback may still be queued.
        try
          value.get() match
            case ManagedProjectSaveOutcome.Published(load) => attempt.map(value => ManagedAutosavePublication(value.identity, load))
            case _ => None
        catch
          case _: CancellationException =>
            logger.fine("Managed project autosave cancelled")
            None
          case _: InterruptedException =>
            Thread.currentThread().interrupt()
            None
          case error: ExecutionException =>
            if !restoreDraft then SwingDispatch.onEdtAndWait(recovery.foreach(restoreExportReviewLease))
            reportFailure("Managed project autosave failed", error.getCause, () => !closed)
            None
      case None => settled
    val acknowledged =
      if Thread.currentThread().isInterrupted then false
      else
        try SwingDispatch.onEdtAndWait {
          !closed && receiptRevision == revision && !pendingDraft.exists(value => !sameDraftIntent(value, draft))
        }
        catch
          case _: InterruptedException =>
            Thread.currentThread().interrupt()
            false
    val activeReviews = if running.exists(value => value.isDone && durableResult(value)) then Vector.empty
      else attempt.map(_.reviewedLocations).getOrElse(Vector.empty)
    ManagedExportAutosaveDrain((reviews ++ activeReviews).distinct, publication.filter(_ => acknowledged), recovery)

  def cancelPendingAndAwait(): Unit =
    val (running, _) =
      if SwingUtilities.isEventDispatchThread then cancelPendingOnEdt()
      else
        var result = (Option.empty[SwingWorker[ManagedProjectSaveOutcome, Unit]], Vector.empty[(String, MenuEntryRef)])
        SwingUtilities.invokeAndWait(() => result = cancelPendingOnEdt())
        result
    running.foreach { value =>
      if !value.isDone then
        try value.get()
        catch
          case _: CancellationException =>
            logger.fine("Managed project autosave cancelled")
          case error: InterruptedException =>
            Thread.currentThread().interrupt()
          case error: ExecutionException =>
            reportFailure("Managed project autosave failed", error.getCause, () => !closed)
    }

  def close(): Unit = closeAfterExportSettles(() => ())

  /** Keeps shutdown alive without waiting for export's EDT publication bridge. */
  private[ui] def closeAfterExportSettles(onClosed: () => Unit): Unit = SwingDispatch.onEdtAndWait {
    if closed then
      try closeNow()
      finally onClosed()
    else if closeCompletion.isEmpty then
      closeCompletion = Some(onClosed)
      timer.stop()
      finishCloseIfReady()
  }

  private def finishCloseIfReady(): Unit =
    if exportReviewRecovery.isEmpty then
      closeCompletion.foreach { complete =>
        closeCompletion = None
        try closeNow()
        finally complete()
      }

  private def closeNow(): Unit =
    val acceptedGeneration = generation
    closed = true
    invalidateReceipt()
    generation += 1
    timer.stop()
    awaitInFlightSave(acceptedGeneration)
    flushPendingNow()

  private def startSaveIfIdle(): Unit =
    if closed || closeCompletion.nonEmpty || settling || worker.nonEmpty then ()
    else
      pendingDraft.foreach { draft =>
        invalidateReceipt()
        val persist = pendingPersistence.getOrElse(preparePersistence(draft))
        pendingDraft = None
        pendingPersistence = None
        val reviewedLocations = pendingReviewedLocations.filter { case (parentId, entry) => draft.contains(parentId, entry) }
        pendingReviewedLocations = Vector.empty
        val attempt = SaveAttempt(draft, reviewedLocations, generation, persist)
        val saveGeneration = generation
        val nextWorker = new SwingWorker[ManagedProjectSaveOutcome, Unit]:
          override def doInBackground(): ManagedProjectSaveOutcome =
            persist(reviewedLocations)

          override def done(): Unit =
            if worker.contains(this) then
              // Release this completed lease before observable callbacks; never clear a replacement.
              worker = None
              inFlightAttempt = None
              settling = true
              var saved = false
              var onDisk = false // A rejected save needs no retry, but it wrote nothing.
              var retryPrepared = false
              def prepareRetry(): Unit =
                if !retryPrepared && !closed && saveGeneration == generation then
                  requeue(attempt)
                  retryPrepared = true
              try
                if !closed && saveGeneration == generation then
                  val result = get()
                  result match
                    case ManagedProjectSaveOutcome.Published(load) if !pendingDraft.exists(value => !sameDraftIntent(value, draft)) =>
                      lastPublication = Some(ManagedAutosavePublication(attempt.identity, load))
                    case _ => lastPublication = None
                  saved = !result.retryable
                  onDisk = result.physicallySaved
                  if !saved then prepareRetry()
                  handleResult(result, () => !closed && closeCompletion.isEmpty && saveGeneration == generation)
              catch
                case _: CancellationException =>
                  prepareRetry()
                  logger.fine("Managed project autosave cancelled")
                case NonFatal(error) =>
                  if !saved then prepareRetry()
                  reportFailure("Managed project autosave failed", error, () => !closed && closeCompletion.isEmpty && saveGeneration == generation, onDisk)
              finally
                settling = false
                if !closed && pendingDraft.nonEmpty then timer.restart()

        worker = Some(nextWorker)
        inFlightAttempt = Some(attempt)
        nextWorker.execute()
      }

  private def flushPendingNow(): Unit =
    val draft = pendingDraft
    val persistence = pendingPersistence
    pendingDraft = None
    pendingPersistence = None
    val reviewedLocations = pendingReviewedLocations.filter {
      case (parentId, entry) => draft.exists(_.contains(parentId, entry))
    }
    pendingReviewedLocations = Vector.empty
    draft.foreach { value =>
      val persist = persistence.getOrElse(preparePersistence(value))
      val attempt = SaveAttempt(value, reviewedLocations, generation, persist)
      var saved = false
      var onDisk = false // A rejected save needs no retry, but it wrote nothing.
      var retryPrepared = false
      def prepareRetry(): Unit =
        if !retryPrepared then
          requeue(attempt)
          retryPrepared = true
      try
        val result = persist(reviewedLocations)
        saved = !result.retryable
        onDisk = result.physicallySaved
        if !saved then prepareRetry()
        handleResult(result)
      catch
        case NonFatal(error) =>
          if !saved then prepareRetry()
          reportFailure("Managed project autosave failed", error, saved = onDisk)
    }

  private def awaitInFlightSave(acceptedGeneration: Long): Unit =
    val attempt = inFlightAttempt.filter(_.generation == acceptedGeneration)
    val running = worker
    worker = None
    inFlightAttempt = None
    running.foreach { value =>
      var saved = false
      var onDisk = false // A rejected save needs no retry, but it wrote nothing.
      var retryPrepared = false
      def prepareRetry(): Unit =
        if !retryPrepared then
          attempt.foreach(requeue)
          retryPrepared = true
      try
        val result = value.get()
        saved = !result.retryable
        onDisk = result.physicallySaved
        if !saved then prepareRetry()
        if attempt.nonEmpty then handleResult(result)
      catch
        case _: CancellationException =>
          prepareRetry()
          logger.fine("Managed project autosave cancelled")
        case NonFatal(error) =>
          if !saved then prepareRetry()
          if attempt.nonEmpty then reportFailure("Managed project autosave failed", error, saved = onDisk)
    }

  private def requeue(attempt: SaveAttempt): Unit =
    if pendingDraft.isEmpty then
      pendingDraft = Some(attempt.draft)
      pendingPersistence = Some(attempt.persist)
    pendingReviewedLocations = (attempt.reviewedLocations ++ pendingReviewedLocations).distinct

  private def cancelPendingOnEdt(
      drainReviewedFor: Option[MenuEditDraft] = None,
      preserveDifferentDraft: Boolean = false
  ): (Option[SwingWorker[ManagedProjectSaveOutcome, Unit]], Vector[(String, MenuEntryRef)]) =
    if (closed || closeCompletion.nonEmpty) && preserveDifferentDraft then return worker -> Vector.empty
    val differentPending = preserveDifferentDraft && pendingDraft.exists { pending =>
      drainReviewedFor.exists(captured => !sameDraftIntent(pending, captured))
    }
    if differentPending then return worker -> Vector.empty
    val reviewedLocations =
      drainReviewedFor match
        case Some(draft) =>
          pendingReviewedLocations.filter { case (parentId, entry) => draft.contains(parentId, entry) }.distinct
        case None =>
          Vector.empty
    discardExportRecovery()
    invalidateReceipt()
    generation += 1
    pendingDraft = None
    pendingPersistence = None
    pendingReviewedLocations = Vector.empty
    timer.stop()
    finishCloseIfReady()
    worker -> reviewedLocations

  private[ui] def acknowledgeExportReviews(result: ManagedExportAutosaveDrain): Unit =
    result.recovery.filter(_.owner eq this).foreach(_.acknowledge())
    onEdt {
      if result.recovery.exists(value => exportReviewRecovery.exists(_ eq value)) then
        exportReviewRecovery = None
        finishCloseIfReady()
    }

  private[ui] def restoreExportReviews(result: ManagedExportAutosaveDrain): Unit = SwingDispatch.onEdtAndWait {
    result.recovery.filter(_.owner eq this).foreach(restoreExportReviewLease)
  }

  private def restoreExportReviewLease(value: ManagedExportReviewRecovery): Unit =
    if !closed && value.generation == generation && exportReviewRecovery.exists(_ eq value) then
      val current = value.currentDraft()
      value.claim().foreach { reviews =>
        current.foreach { draft =>
          val destination = pendingDraft.getOrElse(draft)
          if sameDraftIntent(destination, draft) then
            val retained = reviews.filter { case (parent, entry) => destination.contains(parent, entry) }
            if retained.nonEmpty || value.restoreDraft then
              val wasPending = pendingDraft.nonEmpty
              pendingDraft = Some(destination)
              if !wasPending then pendingPersistence = Some(preparePersistence(destination))
              pendingReviewedLocations = (pendingReviewedLocations ++ retained).distinct
              invalidateReceipt()
              if !wasPending then timer.restart()
        }
      }
      exportReviewRecovery = None
      finishCloseIfReady()
    else value.acknowledge()

  private def discardExportRecovery(): Unit =
    exportReviewRecovery.foreach(_.acknowledge())
    exportReviewRecovery = None

  private def durableResult(value: SwingWorker[ManagedProjectSaveOutcome, Unit]): Boolean =
    try value.get() match
      case result if result.physicallySaved => true
      case _ => false
    catch case NonFatal(_) => false

  private def invalidateReceipt(): Unit =
    receiptRevision += 1
    lastPublication = None

  private def preparePersistence(draft: MenuEditDraft): Persistence =
    try prepareSave match
      case Some(prepare) => prepare(draft)
      case None => reviews => performSave(draft, reviews)
    catch
      case NonFatal(error) =>
        val message = s"Managed project autosave preparation failed: ${errorMessage(error)}"
        _ => ManagedProjectSaveOutcome.Failed(message)

  private def performSave(draft: MenuEditDraft, reviews: Vector[(String, MenuEntryRef)]): ManagedProjectSaveOutcome =
    saveOutcome match
      case Some(persist) => persist(draft, reviews)
      case None => ManagedProjectSaveOutcome.fromEither(save(draft, reviews))

  private def sameDraftIntent(left: MenuEditDraft, right: MenuEditDraft): Boolean =
    (left eq right) || ((left.base eq right.base) && left.operations == right.operations)

  private def handleResult(
      result: ManagedProjectSaveOutcome,
      mayPublish: () => Boolean = () => true
  ): Unit =
    result match
      case ManagedProjectSaveOutcome.Published(load) =>
        logger.info(s"Autosaved managed project state to ${load.path} with ${load.project.changes.size} changes")
      case ManagedProjectSaveOutcome.PublicationFailed(load, error) =>
        logger.log(Level.WARNING, s"Managed project autosave reached ${load.path}, but a later step failed", error)
      case other => logger.warning(other.toEither.swap.toOption.get)
    if mayPublish() then statusLabel.setText(ManagedSaveFollowUpFailure.autosaveStatus(result))

  private def reportFailure(message: String, error: Throwable, mayPublish: () => Boolean = () => true,
      saved: Boolean = false): Unit =
    logger.log(Level.WARNING, if saved then "Managed project was autosaved, but a later step failed" else message, error)
    onEdt {
      if mayPublish() then statusLabel.setText(
        if saved then ManagedSaveFollowUpFailure.message(error)
        else I18n.text("managedProject.status.autosaveFailed", errorMessage(error)))
    }

  private def errorMessage(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)

  private def onEdt(body: => Unit): Unit =
    if SwingUtilities.isEventDispatchThread then body
    else SwingUtilities.invokeLater(() => body)
