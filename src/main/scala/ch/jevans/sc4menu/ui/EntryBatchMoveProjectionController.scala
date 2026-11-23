package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

/** Worker lifecycle only; the window owns projection cache keys, inputs and status rendering. */
final class EntryBatchMoveProjectionController(logger: Logger):
  private var activeWorker: Option[SwingWorker[Vector[EntryBatchMoveCandidate], Unit]] = None

  def isRunning: Boolean =
    requireEdt()
    activeWorker.exists(!_.isDone)

  def cancel(): Unit =
    requireEdt()
    activeWorker.foreach(_.cancel(true))
    activeWorker = None

  def start(
      build: () => Vector[EntryBatchMoveCandidate],
      onStarted: () => Unit,
      onPublish: Vector[EntryBatchMoveCandidate] => Unit,
      onFinished: String => Unit
  ): Unit =
    requireEdt()
    require(!isRunning, "Batch-move source projection is already running")
    onStarted()
    val worker = new SwingWorker[Vector[EntryBatchMoveCandidate], Unit]:
      override def doInBackground(): Vector[EntryBatchMoveCandidate] = build()

      override def done(): Unit =
        if !activeWorker.contains(this) then logger.fine("Discarded stale batch-move source projection result")
        else
          var finishMessage: Option[String] = None
          try
            if isCancelled then logger.fine("Batch-move source projection prewarm cancelled")
            if isCancelled then finishMessage = Some(I18n.text("entryEdit.batchMove.status.cancelled"))
            else
              val candidates = get()
              onPublish(candidates)
              finishMessage = Some(I18n.text("entryEdit.batchMove.status.ready"))
          catch
            case error: Exception =>
              val root = Option(error.getCause).getOrElse(error)
              logger.log(Level.WARNING, "Batch-move source projection prewarm failed", root)
              finishMessage = Some(I18n.text("entryEdit.batchMove.status.unavailable"))
          finally
            if activeWorker.contains(this) then
              activeWorker = None
              finishMessage.foreach(onFinished)

    activeWorker = Some(worker)
    worker.execute()

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Batch-move projection lifecycle must run on the EDT")
