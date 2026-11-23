package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import java.util.concurrent.CancellationException
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

enum TreeFilterSummaryApplyResult:
  case Applied(message: Option[String])
  case RetryLatestSummary(message: String)

/** Owns worker/busy lifecycle; cache resolution and summary/draft publication are supplied by the coordinator. */
final class TreeFilterSummaryController[A](
    busy: MainWindowBusySlot,
    logger: Logger,
    onProgress: String => Unit,
    onFailure: () => Unit,
    onRetry: () => Unit,
    onCompletion: () => Unit
):
  @volatile private var activeWorker: Option[SwingWorker[A, String]] = None

  // Background prewarm cancellation checkpoints read admission; mutations remain on EDT.
  def hasWorker: Boolean = activeWorker.nonEmpty

  def cancelWorker(): Unit =
    requireEdt()
    activeWorker.foreach(_.cancel(true))

  def forgetWorker(): Unit =
    requireEdt()
    activeWorker = None

  def start(operation: MainWindowBusyOperation, build: (String => Unit) => A, applyResult: A => TreeFilterSummaryApplyResult): Unit =
    requireEdt()
    require(!hasWorker, "Tree filter summary worker is already admitted")
    val worker = new SwingWorker[A, String]:
      override def doInBackground(): A = build(message => publish(message))

      override def process(chunks: java.util.List[String]): Unit =
        if activeWorker.contains(this) && !isCancelled && !chunks.isEmpty then
          val latest = chunks.get(chunks.size() - 1)
          onProgress(latest)
          busy.update(operation, latest)
        else if !chunks.isEmpty then logger.fine("Discarded stale tree filter summary progress")

      override def done(): Unit =
        var finishMessage: Option[String] = None
        var retryRequested = false
        try
          if activeWorker.contains(this) then
            applyResult(get()) match
              case TreeFilterSummaryApplyResult.Applied(message) => finishMessage = message
              case TreeFilterSummaryApplyResult.RetryLatestSummary(message) =>
                finishMessage = Some(message)
                retryRequested = true
          else logger.fine("Discarded stale tree filter summary result")
        catch
          case _: CancellationException => logger.fine("Tree filter summary cancelled")
          case error: Exception =>
            logger.log(Level.WARNING, "Tree filter summary failed", error)
            if activeWorker.contains(this) then
              onFailure()
              finishMessage = Some(I18n.text("tree.status.filterUnavailable"))
        finally
          val ownsCompletion = activeWorker.contains(this)
          if ownsCompletion then activeWorker = None
          busy.finish(operation, if ownsCompletion then finishMessage else None)
          if ownsCompletion then
            try
              if retryRequested then
                try onRetry()
                catch
                  case error: Exception =>
                    logger.log(Level.WARNING, "Tree filter summary retry failed", error)
                    if !hasWorker then onFailure()
            finally onCompletion()

    activeWorker = Some(worker)
    worker.execute()

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Tree filter summary lifecycle must run on the EDT")
