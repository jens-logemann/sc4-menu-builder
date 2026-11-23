package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.EntryRowSearchIndex
import ch.jevans.sc4menu.i18n.I18n

import java.util.concurrent.CancellationException
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

object EntryRowsRefreshController:
  final case class Request private[ui] (generation: Long)
  final case class Result(
      rows: EntryTableRowsBuilder.Result,
      savedSearchIndex: Option[EntryRowSearchIndex],
      usedPersistentSnapshot: Boolean
  )

/** EDT-owned lifecycle. Domain capture/cache policy remains with the window; browsing owns accepted publication. */
final class EntryRowsRefreshController(
    busy: MainWindowBusySlot,
    logger: Logger,
    onFailure: String => Unit,
    onRowsReady: () => Unit,
    onCompletion: () => Unit
):
  import EntryRowsRefreshController.*

  private var generation = 0L
  @volatile private var activeWorker: Option[SwingWorker[Result, Unit]] = None

  // Prewarm cancellation checkpoints also read admission from background threads.
  def isIdle: Boolean = activeWorker.isEmpty

  /** Call before cache lookup: even a cache hit supersedes an older background projection. */
  def beginRequest(): Request =
    requireEdt()
    generation += 1
    cancelWorker()
    forgetWorker()
    busy.cancel()
    Request(generation)

  // Reset callers cancel before clearing other background state, then release ownership at their existing boundary.
  def cancelWorker(): Unit =
    requireEdt()
    activeWorker.foreach(_.cancel(true))

  def forgetWorker(): Unit =
    requireEdt()
    activeWorker = None

  def start(
      request: Request,
      build: (() => Boolean) => Result,
      isContextCurrent: () => Boolean,
      onPublish: Result => Unit,
      onContextChanged: Option[() => Unit] = None
  ): Unit =
    requireEdt()
    require(request.generation == generation && activeWorker.isEmpty, "Entry row request is no longer available")
    val operation = busy.begin(I18n.text("entries.status.building"))
    val worker = new SwingWorker[Result, Unit]:
      override def doInBackground(): Result = build(() => isCancelled)

      override def done(): Unit =
        var finishMessage: Option[String] = None
        var retryContext = false
        try
          if !activeWorker.contains(this) then logger.fine("Discarded stale entry row result")
          else if isCancelled then logger.fine("Entry table row build cancelled")
          else
            val result = get()
            if request.generation == generation && isContextCurrent() then
              onPublish(result)
              finishMessage = Some(I18n.text("entries.status.ready"))
            else if request.generation == generation && onContextChanged.nonEmpty then retryContext = true
        catch
          case _: CancellationException => logger.fine("Entry table row build cancelled")
          case error: Exception =>
            logger.log(Level.WARNING, "Entry table rows build failed", error)
            if activeWorker.contains(this) then
              val message = I18n.text("entries.status.rowsUnavailable")
              onFailure(message)
              finishMessage = Some(message)
        finally
          val ownsCompletion = activeWorker.contains(this)
          if ownsCompletion then activeWorker = None
          try
            if ownsCompletion && !retryContext then onRowsReady()
          catch
            case error: Exception => logger.log(Level.WARNING, "Entry row readiness failed", error)
          finally
            busy.finish(operation, if ownsCompletion then finishMessage else None)
            if ownsCompletion && request.generation == generation && activeWorker.isEmpty then
              if retryContext then onContextChanged.foreach(_())
              if request.generation == generation && activeWorker.isEmpty then onCompletion()

    activeWorker = Some(worker)
    worker.execute()

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Entry row lifecycle must run on the EDT")
