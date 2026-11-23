package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.EntryRowSearchIndex
import java.util.concurrent.CancellationException
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

/** Owns only worker lifecycle; row capture, persistent IO and publication freshness are supplied by the coordinator. */
final class EntryRowSnapshotPrewarmController(logger: Logger, onCompletion: () => Unit):
  private var activeWorker: Option[SwingWorker[Option[EntryRowSearchIndex], Unit]] = None

  def isRunning: Boolean =
    requireEdt()
    activeWorker.exists(!_.isDone)

  def cancel(): Unit =
    requireEdt()
    activeWorker.foreach(_.cancel(true))
    activeWorker = None

  def start(
      build: (() => Boolean) => Option[EntryRowSearchIndex],
      isCurrent: () => Boolean,
      onPublish: EntryRowSearchIndex => Unit
  ): Unit =
    requireEdt()
    require(!isRunning, "Entry row snapshot prewarm is already running")
    val worker = new SwingWorker[Option[EntryRowSearchIndex], Unit]:
      override def doInBackground(): Option[EntryRowSearchIndex] = build(() => this.isCancelled)

      override def done(): Unit =
        try
          if !activeWorker.contains(this) then logger.fine("Discarded unowned all-entry row snapshot prewarm result")
          else if isCancelled then logger.fine("All-entry row snapshot prewarm cancelled")
          else
            val index = get()
            if isCurrent() then
              index.foreach { next =>
                onPublish(next)
                logger.info(s"All-entry row snapshot prewarmed; rows=${next.snapshotRows.size}")
              }
            else logger.fine("Discarded stale all-entry row snapshot prewarm result")
        catch
          case _: CancellationException => logger.fine("All-entry row snapshot prewarm cancelled")
          case error: Exception =>
            val root = Option(error.getCause).getOrElse(error)
            logger.log(Level.WARNING, "All-entry row snapshot prewarm failed", root)
        finally
          if activeWorker.contains(this) then
            activeWorker = None
            onCompletion()

    activeWorker = Some(worker)
    worker.execute()

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Entry row snapshot prewarm lifecycle must run on the EDT")
