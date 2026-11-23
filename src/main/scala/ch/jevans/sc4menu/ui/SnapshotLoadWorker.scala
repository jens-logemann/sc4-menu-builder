package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

trait SnapshotLoadHost[A]:
  def isOpen: Boolean
  def isCurrent: Boolean
  def updateProgress(message: String): Unit
  def publishLoaded(loaded: A): String
  def finish(isCurrentLoad: Boolean, message: Option[String]): Unit
  def afterLoaded(loaded: A, message: String): Unit

/** Worker lifecycle only. The host retains generation, loader/cache policy and reset/render ordering. */
final class SnapshotLoadWorker[A](logger: Logger, execute: Option[SwingWorker[A, String] => Unit] = None):
  private final case class Active(worker: SwingWorker[A, String], abandonQueued: () => Unit)
  private var active: Option[Active] = None
  private var revision = 0L

  def retireQueued(): Unit =
    requireEdt()
    revision += 1
    val previous = active
    active = None
    previous.foreach(_.abandonQueued())

  def load(build: (String => Unit) => A, host: SnapshotLoadHost[A], abandonQueued: () => Unit = () => ()): Boolean =
    var transferred = false
    try
      transferred = loadAdmitted(build, host, abandonQueued)
      transferred
    finally if !transferred then abandonQueued()

  private def loadAdmitted(build: (String => Unit) => A, host: SnapshotLoadHost[A], abandonQueued: () => Unit): Boolean =
    requireEdt()
    if !host.isOpen || !host.isCurrent then return false
    val capturedRevision = revision + 1
    retireQueued()
    if revision != capturedRevision || !host.isOpen || !host.isCurrent then return false
    final class LoadWorker extends SwingWorker[A, String]:
      override def doInBackground(): A = build(message => publish(message))

      override def process(chunks: java.util.List[String]): Unit =
        if host.isOpen && !chunks.isEmpty then host.updateProgress(chunks.get(chunks.size() - 1))

      def settle(result: => A): Unit =
        try
          var finishMessage: Option[String] = None
          var postLoad: Option[(A, String)] = None
          val isCurrentLoad = host.isOpen && host.isCurrent
          try
            if !isCurrentLoad then logger.fine("Ignoring stale snapshot load result")
            else
              val loaded = result
              val message = host.publishLoaded(loaded)
              finishMessage = Some(message)
              postLoad = Some(loaded -> message)
          catch
            case error: Exception =>
              logger.log(Level.SEVERE, "Snapshot load failed", error)
              finishMessage = Some(I18n.text("startup.status.loadFailed",
                Option(error.getMessage).getOrElse(error.getClass.getSimpleName)))
          finally
            val isOpen = host.isOpen
            host.finish(isCurrentLoad && isOpen, if isOpen then finishMessage else None)
          if host.isOpen then
            postLoad.foreach { case (loaded, message) => host.afterLoaded(loaded, message) }
        finally
          if active.exists(_.worker eq this) then active = None
          abandonQueued()

      override def done(): Unit = settle(get())

    // Running loads deliberately finish; queued retirement never cancels admitted physical IO.
    val worker = new LoadWorker
    active = Some(Active(worker, abandonQueued))
    try
      execute match
        case Some(dispatch) => dispatch(worker)
        case None => worker.execute()
      true
    catch
      case NonFatal(error) =>
        worker.settle(throw error)
        false

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Snapshot load scheduling must run on the EDT")
