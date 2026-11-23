package ch.jevans.sc4menu.ui

import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

/** Owns delta presentation; admitted output reads/cache work finish without cancellation. */
final class GeneratedOutputRefreshWorker[A](busy: MainWindowBusySlot, isOpen: () => Boolean,
    execute: Option[SwingWorker[A, Unit] => Unit] = None):
  private final case class Active(worker: SwingWorker[A, Unit], operation: MainWindowBusyOperation, abandonQueued: () => Unit)
  private var activeSlot: Option[Active] = None
  private var revision = 0L

  def retire(): Unit =
    requireEdt()
    revision += 1
    val previous = activeSlot
    activeSlot = None
    previous.foreach { value =>
      try value.abandonQueued()
      finally busy.finish(value.operation)
    }

  def start(
      message: String,
      build: () => A,
      isCurrent: () => Boolean,
      onResult: (A, () => Boolean) => Unit,
      onFailure: (Throwable, () => Boolean) => Unit,
      abandonQueued: () => Unit = () => ()
  ): Boolean =
    var transferred = false
    try
      transferred = startAdmitted(message, build, isCurrent, onResult, onFailure, abandonQueued)
      transferred
    finally if !transferred then abandonQueued()

  private def startAdmitted(message: String, build: () => A, isCurrent: () => Boolean,
      onResult: (A, () => Boolean) => Unit, onFailure: (Throwable, () => Boolean) => Unit, abandonQueued: () => Unit): Boolean =
    requireEdt()
    if !isOpen() || !isCurrent() then return false
    val capturedRevision = revision + 1
    retire()
    if capturedRevision != revision || activeSlot.nonEmpty || !isOpen() || !isCurrent() then return false
    val operation = busy.begin(message)
    if capturedRevision != revision || activeSlot.nonEmpty || !busy.isCurrent(operation) || !isOpen() || !isCurrent() then
      busy.finish(operation)
      return false
    final class RefreshWorker extends SwingWorker[A, Unit]:
      def ownsWorker: Boolean = activeSlot.exists(_.worker eq this)
      def mayPublish: Boolean = ownsWorker && isOpen() && isCurrent()
      def settle(result: => A): Unit =
        try
          if mayPublish then
            try onResult(result, () => mayPublish)
            catch
              case NonFatal(error) =>
                val root = Option(error.getCause).getOrElse(error)
                if mayPublish then onFailure(root, () => mayPublish)
        finally
          if ownsWorker then activeSlot = None
          try abandonQueued()
          finally busy.finish(operation)
      override def doInBackground(): A = build()
      override def done(): Unit = settle(get())
    val worker = new RefreshWorker
    activeSlot = Some(Active(worker, operation, abandonQueued))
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
    require(SwingUtilities.isEventDispatchThread, "Generated output refresh lifecycle must run on the EDT")
