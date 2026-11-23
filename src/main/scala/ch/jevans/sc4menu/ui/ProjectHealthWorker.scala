package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

/** Owns Health UI lifetime; admitted background planning is allowed to finish. */
final class ProjectHealthWorker[A](busy: MainWindowBusySlot, logger: Logger, isOpen: () => Boolean):
  private final case class Active(worker: SwingWorker[A, Unit], operation: MainWindowBusyOperation, canRestore: () => Boolean, restore: () => Unit)
  private var activeSlot: Option[Active] = None
  private var revision = 0L
  def isIdle: Boolean = activeSlot.isEmpty

  def retire(): Unit =
    requireEdt()
    revision += 1
    val previous = activeSlot
    activeSlot = None
    previous.foreach { value =>
      try
        if isOpen() && value.canRestore() then value.restore()
      finally busy.finish(value.operation)
    }

  def start(
      build: () => A,
      isCurrent: () => Boolean,
      canRestore: () => Boolean,
      onAcquire: () => Unit,
      onPublish: (A, () => Boolean) => Unit,
      onFailure: Throwable => Unit,
      onRestore: () => Unit
  ): Boolean =
    requireEdt()
    if !isOpen() || !isIdle then return false
    revision += 1
    val capturedRevision = revision
    val operation = busy.begin(I18n.text("health.status.checking"))
    val worker = new SwingWorker[A, Unit]:
      def ownsWorker: Boolean = activeSlot.exists(_.worker eq this)
      def mayPublish: Boolean = ownsWorker && isOpen() && isCurrent()
      override def doInBackground(): A = build()
      override def done(): Unit =
        try
          if mayPublish then
            val result = get()
            onPublish(result, () => mayPublish)
        catch
          case error: Exception =>
            val root = Option(error.getCause).getOrElse(error)
            logger.log(Level.SEVERE, "Managed health check failed", root)
            if mayPublish then onFailure(root)
        finally
          val ownsCompletion = ownsWorker
          if ownsCompletion then activeSlot = None
          def maySettle: Boolean = ownsCompletion && capturedRevision == revision && isIdle && isOpen()
          try
            if maySettle && canRestore() then onRestore()
          finally
            busy.finish(operation, Option.when(maySettle && isCurrent() && canRestore())(I18n.text("health.status.checked")))
    activeSlot = Some(Active(worker, operation, canRestore, onRestore))
    try
      onAcquire()
      if activeSlot.exists(_.worker eq worker) then
        if isOpen() then worker.execute()
        else retire()
    catch
      case error: Exception =>
        if activeSlot.exists(_.worker eq worker) then retire()
        throw error
    true

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Health lifecycle must run on the EDT")
