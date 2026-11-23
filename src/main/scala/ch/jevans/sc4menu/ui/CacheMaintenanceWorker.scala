package ch.jevans.sc4menu.ui

import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

/** Owns maintenance UI lifetime and admission until uncancelled filesystem work completes. */
final class CacheMaintenanceWorker[A](busy: MainWindowBusySlot, logger: Logger, isOpen: () => Boolean, admission: CacheMaintenanceAdmission = CacheMaintenanceAdmission()):
  private var worker: Option[SwingWorker[A, String]] = None
  private var confirmation: Option[Long] = None
  private var revision = 0L
  def isIdle: Boolean = worker.isEmpty && confirmation.isEmpty

  def retire(): Unit =
    requireEdt()
    revision += 1
    confirmation = None
    busy.cancel()

  def start(confirm: () => Boolean, message: String, build: () => A,
      showSuccess: A => String, showFailure: Throwable => String): Boolean =
    startWithProgress(confirm, message, _ => build(), showSuccess, showFailure)

  def startWithProgress(confirm: () => Boolean, message: String, build: (String => Unit) => A,
      showSuccess: A => String, showFailure: Throwable => String, isCurrent: () => Boolean = () => true,
      onProgress: (MainWindowBusyOperation, String) => Unit = busy.update): Boolean =
    requireEdt()
    if !isOpen() || !isIdle then return false
    val lease = admission.acquire() match
      case Some(value) => value
      case None => return false
    var launched = false
    revision += 1
    val capturedRevision = revision
    confirmation = Some(capturedRevision)
    def ownsConfirmation: Boolean = confirmation.contains(capturedRevision)
    try
      if !confirm() || !ownsConfirmation || !isOpen() || !isCurrent() then return false
      val operation = busy.begin(message)
      if !ownsConfirmation || !isOpen() || !isCurrent() then
        busy.finish(operation)
        return false
      val next = new SwingWorker[A, String]:
        def ownsWorker: Boolean = worker.exists(_ eq this)
        def mayPresent: Boolean = ownsWorker && capturedRevision == revision && isOpen() && isCurrent()
        override def doInBackground(): A = build(text => publish(text))
        override def process(chunks: java.util.List[String]): Unit =
          if mayPresent && !chunks.isEmpty then onProgress(operation, chunks.get(chunks.size() - 1))
        override def done(): Unit =
          var terminal: Option[String] = None
          try
            if mayPresent then terminal = Some(showSuccess(get()))
          catch
            case error: Exception =>
              val root = Option(error.getCause).getOrElse(error)
              logger.log(Level.SEVERE, "Cache maintenance failed", root)
              if mayPresent then terminal = Some(showFailure(root))
          finally
            val message = if mayPresent then terminal else None
            if ownsWorker then worker = None
            try busy.finish(operation, message)
            finally admission.release(lease)
      worker = Some(next)
      confirmation = None
      try
        next.execute()
        launched = true
      catch
        case error: Exception =>
          if worker.exists(_ eq next) then worker = None
          busy.finish(operation)
          throw error
      true
    finally
      if ownsConfirmation then confirmation = None
      if !launched then admission.release(lease)

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Cache maintenance lifecycle must run on the EDT")
