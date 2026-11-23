package ch.jevans.sc4menu.ui

import java.awt.Toolkit
import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

/** Read-only work settles physically before admitting a still-current write continuation. */
private[ui] object WorkspaceReadOnlyPreflight:
  def await[A](isCurrent: () => Boolean, validate: () => Either[String, A],
      rejected: => Either[String, A], failure: Throwable => String)(
      present: ManagedMigrationProgress.Presenter): Either[String, A] =
    require(SwingUtilities.isEventDispatchThread, "Workspace preflight must start on EDT")
    if !isCurrent() then return rejected
    var result: Either[String, A] = rejected
    var started = false
    var completed = false
    var presentationFailed = false
    val fallback = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
    def finishSafely(finish: () => Unit): Unit =
      try finish()
      catch case NonFatal(_) => presentationFailed = true
    try present { finish =>
      require(!started, "Workspace preflight must start once")
      val worker = new SwingWorker[Either[String, A], Unit]:
        override def doInBackground() = validate()
        override def done(): Unit =
          try result = get()
          catch case NonFatal(error) =>
            val cause = Option(error.getCause).getOrElse(error)
            result = Left(failure(cause))
          finally
            completed = true
            try finishSafely(finish)
            finally fallback.exit()
      started = true
      try worker.execute()
      catch case NonFatal(_) =>
        completed = true
        finishSafely(finish)
    }
    catch case NonFatal(_) => presentationFailed = true
    // A hidden/disposed dialog cannot release continuation while filesystem validation is running.
    val endedEarly = !completed
    if started && !completed then require(fallback.enter(), "Could not settle workspace preflight")
    if !started || endedEarly || presentationFailed || !isCurrent() then rejected else result
