package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import java.util.concurrent.CancellationException
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

object TreeModelBuildController:
  final case class Request private[ui] (generation: Long)

/** Owns worker lifecycle; the browsing owner supplies captured builders and view publication. */
final class TreeModelBuildController[A](
    busy: MainWindowBusySlot,
    logger: Logger,
    onFailure: () => Unit,
    onCompletion: () => Unit
):
  import TreeModelBuildController.*
  private var generation = 0L
  private var pendingRequest: Option[Request] = None
  @volatile private var activeWorker: Option[SwingWorker[A, Unit]] = None

  def isIdle: Boolean = activeWorker.isEmpty

  def beginRequest(): Request =
    requireEdt()
    generation += 1
    cancelWorker()
    busy.cancel()
    val request = Request(generation)
    pendingRequest = Some(request)
    request

  def cancelWorker(): Unit =
    requireEdt()
    activeWorker.foreach(_.cancel(true))

  def forgetWorker(): Unit =
    requireEdt()
    activeWorker = None
    pendingRequest = None

  def start(
      request: Request,
      operation: MainWindowBusyOperation,
      build: (() => Boolean) => A,
      isContextCurrent: () => Boolean,
      onPublish: A => Unit,
      onSettled: () => Unit
  ): Unit =
    requireEdt()
    require(pendingRequest.contains(request) && request.generation == generation, "Tree model request is no longer available")
    pendingRequest = None
    val worker = new SwingWorker[A, Unit]:
      override def doInBackground(): A = build(() => isCancelled)

      override def done(): Unit =
        var finishMessage: Option[String] = None
        def ownsWorker: Boolean = activeWorker.contains(this) && request.generation == generation
        try
          if !ownsWorker then logger.fine("Discarded stale menu tree result")
          else if isCancelled then logger.fine("Menu tree build cancelled")
          else if isContextCurrent() then
            val result = get()
            onPublish(result)
            if ownsWorker && isContextCurrent() then finishMessage = Some(I18n.text("tree.status.ready"))
        catch
          case _: CancellationException => logger.fine("Menu tree build cancelled")
          case error: Exception =>
            logger.log(Level.WARNING, "Menu tree build failed", error)
            if ownsWorker && isContextCurrent() then
              onFailure()
              finishMessage = Some(I18n.text("tree.status.unavailable"))
        finally
          val ownsCompletion = ownsWorker
          if ownsCompletion then activeWorker = None
          try
            if ownsCompletion && isContextCurrent() then onSettled()
          catch
            case error: Exception => logger.log(Level.WARNING, "Menu tree settlement failed", error)
          finally
            val mayComplete = ownsCompletion && request.generation == generation && activeWorker.isEmpty && isContextCurrent()
            busy.finish(operation, if mayComplete then finishMessage else None)
            if mayComplete && request.generation == generation && activeWorker.isEmpty && isContextCurrent() then onCompletion()

    activeWorker = Some(worker)
    worker.execute()

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Tree model lifecycle must run on the EDT")
