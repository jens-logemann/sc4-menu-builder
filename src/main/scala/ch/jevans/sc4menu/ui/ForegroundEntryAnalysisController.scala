package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import java.util.concurrent.CancellationException
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}

object ForegroundEntryAnalysisController:
  final case class Request(
      parentId: Option[String],
      mode: TargetAnalysisDisplayMode,
      candidateScope: Option[AllEntryAnalysisCandidateScope]
  )
  final case class Publication(operation: MainWindowBusyOperation, isCurrent: () => Boolean):
    def finish(busy: MainWindowBusySlot, message: String, onIdle: () => Unit): Unit =
      applyIfCurrent(busy, () => busy.finish(operation, message), onIdle)

    def update(busy: MainWindowBusySlot, message: String, onIdle: () => Unit): Unit =
      applyIfCurrent(busy, () => busy.update(operation, message), onIdle)

    // Cached rendering can release this operation while its foreground request stays owned.
    private def applyIfCurrent(busy: MainWindowBusySlot, onOwned: () => Unit, onIdle: () => Unit): Unit =
      if isCurrent() then
        if busy.isCurrent(operation) then onOwned()
        else if !busy.isActive then onIdle()

/** Foreground lifecycle only; analysis inputs, cache work and UI rendering remain caller-owned. */
final class ForegroundEntryAnalysisController[A](busy: MainWindowBusySlot, logger: Logger):
  import ForegroundEntryAnalysisController.*
  private final case class Active(worker: SwingWorker[A, A], request: Request, revision: Long)
  @volatile private var activeSlot: Option[Active] = None
  private var revision = 0L

  def isIdle: Boolean = activeSlot.isEmpty
  def request: Option[Request] = activeSlot.map(_.request)

  def cancelWorker(): Unit =
    requireEdt()
    activeSlot.foreach(_.worker.cancel(true))

  def forgetWorker(): Unit =
    requireEdt()
    revision += 1
    activeSlot = None

  def revoke(): Unit =
    requireEdt()
    cancelWorker()
    forgetWorker()
    busy.cancel()

  def revokeScopes(scopes: Set[Option[String]]): Unit =
    requireEdt()
    if request.exists(value => scopes.contains(value.parentId)) then revoke()

  def start(
      request: Request,
      operation: MainWindowBusyOperation,
      build: (() => Unit, A => Unit) => A,
      isContextCurrent: () => Boolean,
      onProgress: (A, Publication) => Unit,
      onPublish: (A, Publication) => Unit,
      onFailure: String => Unit,
      onCompletion: (() => Boolean) => Unit
  ): Unit =
    requireEdt()
    require(isIdle, "Foreground analysis is already active")
    revision += 1
    val capturedRevision = revision
    val worker = new SwingWorker[A, A]:
      def ownsWorker: Boolean = activeSlot.exists(slot => (slot.worker eq this) && slot.revision == capturedRevision)
      def mayPublish: Boolean = ownsWorker && !isCancelled && isContextCurrent()

      override def doInBackground(): A =
        build(() => if isCancelled then throw CancellationException("Entry analysis cancelled"), partial => publish(partial))

      override def process(chunks: java.util.List[A]): Unit =
        if !chunks.isEmpty && mayPublish then onProgress(chunks.get(chunks.size() - 1), Publication(operation, () => mayPublish))

      override def done(): Unit =
        var finishMessage: Option[String] = None
        val cancelled = isCancelled
        try
          if mayPublish then
            val result = get()
            onPublish(result, Publication(operation, () => mayPublish))
        catch
          case _: CancellationException => logger.fine("Entry analysis cancelled")
          case error: Exception =>
            logger.log(Level.SEVERE, "Entry analysis failed", error)
            if mayPublish then
              val message = I18n.text("entries.status.analysisFailed", Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
              onFailure(message)
              if mayPublish then finishMessage = Some(message)
        finally
          val ownsCompletion = ownsWorker
          if ownsCompletion then activeSlot = None
          def mayComplete: Boolean = ownsCompletion && revision == capturedRevision && isIdle && !cancelled && isContextCurrent()
          busy.finish(operation, if mayComplete then finishMessage else None)
          if mayComplete then onCompletion(() => mayComplete)

    activeSlot = Some(Active(worker, request, capturedRevision))
    worker.execute()

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Foreground analysis lifecycle must run on the EDT")
