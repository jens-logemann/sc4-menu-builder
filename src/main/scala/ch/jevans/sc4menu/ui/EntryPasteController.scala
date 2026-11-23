package ch.jevans.sc4menu.ui

import javax.swing.{SwingUtilities, SwingWorker}
import scala.collection.mutable
import scala.util.control.NonFatal

/** FIFO edit admission. The Boolean returned to Swing means admitted, not applied. */
final class EntryPasteController[C, R](
    currentContext: () => Option[C],
    sameContext: (C, C) => Boolean,
    onStale: () => Unit,
    onFailure: Throwable => Unit,
    ownedSuccessor: (C, C, R) => Boolean
):
  private final class Request(
      var context: C,
      val prepare: C => (() => R),
      val apply: (C, R) => Boolean,
      val complete: Boolean => Unit,
      val mayRebase: Boolean,
      val isResultCurrent: () => Boolean
  ):
    private var settled = false
    def settle(changed: Boolean): Unit =
      if !settled then
        settled = true
        try complete(changed)
        catch case NonFatal(error) => onFailure(error)

  private val pending = mutable.Queue.empty[Request]
  private var active: Option[(Request, SwingWorker[R, Unit])] = None
  private var generation = 0L

  def request(context: C, prepare: C => (() => R), apply: (C, R) => Boolean, complete: Boolean => Unit,
      mayRebase: Boolean = true, isResultCurrent: () => Boolean = () => true): Boolean =
    requireEdt()
    pending.enqueue(Request(context, prepare, apply, complete, mayRebase, isResultCurrent))
    startNext()
    true

  /** Reset/close release callbacks once; retired workers cannot apply or settle newer requests. */
  def cancel(): Unit =
    requireEdt()
    generation += 1
    val previous = active
    val queued = pending.dequeueAll(_ => true).toVector
    active = None
    previous.foreach { (request, worker) =>
      worker.cancel(true)
      request.settle(false)
    }
    queued.foreach(_.settle(false))

  private def current(context: C): Boolean = currentContext().exists(sameContext(context, _))

  private def startNext(): Unit =
    requireEdt()
    while active.isEmpty && pending.nonEmpty do
      val request = pending.dequeue()
      val admitted = generation
      try
        if !current(request.context) then
          onStale()
          request.settle(false)
        else
          // Capture is EDT-only; the returned computation must use captured values exclusively.
          val build = request.prepare(request.context)
          val worker = new SwingWorker[R, Unit]:
            override def doInBackground(): R = build()
            override def done(): Unit =
              if active.exists(_._2 eq this) then
                try
                  if !isCancelled && current(request.context) && active.exists(_._2 eq this) && admitted == generation then
                    val result = get()
                    val fresh = request.isResultCurrent()
                    if isCancelled || admitted != generation || !active.exists(_._2 eq this) then request.settle(false)
                    else if !current(request.context) then
                      onStale()
                      request.settle(false)
                    else if !fresh then
                      // Source-cache turnover is not a revoked edit: recapture before queued edits.
                      active = None
                      pending.prepend(request)
                      startNext()
                    else
                      val changed = request.apply(request.context, result)
                      if changed && active.exists(_._2 eq this) then
                        // Rebase only requests admitted against this exact pre-edit context.
                        currentContext().filter(next => ownedSuccessor(request.context, next, result)).foreach { next =>
                          pending.filter(queued => queued.mayRebase && sameContext(queued.context, request.context)).foreach(_.context = next)
                        }
                      request.settle(changed)
                  else
                    if !isCancelled then onStale()
                    request.settle(false)
                catch
                  case error: InterruptedException =>
                    Thread.currentThread().interrupt()
                    if active.exists(_._2 eq this) then onFailure(error)
                    request.settle(false)
                  case NonFatal(error) =>
                    if active.exists(_._2 eq this) then onFailure(Option(error.getCause).getOrElse(error))
                    request.settle(false)
                finally
                  if active.exists(_._2 eq this) then
                    active = None
                    startNext()
          if admitted == generation && active.isEmpty then
            active = Some(request -> worker)
            worker.execute()
          else request.settle(false)
      catch
        case error: InterruptedException =>
          if active.exists(_._1 eq request) then active = None
          Thread.currentThread().interrupt()
          if admitted == generation then onFailure(error)
          request.settle(false)
        case NonFatal(error) =>
          if active.exists(_._1 eq request) then active = None
          if admitted == generation then onFailure(error)
          request.settle(false)

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Entry paste lifecycle must run on the EDT")
