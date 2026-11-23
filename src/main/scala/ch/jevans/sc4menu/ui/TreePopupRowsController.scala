package ch.jevans.sc4menu.ui

import java.util.concurrent.CancellationException
import scala.util.control.NonFatal
import javax.swing.{SwingUtilities, SwingWorker}

/** Owns popup preparation only. Cache/UI publication remains on EDT behind captured currentness. */
final class TreePopupRowsController(onFailure: Throwable => Unit):
  private var generation = 0L
  private var worker: Option[SwingWorker[MenuScopeRowsBuild, Unit]] = None

  def isPreparing: Boolean =
    requireEdt()
    worker.nonEmpty

  def cancel(): Unit =
    requireEdt()
    generation += 1
    val previous = worker
    worker = None
    previous.foreach(_.cancel(true))

  def request(preparation: MenuScopeRowsPreparation, mayPublish: () => Boolean)(show: MenuScopeRowsBuild => Unit): Unit =
    requireEdt()
    cancel()
    val admitted = generation
    def current: Boolean = admitted == generation && mayPublish() && preparation.isCurrent()
    def publishResult(result: MenuScopeRowsBuild): Unit =
      if current then
        preparation.publish(result)
        if current then show(result)
    preparation.ready match
      case Some(result) =>
        try publishResult(result)
        catch case NonFatal(error) => onFailure(error)
      case None =>
        val next = new SwingWorker[MenuScopeRowsBuild, Unit]:
          override def doInBackground(): MenuScopeRowsBuild = preparation.build(() => isCancelled)
          override def done(): Unit =
            if worker.contains(this) then
              worker = None
              try
                if !isCancelled && current then publishResult(get())
              catch
                case _: CancellationException => ()
                case NonFatal(error) => onFailure(Option(error.getCause).getOrElse(error))
        worker = Some(next)
        try next.execute()
        catch
          case NonFatal(error) =>
            if worker.contains(next) then worker = None
            onFailure(error)

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Tree popup preparation lifecycle must run on the EDT")
