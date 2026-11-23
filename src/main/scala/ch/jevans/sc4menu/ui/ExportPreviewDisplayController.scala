package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{MenuEntryRef, MenuExportPlan, MenuExportTargetKey}

import java.util.concurrent.CancellationException
import java.util.logging.{Level, Logger}
import javax.swing.SwingWorker

private enum ExportPreviewDisplayProgress:
  case Status(message: String)
  case Partial(resolution: ExportPreviewDisplayResolution)

final class ExportPreviewDisplayController(
    panel: ExportPreviewPanel,
    logger: Logger,
    onResolved: ExportPreviewDisplayResolution => Unit
):
  private var resolution = ExportPreviewDisplayResolution.Empty
  private var worker: Option[SwingWorker[ExportPreviewDisplayResolution, ExportPreviewDisplayProgress]] = None
  private var workerSignature: Option[Vector[MenuExportTargetKey]] = None
  private var completedSignature: Option[Vector[MenuExportTargetKey]] = None

  def labelFor(entry: MenuEntryRef): Option[String] =
    resolution.labelFor(entry)

  def labelsSnapshot: Map[MenuEntryRef, String] =
    resolution.labelsByEntry

  def isIdle: Boolean =
    worker.forall(_.isDone)

  def needsResolution(plan: MenuExportPlan): Boolean =
    val signature = ExportPreviewDisplayResolution.signature(plan)
    signature.nonEmpty && !completedSignature.contains(signature)

  def cancelActive(): Unit =
    worker.foreach(_.cancel(true))
    worker = None
    workerSignature = None

  def complete(nextResolution: ExportPreviewDisplayResolution): Unit =
    cancelActive()
    resolution = nextResolution
    completedSignature = Some(nextResolution.signature)
    onResolved(resolution)

  def clear(): Unit =
    cancelActive()
    resolution = ExportPreviewDisplayResolution.Empty
    completedSignature = None

  def ensure(
      plan: MenuExportPlan
  )(
      resolve: (String => Unit, ExportPreviewDisplayResolution => Unit, () => Boolean) => ExportPreviewDisplayResolution
  ): Boolean =
    val signature = ExportPreviewDisplayResolution.signature(plan)
    if signature.isEmpty then
      clear()
      false
    else if completedSignature.contains(signature) then false
    else if workerSignature.contains(signature) then true
    else
      resolution = ExportPreviewDisplayResolution.Empty
      completedSignature = None
      worker.foreach(_.cancel(true))
      workerSignature = Some(signature)
      val nextWorker = workerFor(signature, resolve)
      worker = Some(nextWorker)
      nextWorker.execute()
      true

  private def workerFor(
      signature: Vector[MenuExportTargetKey],
      resolve: (String => Unit, ExportPreviewDisplayResolution => Unit, () => Boolean) => ExportPreviewDisplayResolution
  ): SwingWorker[ExportPreviewDisplayResolution, ExportPreviewDisplayProgress] =
    val queuedAt = System.nanoTime()
    new SwingWorker[ExportPreviewDisplayResolution, ExportPreviewDisplayProgress]:
      override def doInBackground(): ExportPreviewDisplayResolution =
        logger.info(s"Started export preview label worker after ${(System.nanoTime() - queuedAt) / 1000000L} ms queue time")
        resolve(
          message => publish(ExportPreviewDisplayProgress.Status(message)),
          partial => publish(ExportPreviewDisplayProgress.Partial(partial)),
          () => isCancelled
        )

      override def process(chunks: java.util.List[ExportPreviewDisplayProgress]): Unit =
        chunks.forEach {
          case ExportPreviewDisplayProgress.Status(message) =>
            panel.setStatus(message, busy = true)
          case ExportPreviewDisplayProgress.Partial(partial) if workerSignature.contains(partial.signature) =>
            resolution =
              if resolution.signature == partial.signature then resolution.mergedWith(partial)
              else partial
            logger.info(s"Published ${partial.labelsByEntry.size} priority export preview labels")
            onResolved(resolution)
          case _ => ()
        }

      override def done(): Unit =
        try
          val nextResolution = get()
          if workerSignature.contains(nextResolution.signature) then
            resolution =
              if resolution.signature == nextResolution.signature then resolution.mergedWith(nextResolution)
              else nextResolution
            worker = None
            workerSignature = None
            completedSignature = Some(nextResolution.signature)
            logger.info(s"Resolved ${resolution.labelsByEntry.size} export preview labels")
            onResolved(resolution)
        catch
          case _: CancellationException =>
            ()
          case error: Exception =>
            val root = Option(error.getCause).getOrElse(error)
            logger.log(Level.WARNING, "Export preview display resolution failed", root)
            if workerSignature.contains(signature) then
              worker = None
              workerSignature = None
              panel.setStatus(I18n.text("export.status.previewNamesUnavailable"), busy = false)
