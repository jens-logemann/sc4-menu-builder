package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.Cursor
import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.ExecutionException
import java.util.logging.{Level, Logger}
import javax.swing.{JFrame, JProgressBar, SwingUtilities, SwingWorker, Timer}
import scala.util.control.NonFatal

enum MainWindowBusyStageThread:
  case Edt
  case Background

final case class MainWindowBusyStage(
    message: String,
    run: () => Unit,
    thread: MainWindowBusyStageThread = MainWindowBusyStageThread.Edt
)

object MainWindowBusyStage:
  def edt(message: String)(run: => Unit): MainWindowBusyStage =
    MainWindowBusyStage(message, () => run, MainWindowBusyStageThread.Edt)

  def background(message: String)(run: => Unit): MainWindowBusyStage =
    MainWindowBusyStage(message, () => run, MainWindowBusyStageThread.Background)

final class MainWindowBusyOperation private[ui] (
    private val controller: MainWindowBusyController,
    private val id: Long
) extends AutoCloseable:
  @volatile private var closed = false

  def update(message: String): Unit =
    if !closed then controller.updateOperation(id, message)

  def finish(message: String): Unit =
    finish(Some(message))

  def finish(): Unit =
    finish(None)

  private def finish(message: Option[String]): Unit =
    if !closed then
      closed = true
      controller.closeOperation(id, message)

  override def close(): Unit =
    finish()

final class MainWindowBusyController(
    owner: JFrame,
    statusLabel: PulsingLabel,
    progress: JProgressBar,
    logger: Logger
):
  private final case class BusyOperation(id: Long, message: String)

  private var operations = Vector.empty[BusyOperation]
  private var nextOperationId = 0L

  progress.setIndeterminate(true)
  progress.setVisible(false)

  def isBusy: Boolean =
    onEdtAndWait(operations.nonEmpty)

  def begin(message: String): MainWindowBusyOperation =
    onEdtAndWait {
      nextOperationId += 1
      val id = nextOperationId
      operations = operations :+ BusyOperation(id, message)
      renderBusy(message)
      new MainWindowBusyOperation(this, id)
    }

  def runStages(
      stages: Vector[MainWindowBusyStage],
      doneMessage: String,
      failurePrefix: String = I18n.text("busy.failure.operation"),
      onSuccess: () => Unit = () => ()
  ): Unit =
    if stages.isEmpty then
      statusLabel.setText(doneMessage)
      statusLabel.setBusy(false)
      onSuccess()
    else SwingUtilities.invokeLater(() => start(stages, doneMessage, failurePrefix, onSuccess))

  private def start(
      stages: Vector[MainWindowBusyStage],
      doneMessage: String,
      failurePrefix: String,
      onSuccess: () => Unit
  ): Unit =
    val operation = beginOnEdt(stages.head.message)
    runStage(operation, stages, index = 0, doneMessage, failurePrefix, onSuccess)

  private def runStage(
      operation: MainWindowBusyOperation,
      stages: Vector[MainWindowBusyStage],
      index: Int,
      doneMessage: String,
      failurePrefix: String,
      onSuccess: () => Unit
  ): Unit =
    if index >= stages.size then
      operation.finish(doneMessage)
      try onSuccess()
      catch case NonFatal(error) => logger.log(Level.WARNING, "Busy operation completion action failed", error)
    else
      val stage = stages(index)
      operation.update(stage.message)
      stage.thread match
        case MainWindowBusyStageThread.Edt =>
          runEdtStage(operation, stage, stages, index, doneMessage, failurePrefix, onSuccess)
        case MainWindowBusyStageThread.Background =>
          runBackgroundStage(operation, stage, stages, index, doneMessage, failurePrefix, onSuccess)

  private def runEdtStage(
      operation: MainWindowBusyOperation,
      stage: MainWindowBusyStage,
      stages: Vector[MainWindowBusyStage],
      index: Int,
      doneMessage: String,
      failurePrefix: String,
      onSuccess: () => Unit
  ): Unit =
    val timer = Timer(
      80,
      _ =>
        try
          stage.run()
          runStage(operation, stages, index + 1, doneMessage, failurePrefix, onSuccess)
        catch
          case NonFatal(error) =>
            logger.log(Level.WARNING, s"Busy operation failed during stage ${index + 1} of ${stages.size}", error)
            operation.finish(s"$failurePrefix; see log.")
    )
    timer.setRepeats(false)
    timer.start()

  private def runBackgroundStage(
      operation: MainWindowBusyOperation,
      stage: MainWindowBusyStage,
      stages: Vector[MainWindowBusyStage],
      index: Int,
      doneMessage: String,
      failurePrefix: String,
      onSuccess: () => Unit
  ): Unit =
    val worker = new SwingWorker[Unit, Unit]:
      override def doInBackground(): Unit =
        stage.run()

      override def done(): Unit =
        try
          get()
          runStage(operation, stages, index + 1, doneMessage, failurePrefix, onSuccess)
        catch
          case error: ExecutionException =>
            val cause = Option(error.getCause).getOrElse(error)
            logger.log(Level.WARNING, s"Busy operation failed during stage ${index + 1} of ${stages.size}", cause)
            operation.finish(s"$failurePrefix; see log.")
          case _: InterruptedException =>
            Thread.currentThread().interrupt()
            operation.finish(s"$failurePrefix was interrupted")

    worker.execute()

  private[ui] def updateOperation(id: Long, message: String): Unit =
    onEdt {
      operations.indexWhere(_.id == id) match
        case -1 => ()
        case index =>
          operations = operations.updated(index, operations(index).copy(message = message))
          renderBusy(message)
    }

  private[ui] def closeOperation(id: Long, message: Option[String]): Unit =
    onEdt {
      operations = operations.filterNot(_.id == id)
      operations.lastOption match
        case Some(operation) =>
          renderBusy(operation.message)
        case None =>
          finishAll(message)
    }

  private def beginOnEdt(message: String): MainWindowBusyOperation =
    nextOperationId += 1
    val id = nextOperationId
    operations = operations :+ BusyOperation(id, message)
    renderBusy(message)
    new MainWindowBusyOperation(this, id)

  private def renderBusy(message: String): Unit =
    statusLabel.setText(message)
    statusLabel.setBusy(true)
    progress.setVisible(true)
    progress.setIndeterminate(true)
    owner.setCursor(Cursor.getPredefinedCursor(Cursor.WAIT_CURSOR))
    revalidateProgress()

  private def finishAll(message: Option[String]): Unit =
    statusLabel.setBusy(false)
    message.foreach(statusLabel.setText)
    progress.setVisible(false)
    revalidateProgress()
    owner.setCursor(Cursor.getDefaultCursor)

  private def revalidateProgress(): Unit =
    Option(progress.getParent).foreach { parent =>
      parent.revalidate()
      parent.repaint()
    }
    progress.revalidate()
    progress.repaint()

  private def onEdt(run: => Unit): Unit =
    if SwingUtilities.isEventDispatchThread then run
    else SwingUtilities.invokeLater(() => run)

  private def onEdtAndWait[A](run: => A): A =
    if SwingUtilities.isEventDispatchThread then run
    else
      val result = AtomicReference[Either[Throwable, A]]()
      SwingUtilities.invokeAndWait(() =>
        try result.set(Right(run))
        catch case NonFatal(error) => result.set(Left(error))
      )
      result.get() match
        case Right(value) => value
        case Left(error)  => throw error
