package ch.jevans.sc4menu.ui

final class MainWindowBusySlot(beginOperation: String => MainWindowBusyOperation):
  private var currentOperation: Option[MainWindowBusyOperation] = None
  private var revision = 0L

  def begin(message: String): MainWindowBusyOperation =
    revision += 1
    val capturedRevision = revision
    val previous = currentOperation
    currentOperation = None
    previous.foreach(_.finish())
    val operation = beginOperation(message)
    if capturedRevision == revision then currentOperation = Some(operation)
    else operation.finish()
    operation

  def isActive: Boolean =
    currentOperation.nonEmpty

  def isCurrent(operation: MainWindowBusyOperation): Boolean =
    currentOperation.exists(_ eq operation)

  def update(operation: MainWindowBusyOperation, message: String): Unit =
    if isCurrent(operation) then operation.update(message)

  def updateCurrent(message: String): Unit =
    currentOperation.foreach(_.update(message))

  def finish(operation: MainWindowBusyOperation): Unit =
    finish(operation, None)

  def finish(operation: MainWindowBusyOperation, message: String): Unit =
    finish(operation, Some(message))

  def finish(operation: MainWindowBusyOperation, message: Option[String]): Unit =
    if isCurrent(operation) then
      revision += 1
      currentOperation = None
      message match
        case Some(value) => operation.finish(value)
        case None        => operation.finish()
    else operation.finish()

  def finishCurrent(message: Option[String] = None): Unit =
    revision += 1
    currentOperation.foreach { operation =>
      currentOperation = None
      message match
        case Some(value) => operation.finish(value)
        case None        => operation.finish()
    }

  def cancel(): Unit =
    finishCurrent()
