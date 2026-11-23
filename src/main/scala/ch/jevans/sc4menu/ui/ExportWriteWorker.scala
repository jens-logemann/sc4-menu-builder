package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.util.QueuedWorkAdmission

import java.util.concurrent.{ExecutionException, CancellationException}
import java.util.logging.{Level, Logger}
import javax.swing.{SwingUtilities, SwingWorker}
import scala.util.control.NonFatal

/** Retires UI ownership without cancelling an admitted DAT write or its persistence. */
final class ExportWriteWorker[A](busy: MainWindowBusySlot, logger: Logger, isOpen: () => Boolean,
    execute: Option[SwingWorker[A, Unit] => Unit] = None):
  private var worker: Option[SwingWorker[A, Unit]] = None
  private var reservation: Option[Long] = None
  private var revision = 0L
  def isIdle: Boolean = worker.isEmpty && reservation.isEmpty

  def retire(): Unit =
    requireEdt()
    revision += 1
    busy.cancel()

  def withAdmission(action: (() => Boolean) => Unit): Unit =
    requireEdt()
    if !isOpen() || !isIdle then return
    revision += 1
    val token = revision
    reservation = Some(token)
    try action(() => reservation.contains(token) && revision == token && isOpen())
    finally if reservation.contains(token) then reservation = None

  /** Validation admitted no write; its repair may synchronously request a new plan. */
  def releaseForRepair(): Unit =
    requireEdt()
    if worker.isEmpty then reservation = None

  /** A failed writer's repair starts only after physical/modal admission is released. */
  def continueAfterCompletion(action: () => Unit): Unit =
    requireEdt()
    val token = revision
    SwingUtilities.invokeLater(() => if revision == token && isOpen() && isIdle then action())

  def start(message: String, build: () => A, onCompleted: A => Unit,
      onResult: (A, MainWindowBusyOperation, () => Boolean) => Unit,
      onFailure: (Throwable, MainWindowBusyOperation, () => Boolean) => Unit,
      physicalAdmission: Option[AutoCloseable] = None): Unit =
    val physical = new QueuedWorkAdmission(physicalAdmission)
    var transferred = false
    try
      startAdmitted(message, build, onCompleted, onResult, onFailure, physical)
      transferred = true
    finally if !transferred then physical.abandonQueued()

  private def startAdmitted(message: String, build: () => A, onCompleted: A => Unit,
      onResult: (A, MainWindowBusyOperation, () => Boolean) => Unit,
      onFailure: (Throwable, MainWindowBusyOperation, () => Boolean) => Unit,
      physical: QueuedWorkAdmission): Unit =
    requireEdt()
    val token = reservation match
      case Some(value) if value == revision && isOpen() && worker.isEmpty => value
      case _ =>
        physical.abandonQueued()
        return
    val operation = busy.begin(message)
    if !reservation.contains(token) || revision != token || !isOpen() then
      try busy.finish(operation)
      finally physical.abandonQueued()
      return
    val next = new SwingWorker[A, Unit]:
      def ownsWorker: Boolean = worker.exists(_ eq this)
      def mayPresent: Boolean = ownsWorker && revision == token && isOpen()
      override def doInBackground(): A =
        if !physical.begin() then throw CancellationException("Export scheduling was abandoned")
        try build()
        finally physical.complete()
      override def done(): Unit =
        try
          val outcome =
            try Right(get())
            catch
              case error: ExecutionException => Left(Option(error.getCause).getOrElse(error))
              case error: InterruptedException =>
                Thread.currentThread().interrupt()
                Left(error)
              case error: CancellationException => Left(error)
          outcome match
            case Right(result) =>
              onCompleted(result)
              if mayPresent then onResult(result, operation, () => mayPresent)
            case Left(error) =>
              logger.log(Level.WARNING, "DBPF export failed", error)
              if mayPresent then onFailure(error, operation, () => mayPresent)
        catch
          case NonFatal(error) => logger.log(Level.WARNING, "Export write completion failed", error)
        finally
          // Keep admission during callbacks/modal dialogs and captured busy cleanup.
          try
            physical.abandonQueued() // Canceled before execution; running physical work retains ownership.
            busy.finish(operation)
          finally if ownsWorker then worker = None
    worker = Some(next)
    try
      execute match
        case None => next.execute()
        case Some(schedule) => schedule(next)
    catch
      case NonFatal(error) =>
        try busy.finish(operation)
        finally if worker.exists(_ eq next) then worker = None
        throw error

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Export write lifecycle must run on the EDT")
