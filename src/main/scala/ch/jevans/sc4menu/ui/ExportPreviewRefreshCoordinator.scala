package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedProjectHealth
import ch.jevans.sc4menu.menu.MenuExportPlan
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.{Files, Path}
import java.util.logging.Logger
import javax.swing.SwingUtilities
import scala.util.control.NonFatal

final case class ExportPreviewHealthRefreshState(
    outputEvaluated: Boolean,
    managedProjectPresent: Boolean,
    exportTabSelected: Boolean,
    expectedOutputFiles: Vector[Path]
)

/** Window-specific rendering and captured session data. Every method is called on the EDT. */
trait ExportPreviewRefreshHost:
  def currentSnapshot: Option[MenuBuilderSnapshot]
  def capture(value: MenuBuilderSnapshot, generation: Long, scope: ExportPreviewRefreshScope): ExportPreviewRefreshInput
  def publish(input: ExportPreviewRefreshInput, result: ExportPreviewRefreshResult): Unit
  def clear(): Unit
  def healthRefreshState: ExportPreviewHealthRefreshState
  /** A synchronous failure must mean the stage was not admitted. */
  def schedule(stage: MainWindowBusyStage, doneMessage: String): Unit
  def showIdleStatus(message: String): Unit

/** Owns refresh lifecycle; broad computation is delegated to the existing planner. */
final class ExportPreviewRefreshCoordinator(
    host: ExportPreviewRefreshHost,
    compute: ExportPreviewRefreshInput => ExportPreviewRefreshResult,
    logger: Logger
):
  private val gate = ExportPreviewRefreshGate()
  private var refreshDeferred = false
  private var outputHealthQueued = false
  private var outputHealthRetryRequested = false

  def capture(scope: ExportPreviewRefreshScope): Option[ExportPreviewRefreshInput] =
    SwingDispatch.onEdtAndWait {
      host.currentSnapshot.map(value => host.capture(value, gate.next(), scope))
    }

  def build(input: ExportPreviewRefreshInput): ExportPreviewRefreshResult = compute(input)

  def isCurrent(input: ExportPreviewRefreshInput): Boolean =
    SwingDispatch.onEdtAndWait(isCurrentOnEdt(input))

  def publish(input: ExportPreviewRefreshInput, result: ExportPreviewRefreshResult): Boolean =
    SwingDispatch.onEdtAndWait {
      if !isCurrentOnEdt(input) then false
      else if result.outputHealthDeferred then
        logger.info(
          s"Deferred Export output Health publication until an alias source lookup is available; " +
            s"generatedAliases=${input.generatedAliases.size}"
        )
        false
      else
        host.publish(input, result)
        if input.scope == ExportPreviewRefreshScope.PreviewOnly then queueOutputHealthIfNeededOnEdt()
        true
    }

  /** Deep Health continuation shares the preview publication boundary. */
  def publishHealth(input: ExportPreviewRefreshInput, result: ExportPreviewRefreshResult)(
      show: ManagedProjectHealth => Unit,
      isRequestCurrent: () => Boolean = () => true
  ): Unit =
    SwingDispatch.onEdtAndWait {
      if isRequestCurrent() && publish(input, result) && isCurrentOnEdt(input) && isRequestCurrent() then show(result.health)
    }

  /** Compatibility path for reset/hidden repair callers; computation runs on the calling thread. */
  def refreshInline(scope: ExportPreviewRefreshScope = ExportPreviewRefreshScope.DeepHealth): Unit =
    captureOrClear(scope) match
      case Some(input) => publish(input, build(input))
      case None => ()

  /** Returns a plan only after accepted EDT publication, as required by Write and repair continuations. */
  def refreshInBackground(scope: ExportPreviewRefreshScope = ExportPreviewRefreshScope.DeepHealth): Option[MenuExportPlan] =
    require(!SwingUtilities.isEventDispatchThread, "Background export refresh must run off the EDT")
    captureOrClear(scope) match
      case Some(input) =>
        val result = build(input)
        Option.when(publish(input, result))(result.plan)
      case None => None

  private def captureOrClear(scope: ExportPreviewRefreshScope): Option[ExportPreviewRefreshInput] =
    SwingDispatch.onEdtAndWait {
      val input = capture(scope)
      if input.isEmpty then clear()
      input
    }

  def clear(): Unit =
    SwingDispatch.onEdtAndWait {
      gate.invalidate()
      outputHealthRetryRequested = false
      host.clear()
    }

  def afterSnapshotLoad(value: MenuBuilderSnapshot, doneMessage: String): Unit =
    SwingDispatch.onEdtAndWait {
      if host.currentSnapshot.exists(sameSnapshot(_, value)) then
        if host.healthRefreshState.exportTabSelected then
          refreshDeferred = false
          schedulePreview(doneMessage)
        else
          refreshDeferred = true
          host.showIdleStatus(doneMessage)
    }

  def refreshDeferredIfSelected(): Unit =
    SwingDispatch.onEdtAndWait {
      if refreshDeferred && host.healthRefreshState.exportTabSelected then
        refreshDeferred = false
        schedulePreview(I18n.text("export.status.previewUpdated"))
    }

  def afterAliasLookup(): Unit =
    SwingDispatch.onEdtAndWait {
      if outputHealthQueued then outputHealthRetryRequested = true
      else queueOutputHealthIfNeededOnEdt()
    }

  def queueOutputHealthIfNeeded(): Unit = SwingDispatch.onEdtAndWait(queueOutputHealthIfNeededOnEdt())

  private def isCurrentOnEdt(input: ExportPreviewRefreshInput): Boolean =
    gate.isCurrent(input.generation) && host.currentSnapshot.exists(sameSnapshot(_, input.value))

  private def sameSnapshot(left: MenuBuilderSnapshot, right: MenuBuilderSnapshot): Boolean =
    left.asInstanceOf[AnyRef] eq right.asInstanceOf[AnyRef]

  private def schedulePreview(doneMessage: String): Unit =
    host.schedule(
      MainWindowBusyStage.background(I18n.text("export.status.updatingPreview")) {
        refreshInBackground(ExportPreviewRefreshScope.PreviewOnly)
      },
      doneMessage
    )

  private def queueOutputHealthIfNeededOnEdt(): Unit =
    if outputHealthQueued then return
    val state = host.healthRefreshState
    if state.outputEvaluated || !state.managedProjectPresent || !state.exportTabSelected then return
    if !state.expectedOutputFiles.exists(Files.exists(_)) then return
    logger.info(
      s"Queueing Export preview output Health refresh; expectedOutputFiles=${state.expectedOutputFiles.size}; " +
        s"existingOutputFiles=${state.expectedOutputFiles.count(Files.exists(_))}"
    )
    outputHealthQueued = true
    try
      host.schedule(
        MainWindowBusyStage.background(I18n.text("health.status.checking")) {
          try
            if SwingDispatch.onEdtAndWait(host.healthRefreshState.exportTabSelected) then
              refreshInBackground(ExportPreviewRefreshScope.OutputHealth)
          finally
            SwingDispatch.onEdtAndWait {
              outputHealthQueued = false
              if outputHealthRetryRequested then
                outputHealthRetryRequested = false
                queueOutputHealthIfNeededOnEdt()
            }
        },
        I18n.text("health.status.checked")
      )
    catch
      case NonFatal(error) =>
        // Synchronous rejection means the stage was not admitted, so its finally cannot release ownership.
        outputHealthQueued = false
        outputHealthRetryRequested = false
        throw error
