package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuExportPlan
import java.util.concurrent.atomic.AtomicReference

private[ui] object MainWindowRefreshController:
  trait Host[A]:
    def snapshot: Option[A]
    def updateDraftTitle(): Unit
    def clearTreeIcons(): Unit
    def refreshEntries(request: MainWindowRefreshRequest): Unit
    def refreshTree(request: MainWindowRefreshRequest): Unit
    def updateAnalysisControls(value: A): Unit
    def refreshEntryDetails(): Unit
    def refreshSelectedTreeDetails(): Unit
    def refreshExport(scope: ExportPreviewRefreshScope): Option[MenuExportPlan]
    def finishWithoutSnapshot(message: String): Unit
  trait StageRunner:
    def runStages(stages: Vector[MainWindowBusyStage], doneMessage: String,
        failurePrefix: String, onSuccess: () => Unit): Unit

/** Compose affected UI/Export stages without changing their worker, cache or analysis owners. */
private[ui] final class MainWindowRefreshController[A](host: MainWindowRefreshController.Host[A],
    runner: MainWindowRefreshController.StageRunner):
  def refreshCurrent(request: MainWindowRefreshRequest): Unit = host.snapshot match
    case Some(value) => refresh(value, request)
    case None =>
      host.updateDraftTitle()
      host.finishWithoutSnapshot(request.doneMessage)

  def refresh(value: A, request: MainWindowRefreshRequest,
      onPublishedExportPlan: Option[MenuExportPlan => Unit] = None): Unit =
    require(onPublishedExportPlan.isEmpty || request.refreshExportPreview, "Export plan continuation requires an Export refresh")
    host.updateDraftTitle()
    if request.invalidateTreeIcons then host.clearTreeIcons()
    val publishedExportPlan = AtomicReference[Option[MenuExportPlan]](None)
    val stages = Vector(
      Option.when(request.hasUiStage) {
        MainWindowBusyStage.edt(request.uiMessage) {
          if request.refreshEntries then host.refreshEntries(request)
          else if request.refreshTree then host.refreshTree(request)
          if request.updateAnalyzeTargets then host.updateAnalysisControls(value)
          if request.refreshEntryDetails then host.refreshEntryDetails()
          if request.refreshSelectedTreeDetails then host.refreshSelectedTreeDetails()
        }
      },
      Option.when(request.refreshExportPreview) {
        val scope = if onPublishedExportPlan.nonEmpty then ExportPreviewRefreshScope.PreviewOnly else request.exportRefreshScope
        MainWindowBusyStage.background(scope.stageMessage) {
          val plan =
            if onPublishedExportPlan.nonEmpty then Some(ExportWriteFailureRepair.requirePublishedPlan()(() => host.refreshExport(scope)))
            else host.refreshExport(scope)
          publishedExportPlan.set(plan)
        }
      }).flatten
    runner.runStages(stages, request.doneMessage, request.failurePrefix, () =>
      onPublishedExportPlan.foreach { callback =>
        val plan = publishedExportPlan.get().getOrElse(
          throw IllegalStateException("Export refresh completed without publishing its plan"))
        callback(plan)
      })
