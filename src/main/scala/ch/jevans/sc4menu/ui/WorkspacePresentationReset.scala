package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import javax.swing.SwingUtilities

private[ui] object WorkspacePresentationReset:
  final case class AnalysisInputs(summary: Boolean, core: Boolean, resources: Boolean, startup: Boolean)
  trait Host:
    def prepareSelection(config: AppConfig): SnapshotLoadTreeSelection
    def invalidateSource(): Unit
    def cancelAutosave(): Unit
    def clearAnalysisInputs(inputs: AnalysisInputs): Unit
    def invalidateRowsAndBatch(rows: Boolean): Unit
    def clearEditing(full: Boolean): Unit
    def clearGlobalIcons(): Unit
    def refreshChrome(): Unit
    def renderProvisional(selectFirst: Boolean): Unit
  trait View:
    def beginReload(): MainWindowBusyOperation
    def clearInspection(): Unit
    def clearPatchRows(): Unit
    def clearTargetReferences(): Unit

/** Owns reset phase order and the intentionally different full, generated and locale retention policies. */
private[ui] final class WorkspacePresentationReset(workers: SnapshotWorkerReset, analysis: TargetAnalysisSession,
    icons: TreeIconPresentation, host: WorkspacePresentationReset.Host, view: WorkspacePresentationReset.View):
  import WorkspacePresentationReset.*

  def full(config: AppConfig): MainWindowBusyOperation =
    requireEdt()
    val selection = host.prepareSelection(config)
    host.invalidateSource()
    host.cancelAutosave()
    workers.reset(SnapshotWorkerResetProfile.FullReload)
    host.clearAnalysisInputs(AnalysisInputs(summary = true, core = true, resources = true, startup = false))
    val busy = view.beginReload()
    view.clearInspection()
    host.clearGlobalIcons()
    view.clearPatchRows()
    analysis.reset()
    host.invalidateRowsAndBatch(rows = false)
    host.clearEditing(full = true)
    icons.clear()
    view.clearTargetReferences()
    host.refreshChrome()
    host.renderProvisional(selection.shouldSelectFirstProvisionalRow)
    busy

  def generatedDelta(): Unit =
    requireEdt()
    val fallbacks = analysis.cache.withoutAnalysesPreservingDisplayFallbacks
    workers.reset(SnapshotWorkerResetProfile.GeneratedOutputDelta)
    host.clearAnalysisInputs(AnalysisInputs(summary = true, core = false, resources = false, startup = true))
    analysis.reset(fallbacks)
    host.invalidateRowsAndBatch(rows = true)
    host.clearEditing(full = false)
    host.clearGlobalIcons()
    icons.clear()
    view.clearTargetReferences()

  def locale(): Unit =
    requireEdt()
    workers.reset(SnapshotWorkerResetProfile.LocaleResources)
    host.clearAnalysisInputs(AnalysisInputs(summary = false, core = true, resources = false, startup = false))
    analysis.reset()
    host.invalidateRowsAndBatch(rows = true)
    host.clearEditing(full = false)
    host.clearGlobalIcons()
    view.clearTargetReferences()

  private def requireEdt(): Unit = require(SwingUtilities.isEventDispatchThread, "Workspace presentation reset belongs to EDT")
