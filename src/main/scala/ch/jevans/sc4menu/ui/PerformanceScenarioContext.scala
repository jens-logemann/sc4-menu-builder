package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.DisplaySnapshotRequest
import ch.jevans.sc4menu.managed.{ManagedGeneratedMenuButtons, ManagedOutputPath, ManagedProjectLoad, ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{EntryDisplayResolveOptions, EntryDisplayResourceCache, LocatedSubmenuButton, MenuEditDraft, MenuExportGeneratedTargetKey, MenuExportPlan}
import ch.jevans.sc4menu.model.{TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginVanillaAnalysis}
import java.nio.file.Path

private[ui] final class PerformanceScenarioContext(
    val snapshot: MenuBuilderSnapshot,
    val recorder: PerformanceRecorder,
    val options: PerformanceScenarioOptions
) extends PerformanceTreeScenario.Shared with PerformanceExportPreviewScenario.Shared with PerformanceResourceEditPreviewScenario.Shared:
  private var coreCache: Option[CoreAnalysisCache] = None
  private var pluginCache: Option[PluginVanillaAnalysis] = None
  private var managedLoadCache: Option[ManagedProjectLoad] = None
  private var targetAnalysisCache: Map[PerformanceScenarioContext.TargetAnalysisCacheKey, TargetAnalysisResult] = Map.empty
  private lazy val generatedOutputRelativePathCache: Path =
    GeneratedMenuButtonUiSupport.outputRelativePath(snapshot.config.pluginsFolder, snapshot.config.outputFolder)
  private lazy val buttonLabelCache: Map[TgiKey, String] =
    snapshot.buttonTexts.resolvedButtons
      .flatMap(dat =>
        dat.composition.buttons.map(button =>
          button.entryTgi -> dat.textFor(button).name.getOrElse(button.displayId)
        )
      )
      .toMap

  def generatedLocatedButtons(managedLoad: ManagedProjectLoad): Vector[LocatedSubmenuButton] =
    GeneratedMenuButtonUiSupport.locatedButtons(ManagedGeneratedMenuButtons.fromProject(managedLoad.project), generatedOutputRelativePath())
  val entryRowsBaseCache = EntryRowsBaseCache()
  val entryDisplayResourceCache =
    EntryDisplayResourceCache.persistent(snapshot.pluginsScan.files ++ snapshot.coreGameScan.files ++ snapshot.localeScan.files)

  def managedProjectLoad(): ManagedProjectLoad =
    managedLoadCache.getOrElse {
      val loaded =
        recorder.time("managed project load") {
          ManagedProjectStore.loadOrCreate(snapshot.config.outputFolder)
        }
      managedLoadCache = Some(loaded)
      loaded
    }

  def coreAnalysis(): CoreAnalysisCache =
    coreCache.getOrElse {
      val core =
        recorder.time("core analysis cache build") {
          TargetAnalysisBuilder.buildCoreAnalysis(snapshot)
        }
      recorder.addSpans(core.phaseTimings)
      coreCache = Some(core)
      core
    }

  def pluginAnalysis(
      progress: String => Unit,
      displaySnapshotRequest: DisplaySnapshotRequest
  ): PluginVanillaAnalysis =
    pluginCache match
      case Some(plugin) if plugin.displaySnapshotCoverage.satisfies(displaySnapshotRequest) =>
        plugin
      case _ =>
        val plugin =
          recorder.time("plugin vanilla analysis from snapshot metadata") {
            TargetAnalysisBuilder.buildPluginAnalysis(snapshot, coreAnalysis(), displaySnapshotRequest, progress)
          }
        recorder.addSpans(plugin.phaseTimings)
        pluginCache = Some(plugin)
        plugin

  def scenarioDraft(managedLoad: ManagedProjectLoad): MenuEditDraft =
    options.draftMode match
      case DraftMode.Preview => previewDraft(managedLoad)
      case DraftMode.Live =>
        val session = ManagedProjectSession(() => snapshot.config.outputFolder)
        session.set(managedLoad)
        session.initialDraft(
          snapshot.assignmentIndex,
          Some(snapshot.topology),
          generatedLocatedButtons(managedLoad),
          Some(snapshot.menuExportBaseState)
        )

  def previewDraft(managedLoad: ManagedProjectLoad): MenuEditDraft =
    if managedLoad.diagnostics.isEmpty && managedLoad.project.changes.nonEmpty then
      recorder.time("managed project to draft") {
        val draft = managedLoad.project.toDraft(snapshot.assignmentIndex)
        if MenuExportPlan.fromDraft(draft).changedTargets.nonEmpty then draft
        else MenuEditDraft(snapshot.assignmentIndex)
      }
    else MenuEditDraft(snapshot.assignmentIndex)

  def managedOutputUiState(managedLoad: ManagedProjectLoad, draft: MenuEditDraft): ManagedOutputUiState =
    val outputFiles = ManagedOutputPath.resolveAll(managedLoad.project, snapshot.config.outputFolder)
    if outputFiles.isEmpty then ManagedOutputUiState.Empty
    else
      val session = ManagedProjectSession(() => snapshot.config.outputFolder)
      session.set(managedLoad)
      val managedOutputDraft =
        session.previewDraft(snapshot.assignmentIndex, draft, replaceCurrentSession = false)
      val plan =
        if (managedOutputDraft.base.asInstanceOf[AnyRef] eq snapshot.assignmentIndex.asInstanceOf[AnyRef]) then
          MenuExportPlan.fromDraft(managedOutputDraft, snapshot.menuExportBaseState)
        else MenuExportPlan.fromDraft(managedOutputDraft)
      ManagedOutputUiState(
        outputMatcher = Some(ManagedOutputPath.matcher(outputFiles, snapshot.config.pluginsFolder)),
        managedEntryKeys = MenuExportGeneratedTargetKey.forManagedOutputPlan(plan, Some(pluginAnalysis().floraCycleIndex))
      )

  def generatedOutputRelativePath(): Path = generatedOutputRelativePathCache
  def currentPluginAnalysis(): Option[PluginVanillaAnalysis] = pluginCache
  def pluginAnalysis(): PluginVanillaAnalysis = pluginAnalysis(_ => (), DisplaySnapshotRequest.None)
  def pluginAnalysis(displaySnapshotRequest: DisplaySnapshotRequest): PluginVanillaAnalysis =
    pluginAnalysis(_ => (), displaySnapshotRequest)

  def storeTargetAnalysis(key: PerformanceScenarioContext.TargetAnalysisCacheKey, result: TargetAnalysisResult): Unit =
    targetAnalysisCache += key -> result

  def cachedTargetAnalysis(key: PerformanceScenarioContext.TargetAnalysisCacheKey): Option[TargetAnalysisResult] =
    targetAnalysisCache.get(key)

  def hasTargetAnalysis(key: PerformanceScenarioContext.TargetAnalysisCacheKey): Boolean = targetAnalysisCache.contains(key)

  def firstFullAllEntryNameAnalysis: Option[TargetAnalysisResult] =
    targetAnalysisCache.values.find(result =>
      result.parentId.isEmpty && result.complete && result.scopeCoverage.isFull && result.entryDisplaysIncludeNames
    )

  def buttonLabels(): Map[TgiKey, String] =
    buttonLabelCache

  def parentLabel(parentId: String): String =
    TopLevelMenuIds.LabelByHex.get(parentId).getOrElse {
      snapshot.topology.buttons.find(_.id.contains(parentId)) match
        case Some(button) => buttonLabel(button)
        case None         => parentId
    }

  def buttonLabel(button: LocatedSubmenuButton): String =
    buttonLabels().getOrElse(button.definition.entryTgi, button.definition.displayId)

  def resolveParentId(parentId: String): Option[String] =
    if parentId == PerformanceScenarioOptions.FirstSubmenuParent then snapshot.topology.buttons.flatMap(_.id).headOption
    else Some(parentId)

  def displayStatsSince(before: ch.jevans.sc4menu.menu.EntryDisplayResourceCacheStats): Vector[(String, Any)] =
    (entryDisplayResourceCache.stats - before).details

  def baseRowCacheInput(input: EntryTableRowsBuilder.Input): EntryRowsBaseCache.Input =
    EntryRowsBaseCache.Input(
      snapshotValue = input.value,
      scope = input.scope,
      draft = input.draft,
      targetAnalysis = input.targetAnalysis,
      resourceEdits = input.resourceEdits,
      managedOutputState = input.managedOutputState,
      draftDisplayRows = input.draftDisplayRows,
      showRelatedFloraEntries = input.showRelatedFloraEntries
    )

private[ui] object PerformanceScenarioContext:
  final case class TargetAnalysisCacheKey(
      parentId: Option[String],
      draft: MenuEditDraft,
      displayOptions: EntryDisplayResolveOptions
  )
