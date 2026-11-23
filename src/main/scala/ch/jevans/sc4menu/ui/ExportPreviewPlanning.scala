package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{
  ManagedDisplayResourceEdit,
  ManagedGeneratedEntryAlias,
  ManagedGeneratedMenuButton,
  ManagedOutputPlanProjection,
  ManagedProjectHealth,
  ManagedProjectLoad
}
import ch.jevans.sc4menu.menu.{
  EntryDisplayKey,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuButtonExportPlan,
  MenuButtonExportTargetPlan,
  MenuEditDraft,
  MenuEntryRef,
  MenuExportPlan,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.PerformanceSpan
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import ch.jevans.sc4menu.dbpf.TgiLookup

import java.nio.file.Path

final case class ExportPreviewPluginHealth(tgiIndex: TgiLookup, floraCycleIndex: FloraCycleIndex)

final case class GeneratedAliasHealthContext(
    lookup: GeneratedAliasHealthLookup,
    floraCycleIndex: Option[FloraCycleIndex]
)
final case class ExportPreviewRefreshInput(
    generation: Long,
    value: MenuBuilderSnapshot,
    previewDraft: MenuEditDraft,
    managedLoad: Option[ManagedProjectLoad],
    outputFolder: Path,
    pluginsFolder: Path,
    generatedButtonRelativePath: Path,
    floraCycleIndex: Option[FloraCycleIndex],
    resourceEdits: Vector[ManagedDisplayResourceEdit],
    generatedButtons: Vector[ManagedGeneratedMenuButton],
    generatedAliases: Vector[ManagedGeneratedEntryAlias],
    draftEntryLabels: Map[MenuEntryRef, String],
    generatedAliasLabels: Map[MenuEntryRef, String],
    resolvedExportLabels: Map[MenuEntryRef, String],
    targetAnalysisLabels: Map[EntryDisplayKey, String],
    managedChangeCount: Int,
    scope: ExportPreviewRefreshScope,
    healthIntent: Option[ProjectHealthIntent] = None
)
final case class ExportPreviewRefreshResult(
    plan: MenuExportPlan,
    buttonPlan: MenuButtonExportPlan,
    managedOutputProjection: Option[ManagedOutputPlanProjection],
    preview: ExportPreviewModel,
    intentResolver: ExportPreviewIntentResolver,
    unmanagedBase: Option[MenuAssignmentIndex],
    resourceEdits: Vector[ManagedDisplayResourceEdit],
    generatedButtons: Vector[ManagedGeneratedMenuButton],
    managedChangeCount: Int,
    health: ManagedProjectHealth,
    outputHealthDeferred: Boolean,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty
)

/** Cache and resource capabilities; implementations retain their existing ownership and laziness. */
trait ExportPreviewPlanningSources:
  def entryPlan(input: ExportPreviewRefreshInput, phaseSink: PerformanceSpan => Unit): MenuExportPlan
  def buttonPlan(input: ExportPreviewRefreshInput): MenuButtonExportPlan
  def implicitEntries(value: MenuBuilderSnapshot): Option[VanillaMenuEntryIndex]
  def implicitFloraCycleIndex(value: MenuBuilderSnapshot): Option[FloraCycleIndex]
  def unmanagedBase(input: ExportPreviewRefreshInput): Option[MenuAssignmentIndex]
  def pluginAnalysis(value: MenuBuilderSnapshot): ExportPreviewPluginHealth
  def aliasHealthContext(value: MenuBuilderSnapshot, sourceTgis: Set[TgiKey]): GeneratedAliasHealthContext
  def parentLabels(input: ExportPreviewRefreshInput): String => String
  def buttonLabel(input: ExportPreviewRefreshInput, target: MenuButtonExportTargetPlan): String
