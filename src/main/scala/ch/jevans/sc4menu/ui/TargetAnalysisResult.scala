package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.DbpfReadCompleteness
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.{
  EntryDisplayResolution,
  FloraCycleIndex,
  MenuTreeEntrySummary,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchTargetResolution,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.PerformanceSpan
import ch.jevans.sc4menu.scan.ScanDiagnostic
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis.CoreSnapshotMetadata

import scala.concurrent.duration.Duration

enum TargetAnalysisScopeCoverage:
  case Full
  case CandidateTargets(targets: Set[TgiKey])

  def isFull: Boolean =
    this == TargetAnalysisScopeCoverage.Full

  def targetCount: Option[Int] =
    this match
      case TargetAnalysisScopeCoverage.Full                      => None
      case TargetAnalysisScopeCoverage.CandidateTargets(targets) => Some(targets.size)

final case class TargetAnalysisResult(
    parentId: Option[String],
    resolution: PatchTargetResolution,
    entryDisplays: EntryDisplayResolution,
    vanillaEntries: VanillaMenuEntryIndex,
    suppressedVanillaEntries: VanillaMenuEntryIndex,
    floraCycleIndex: FloraCycleIndex,
    nativeBuildingOrdering: NativeBuildingOrdering,
    nativeFloraOrdering: NativeFloraOrdering,
    diagnostics: Vector[ScanDiagnostic],
    elapsed: Duration,
    message: String,
    complete: Boolean,
    entryDisplaysIncludeNames: Boolean = true,
    entryDisplaysIncludeIcons: Boolean = true,
    entryDisplaysIncludeDescriptions: Boolean = true,
    scopeCoverage: TargetAnalysisScopeCoverage = TargetAnalysisScopeCoverage.Full,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty
):
  def sourceComplete: Boolean = DbpfReadCompleteness.isComplete(diagnostics)
  def canPersistFullEntryRows: Boolean =
    parentId.isEmpty && complete && sourceComplete && scopeCoverage.isFull && entryDisplaysIncludeNames

final case class CoreAnalysisCache(
    index: DbpfPackageIndexResult,
    tgiIndex: TgiIndex,
    coreSnapshots: CoreSnapshotMetadata,
    vanillaEntries: VanillaMenuEntryIndex,
    nativeBuildingOrdering: NativeBuildingOrdering,
    nativeFloraOrdering: NativeFloraOrdering,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty
)

final case class TreeEntrySummaryBuild(
    summary: MenuTreeEntrySummary,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty,
    sourceComplete: Boolean = true
)
