package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex, TgiIndexSource, TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.dbpf.{DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuTreeEntryCounts,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchTargetReference,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuEntryIndex,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.{CoreAnalysisCache, TargetAnalysisBuilder}
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis.CoreSnapshotMetadata

import java.nio.file.Path
import scala.collection.mutable
import scala.concurrent.duration.Duration

class TreeEntrySummaryBuilderSuite extends munit.FunSuite:
  test("combined active vanilla entries preserve sibling implicit parents for export baselines") {
    val target = TgiKey(TgiKey.ExemplarType, 0xC8DBCCBA, 0x6E17EF67)
    val path = Path.of("/tmp/rtk3-water-reclamation.dat")
    val lookup = RecordingTgiLookup(Map(target -> occurrence(target, path, 0)))
    val core = CoreAnalysisCache(
      index = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      tgiIndex = TgiIndex.Empty,
      coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty
    )
    val plugin = PluginVanillaAnalysis(
      pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.Empty),
      tgiIndex = lookup,
      vanillaEntries = VanillaMenuEntryIndex(
        entries = Vector(
          vanillaEntry("Garbage", target, path, 0),
          vanillaEntry("Water", target, path, 0)
        ),
        overwrittenEntries = Vector.empty,
        blockedEntries = Vector.empty,
        diagnostics = Vector.empty
      ),
      lotBindingIndex = CatalogLotBindingIndex.Empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )

    val combined = TargetAnalysisBuilder.combinedActiveVanillaEntries(core, plugin)

    assertEquals(combined.entries.map(_.parentId).toSet, Set("Garbage", "Water"))
    assertEquals(combined.overwrittenEntries, Vector.empty)
    assertEquals(combined.blockedEntries, Vector.empty)
  }

  test("tree summary batches TGI prefetch before broad reclassification and installed-target checks") {
    val coreTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000001)
    val pluginTarget = TgiKey(TgiKey.ExemplarType, 0x22222222, 0x00000002)
    val draftTarget = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x00000003)
    val corePath = Path.of("/tmp/core.dat")
    val pluginPath = Path.of("/tmp/plugin.dat")
    val draftPath = Path.of("/tmp/draft.dat")
    val lookup =
      RecordingTgiLookup(
        Map(
          coreTarget -> occurrence(coreTarget, corePath, 0),
          pluginTarget -> occurrence(pluginTarget, pluginPath, 1),
          draftTarget -> occurrence(draftTarget, draftPath, 2)
        )
      )
    val core = CoreAnalysisCache(
      index = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      tgiIndex = TgiIndex.Empty,
      coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex(Vector(vanillaEntry("core", coreTarget, corePath, 0)), Vector.empty, Vector.empty, Vector.empty),
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty
    )
    val plugin = PluginVanillaAnalysis(
      pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.Empty),
      tgiIndex = lookup,
      vanillaEntries = VanillaMenuEntryIndex(Vector(vanillaEntry("plugin", pluginTarget, pluginPath, 1)), Vector.empty, Vector.empty, Vector.empty),
      lotBindingIndex = CatalogLotBindingIndex.Empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          Vector(
            MenuEntryAssignment(
              parentId = "draft",
              itemKind = PatchedItemKind.Flora,
              buttonClass = None,
              target = PatchTargetReference(draftTarget.gid, draftTarget.iid),
              patchTgi = TgiKey(TgiKey.CohortType, 0, 0x9000),
              patchFile = Path.of("patch.dat"),
              sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
            )
          ),
          Vector.empty
        )
      )

    val built = TargetAnalysisBuilder.buildTreeEntrySummaryWithTimings(null, draft, core, plugin)

    assertEquals(lookup.prefetches.toVector, Vector(Set(coreTarget, pluginTarget, draftTarget)))
    assertEquals(lookup.queriesBeforePrefetch.toVector, Vector.empty)
    assert(built.phaseTimings.exists(_.label == "tree summary: TGI prefetch"))
    assertEquals(built.summary.countsFor("core").installedEntries, 1)
    assertEquals(built.summary.countsFor("plugin").installedEntries, 1)
    assertEquals(built.summary.countsFor("draft").installedEntries, 1)
    assert(built.sourceComplete)
    val failure = ch.jevans.sc4menu.scan.ScanDiagnostic(None, ch.jevans.sc4menu.scan.DiagnosticSeverity.Warning,
      "unreadable core exemplar", ch.jevans.sc4menu.scan.DiagnosticCode.DbpfDecodeFailed)
    val partial = TargetAnalysisBuilder.buildTreeEntrySummaryWithTimings(null, draft,
      core.copy(coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector(failure))), plugin)
    assertEquals(partial.summary, built.summary)
    assert(!partial.sourceComplete)

  }

  test("tree summary counts pending move source placeholders and targets") {
    val target = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x00000003)
    val sourcePath = Path.of("/tmp/source.dat")
    val lookup =
      RecordingTgiLookup(
        Map(target -> occurrence(target, sourcePath, 0))
      )
    val core = CoreAnalysisCache(
      index = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      tgiIndex = TgiIndex.Empty,
      coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty
    )
    val plugin = PluginVanillaAnalysis(
      pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.Empty),
      tgiIndex = lookup,
      vanillaEntries = VanillaMenuEntryIndex.Empty,
      lotBindingIndex = CatalogLotBindingIndex.Empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(target.gid, target.iid))
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          Vector(
            MenuEntryAssignment(
              parentId = "source",
              itemKind = PatchedItemKind.Building,
              buttonClass = None,
              target = PatchTargetReference(target.gid, target.iid),
              patchTgi = TgiKey(TgiKey.CohortType, 0, 0x9000),
              patchFile = Path.of("patch.dat"),
              sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
            )
          ),
          Vector.empty
        )
      ).move("source", "target", entry)

    val built = TargetAnalysisBuilder.buildTreeEntrySummaryWithTimings(null, draft, core, plugin)

    assertEquals(built.summary.countsFor("source").totalEntries, 1)
    assertEquals(built.summary.countsFor("source").installedEntries, 1)
    assertEquals(built.summary.countsFor("target").totalEntries, 1)
    assertEquals(built.summary.countsFor("target").installedEntries, 1)
  }

  test("tree summary does not keep menus visible for blocked patch targets only") {
    val target = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x00000003)
    val sourcePath = Path.of("/tmp/blocked-source.dat")
    val lookup =
      RecordingTgiLookup(
        Map(target -> occurrence(target, sourcePath, 0))
      )
    val core = CoreAnalysisCache(
      index = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      tgiIndex = TgiIndex.Empty,
      coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty
    )
    val plugin = PluginVanillaAnalysis(
      pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.Empty),
      tgiIndex = lookup,
      vanillaEntries = VanillaMenuEntryIndex.Empty,
      lotBindingIndex = CatalogLotBindingIndex(
        buildingIidsByLotResourceKey = Map(0x01000005 -> Set(0x99999999)),
        lotSizesByLotResourceKey = Map.empty
      ),
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      displaySnapshotsByTgi = Map(
        target -> ExemplarPropertySnapshot(
          entryTgi = target,
          isCohort = false,
          parent = TgiKey.DbdfDirectory,
          properties = Map(Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x01000005"))
        )
      )
    )
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          Vector(
            MenuEntryAssignment(
              parentId = "blocked-source",
              itemKind = PatchedItemKind.Building,
              buttonClass = None,
              target = PatchTargetReference(target.gid, target.iid),
              patchTgi = TgiKey(TgiKey.CohortType, 0, 0x9000),
              patchFile = Path.of("patch.dat"),
              sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
            )
          ),
          Vector.empty
        )
      )

    val built = TargetAnalysisBuilder.buildTreeEntrySummaryWithTimings(null, draft, core, plugin)

    assertEquals(built.summary.countsFor("blocked-source"), MenuTreeEntryCounts.Empty)
  }

  test("tree summary treats building patch targets without Lot Resource Key as blocked") {
    val target = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x298f0000)
    val sourcePath = Path.of("/tmp/cam-blocker.dat")
    val lookup =
      RecordingTgiLookup(
        Map(target -> occurrence(target, sourcePath, 0))
      )
    val core = CoreAnalysisCache(
      index = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      tgiIndex = TgiIndex.Empty,
      coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty
    )
    val plugin = PluginVanillaAnalysis(
      pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.Empty),
      tgiIndex = lookup,
      vanillaEntries = VanillaMenuEntryIndex.Empty,
      lotBindingIndex = CatalogLotBindingIndex.Empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      displaySnapshotsByTgi = Map(
        target -> ExemplarPropertySnapshot(
          entryTgi = target,
          isCohort = false,
          parent = TgiKey.DbdfDirectory,
          properties = Map(Sc4SubmenuProperties.UserVisible -> DbpfPropertyValue.Single("false"))
        )
      )
    )
    val draft =
      MenuEditDraft(
        MenuAssignmentIndex(
          Vector(
            MenuEntryAssignment(
              parentId = "sports-grounds",
              itemKind = PatchedItemKind.Building,
              buttonClass = None,
              target = PatchTargetReference(target.gid, target.iid),
              patchTgi = TgiKey(TgiKey.CohortType, 0, 0x9000),
              patchFile = Path.of("patch.dat"),
              sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
            )
          ),
          Vector.empty
        )
      )

    val built = TargetAnalysisBuilder.buildTreeEntrySummaryWithTimings(null, draft, core, plugin)

    assertEquals(built.summary.countsFor("sports-grounds"), MenuTreeEntryCounts.Empty)
  }

  private def vanillaEntry(parentId: String, target: TgiKey, sourcePath: Path, entryOrdinal: Int): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = parentId,
      itemKind = PatchedItemKind.Flora,
      placement = VanillaMenuPlacement(parentId, parentId, VanillaMenuPlacementSource.ItemSubmenu, parentId),
      targetTgi = target,
      sourcePath = sourcePath,
      sourceFile = sourcePath.getFileName,
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenu,
      displayProperties = Map.empty,
      entryOrdinal = entryOrdinal
    )

  private def occurrence(tgi: TgiKey, path: Path, ordinal: Int): TgiOccurrence =
    TgiOccurrence(
      tgi = tgi,
      kind = ResourceKind.Exemplar,
      file = PluginFile(path, path.getFileName, PluginFileKind.Dat, PluginFileState.Enabled, 0L, 0L),
      packageOrdinal = ordinal,
      entryOrdinal = ordinal
    )

  private final class RecordingTgiLookup(values: Map[TgiKey, TgiOccurrence]) extends TgiLookup:
    private val prefetched = mutable.LinkedHashSet.empty[TgiKey]
    val prefetches = mutable.ArrayBuffer.empty[Set[TgiKey]]
    val queriesBeforePrefetch = mutable.ArrayBuffer.empty[TgiKey]

    override def prefetch(tgis: Set[TgiKey]): Unit =
      prefetches += tgis
      prefetched ++= tgis

    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      if !prefetched.contains(tgi) then queriesBeforePrefetch += tgi
      values.get(tgi).toVector

  private object RecordingTgiLookup:
    def apply(values: Map[TgiKey, TgiOccurrence]): RecordingTgiLookup =
      new RecordingTgiLookup(values)
end TreeEntrySummaryBuilderSuite
