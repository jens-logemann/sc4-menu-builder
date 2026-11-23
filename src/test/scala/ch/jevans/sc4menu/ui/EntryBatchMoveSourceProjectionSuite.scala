package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex, TgiIndexSource, TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchTargetReference,
  PatchedItemKind,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.{
  EntryBatchMoveScope,
  EntryBatchMoveSourceProjection,
  EntryBatchMoveSourceProjectionCache,
  EntryBatchMoveSupport,
  MenuEntryUiKeys
}
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis

import java.nio.file.Path
import scala.concurrent.duration.Duration

class EntryBatchMoveSourceProjectionSuite extends munit.FunSuite:
  test("projection keeps same-folder batch candidates available after a draft move") {
    val sourceParent = "0xCA1B1C83"
    val targetParent = "0x24C43253"
    val folder = Path.of("plugins", "b62.sears-grand.pond.4.1.sc4pac", "KEEP ONE ... Diggis Version")
    val parking = entry(0xA66D2090)
    val pond = entry(0xA66D2091)
    val main = entry(0xA66D2092)
    val base = MenuAssignmentIndex(
      assignments = Vector(
        assignment(sourceParent, parking, 1),
        assignment(sourceParent, pond, 2),
        assignment(sourceParent, main, 3)
      ),
      invalidAssignments = Vector.empty
    )
    val draft = MenuEditDraft(base).move(sourceParent, targetParent, parking)
    val candidates = EntryBatchMoveSourceProjection.build(draft, pluginAnalysis(folder), None)
    val anchor = candidates.find(candidate => candidate.parentId == targetParent && candidate.entry == parking).getOrElse(fail("missing moved anchor"))

    val matches =
      EntryBatchMoveSupport.candidateGroups(anchor, candidates, targetParent)
        .find(_.scope == EntryBatchMoveScope.SameFolder)
        .map(_.candidates)
        .getOrElse(Vector.empty)

    assertEquals(matches.map(_.entry), Vector(pond, main))
    assert(matches.forall(_.toTransferEntry.row.nonEmpty))
  }

  test("projection batch-prefetches target TGIs before lookup") {
    val sourceParent = "0xCA1B1C83"
    val targetParent = "0x24C43253"
    val folder = Path.of("plugins", "b62.sears-grand.pond.4.1.sc4pac", "KEEP ONE ... Diggis Version")
    val parking = entry(0xA66D2090)
    val pond = entry(0xA66D2091)
    val main = entry(0xA66D2092)
    val draft = MenuEditDraft(
      MenuAssignmentIndex(
        assignments = Vector(
          assignment(sourceParent, parking, 1),
          assignment(sourceParent, pond, 2),
          assignment(sourceParent, main, 3)
        ),
        invalidAssignments = Vector.empty
      )
    ).move(sourceParent, targetParent, parking)
    val lookup = new RecordingTgiLookup(occurrences(folder))
    val candidates = EntryBatchMoveSourceProjection.build(draft, pluginAnalysis(folder, lookup), None)

    assertEquals(candidates.size, 3)
    assertEquals(lookup.prefetches.size, 1)
    assert(lookup.prefetches.head.contains(parking.target.exemplarTgi))
    assert(lookup.prefetches.head.contains(pond.target.exemplarTgi))
    assert(lookup.prefetches.head.contains(main.target.exemplarTgi))
    assert(lookup.events.headOption.contains("prefetch"))
    assert(lookup.events.drop(1).forall(_ == "effective"))
  }

  test("projection cache avoids repeated same-source popup work") {
    val sourceParent = "0xCA1B1C83"
    val targetParent = "0x24C43253"
    val folder = Path.of("plugins", "b62.sears-grand.pond.4.1.sc4pac", "KEEP ONE ... Diggis Version")
    val parking = entry(0xA66D2090)
    val pond = entry(0xA66D2091)
    val main = entry(0xA66D2092)
    val draft = MenuEditDraft(
      MenuAssignmentIndex(
        assignments = Vector(
          assignment(sourceParent, parking, 1),
          assignment(sourceParent, pond, 2),
          assignment(sourceParent, main, 3)
        ),
        invalidAssignments = Vector.empty
      )
    ).move(sourceParent, targetParent, parking)
    val lookup = new RecordingTgiLookup(occurrences(folder))
    val plugin = pluginAnalysis(folder, lookup)
    val cache = EntryBatchMoveSourceProjectionCache()
    val input = EntryBatchMoveSourceProjectionCache.Input(draft, plugin, None)

    assertEquals(cache.cached(input), None)
    val first = cache.projections(input)
    assertEquals(cache.cached(input), Some(first))
    val prefetchCount = lookup.prefetches.size
    val effectiveCount = lookup.effectiveCalls
    val second = cache.projections(input)

    assertEquals(second, first)
    assertEquals(lookup.prefetches.size, prefetchCount)
    assertEquals(lookup.effectiveCalls, effectiveCount)
  }

  private def entry(instanceId: Int) =
    MenuEntryUiKeys.entryRef(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 0xD3A3E650, instanceId), Some(8))

  private def assignment(parentId: String, entry: ch.jevans.sc4menu.menu.MenuEntryRef, ordinal: Int): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = PatchTargetReference(entry.target.groupId, entry.target.instanceId),
      patchTgi = TgiKey(TgiKey.CohortType, 0, ordinal),
      patchFile = Path.of("899-submenus", "patches", "source.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )

  private def pluginAnalysis(folder: Path): PluginVanillaAnalysis =
    val index = TgiIndex(occurrences(folder).groupBy(_.tgi))
    pluginAnalysis(folder, index)

  private def pluginAnalysis(folder: Path, lookup: TgiLookup): PluginVanillaAnalysis =
    val occurrences = this.occurrences(folder)
    PluginVanillaAnalysis(
      pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex(occurrences.groupBy(_.tgi))),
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

  private def occurrences(folder: Path): Vector[TgiOccurrence] =
    Vector(
      occurrence(folder.resolve("PLOP_19x9_Parking.SC4Lot"), 0xA66D2090, 0),
      occurrence(folder.resolve("PLOP_3x13_Pond.SC4Lot"), 0xA66D2091, 1),
      occurrence(folder.resolve("PLOP_16x13_Main.SC4Lot"), 0xA66D2092, 2)
    )

  private def occurrence(relativePath: Path, instanceId: Int, ordinal: Int): TgiOccurrence =
    TgiOccurrence(
      tgi = TgiKey(TgiKey.ExemplarType, 0xD3A3E650, instanceId),
      kind = ResourceKind.Exemplar,
      file = PluginFile(relativePath.toAbsolutePath, relativePath, PluginFileKind.Sc4Lot, PluginFileState.Enabled, 0L, 0L),
      packageOrdinal = ordinal,
      entryOrdinal = 0
    )

final class RecordingTgiLookup(occurrenceList: Vector[TgiOccurrence]) extends TgiLookup:
  var prefetches: Vector[Set[TgiKey]] = Vector.empty
  var effectiveCalls: Int = 0
  var events: Vector[String] = Vector.empty

  override def prefetch(tgis: Set[TgiKey]): Unit =
    prefetches = prefetches :+ tgis
    events = events :+ "prefetch"

  override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
    events = events :+ "occurrences"
    occurrenceList.filter(_.tgi == tgi)

  override def effectiveOccurrence(tgi: TgiKey): Option[TgiOccurrence] =
    effectiveCalls += 1
    events = events :+ "effective"
    occurrenceList.find(_.tgi == tgi)

  override def imageOccurrencesWithInstance(path: Path, instanceId: Int): Vector[TgiOccurrence] =
    Vector.empty
end RecordingTgiLookup
