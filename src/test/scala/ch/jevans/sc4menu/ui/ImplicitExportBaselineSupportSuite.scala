package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex, TgiIndexSource, TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  FloraCycleIndex,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuEntryIndex,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.{CoreAnalysisCache, ImplicitExportBaselineSupport, TargetAnalysisBuilder}
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis.CoreSnapshotMetadata

import java.nio.file.{Files, Path}
import scala.concurrent.duration.Duration

class ImplicitExportBaselineSupportSuite extends munit.FunSuite:
  test("complete all-entry baseline is used before loading graph baseline") {
    val allEntryBaseline = baseline()
    var coreLoads = 0
    var graphLoads = 0
    var cached = false

    val result =
      ImplicitExportBaselineSupport.resolve(
        cachedEntries = None,
        currentCore = None,
        currentPlugin = None,
        completeAllEntryBaseline = Some(allEntryBaseline),
        loadIfMissing = true,
        loadCore = () =>
          coreLoads += 1
          emptyCore,
        loadPluginBaseline = _ =>
          graphLoads += 1
          Some(emptyPlugin),
        cacheEntries = (_, _) =>
          cached = true
          baseline()
      )

    assertEquals(result, Some(allEntryBaseline))
    assertEquals(coreLoads, 0)
    assertEquals(graphLoads, 0)
    assertEquals(cached, false)
  }

  test("current plugin analysis is reused before graph-cache loading") {
    var graphLoads = 0
    var cached = false

    val result =
      ImplicitExportBaselineSupport.resolve(
        cachedEntries = None,
        currentCore = Some(emptyCore),
        currentPlugin = Some(emptyPlugin),
        completeAllEntryBaseline = None,
        loadIfMissing = true,
        loadCore = () => fail("current core should be reused"),
        loadPluginBaseline = _ =>
          graphLoads += 1
          Some(emptyPlugin),
        cacheEntries = (_, _) =>
          cached = true
          baseline()
      )

    assert(result.nonEmpty)
    assertEquals(graphLoads, 0)
    assertEquals(cached, true)
  }

  test("combined active vanilla entries prefetches lazy TGI lookup before reclassifying") {
    val coreTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val pluginTgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val corePath = Path.of("core.dat")
    val pluginPath = Path.of("plugin.dat")
    val lookup =
      PrefetchCheckingLookup(
        Map(
          coreTgi -> Vector(occurrence(coreTgi, corePath)),
          pluginTgi -> Vector(occurrence(pluginTgi, pluginPath))
        )
      )
    val core = emptyCore.copy(vanillaEntries = VanillaMenuEntryIndex(Vector(vanillaEntry(coreTgi, corePath)), Vector.empty, Vector.empty, Vector.empty))
    val plugin = emptyPlugin.copy(
      tgiIndex = lookup,
      vanillaEntries = VanillaMenuEntryIndex(Vector(vanillaEntry(pluginTgi, pluginPath)), Vector.empty, Vector.empty, Vector.empty)
    )

    val combined = TargetAnalysisBuilder.combinedActiveVanillaEntries(core, plugin)

    assertEquals(combined.entries.map(_.targetTgi).toSet, Set(coreTgi, pluginTgi))
    assertEquals(lookup.prefetchedTargets, Set(coreTgi, pluginTgi))
    assertEquals(lookup.unprefetchedOccurrences, Vector.empty)
  }

  test("missing baseline loads through the isolated graph-cache callback") {
    var coreLoads = 0
    var graphLoads = 0

    val result =
      ImplicitExportBaselineSupport.resolve(
        cachedEntries = None,
        currentCore = None,
        currentPlugin = None,
        completeAllEntryBaseline = None,
        loadIfMissing = true,
        loadCore = () =>
          coreLoads += 1
          emptyCore,
        loadPluginBaseline = _ =>
          graphLoads += 1
          Some(emptyPlugin),
        cacheEntries = (_, _) => baseline()
      )

    assert(result.nonEmpty)
    assertEquals(coreLoads, 1)
    assertEquals(graphLoads, 1)
  }

  test("missing baseline does not load graph cache unless explicitly requested") {
    val result =
      ImplicitExportBaselineSupport.resolve(
        cachedEntries = None,
        currentCore = None,
        currentPlugin = None,
        completeAllEntryBaseline = None,
        loadIfMissing = false,
        loadCore = () => fail("core analysis should not load"),
        loadPluginBaseline = _ => fail("plugin graph baseline should not load"),
        cacheEntries = (_, _) => fail("implicit export entries should not be cached")
      )

    assertEquals(result, None)
  }

  test("MainWindow implicit export baseline does not call shared pluginAnalysis") {
    val text = Files.readString(Path.of("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val start = text.indexOf("  private def implicitExportEntries(")
    assert(start >= 0, "implicitExportEntries method was not found")
    val end = text.indexOf("  private def coreAnalysis(", start)
    assert(end > start, "implicitExportEntries method boundary was not found")
    val body = text.substring(start, end)

    assert(
      !body.contains("pluginAnalysis("),
      s"implicitExportEntries must not use the shared display-analysis cache path:\n$body"
    )
    assert(body.contains("loadImplicitExportPluginAnalysisFromGraphCache"))
  }

  test("MainWindow shared pluginAnalysis does not eagerly cache implicit export baseline") {
    val text = Files.readString(Path.of("src/main/scala/ch/jevans/sc4menu/ui/MainApp.scala"))
    val start = text.indexOf("  private def pluginAnalysis(")
    assert(start >= 0, "pluginAnalysis method was not found")
    val end = text.indexOf("  private def targetedPluginAnalysis(", start)
    assert(end > start, "pluginAnalysis method boundary was not found")
    val body = text.substring(start, end)

    assert(
      !body.contains("cacheImplicitExportEntries("),
      s"pluginAnalysis must not eagerly build the implicit export baseline for entry-analysis/prewarm callers:\n$body"
    )
  }

  private def baseline(): VanillaMenuEntryIndex =
    VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty)

  private def vanillaEntry(targetTgi: TgiKey, sourcePath: Path): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = "0x00000001",
      itemKind = PatchedItemKind.Network,
      placement = VanillaMenuPlacement("0x00000001", "Menu", VanillaMenuPlacementSource.OccupantGroups, "0x00000001"),
      targetTgi = targetTgi,
      sourcePath = sourcePath,
      sourceFile = sourcePath,
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = 0,
      displayProperties = Map.empty,
      entryOrdinal = 0
    )

  private def occurrence(tgi: TgiKey, path: Path): TgiOccurrence =
    TgiOccurrence(
      tgi = tgi,
      kind = ResourceKind.Exemplar,
      file = PluginFile(path, path, PluginFileKind.Dat, PluginFileState.Enabled, 0L, 0L),
      packageOrdinal = 0,
      entryOrdinal = 0
    )

  private final class PrefetchCheckingLookup(occurrencesByTgi: Map[TgiKey, Vector[TgiOccurrence]]) extends TgiLookup:
    private var prefetched = Set.empty[TgiKey]
    private var unprefetched = Vector.empty[TgiKey]

    def prefetchedTargets: Set[TgiKey] =
      prefetched

    def unprefetchedOccurrences: Vector[TgiKey] =
      unprefetched

    override def prefetch(tgis: Set[TgiKey]): Unit =
      prefetched ++= tgis

    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      if !prefetched.contains(tgi) then unprefetched :+= tgi
      occurrencesByTgi.getOrElse(tgi, Vector.empty)

  private def emptyCore: CoreAnalysisCache =
    CoreAnalysisCache(
      index = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      tgiIndex = TgiIndex.Empty,
      coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector.empty),
      vanillaEntries = baseline(),
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty
    )

  private def emptyPlugin: PluginVanillaAnalysis =
    PluginVanillaAnalysis(
      pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.Empty),
      tgiIndex = TgiIndex.Empty,
      vanillaEntries = baseline(),
      lotBindingIndex = CatalogLotBindingIndex.Empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
end ImplicitExportBaselineSupportSuite
