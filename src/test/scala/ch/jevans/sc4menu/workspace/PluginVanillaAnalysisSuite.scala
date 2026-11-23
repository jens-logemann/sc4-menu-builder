package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.testing.LocalTestPaths

import ch.jevans.sc4menu.cache.{
  PluginDirectoryCache,
  PluginDirectoryCacheStats,
  PluginExemplarMetadataCache,
  PluginExemplarMetadataCacheStats,
  PluginMenuMetadataBundleCache
}
import ch.jevans.sc4menu.dbpf.{
  DbpfEntryRef,
  DbpfIndex,
  DbpfPackageIndex,
  DbpfPackageIndexResult,
  DbpfPropertyValue,
  ExemplarPropertySnapshot,
  TgiIndex
}
import ch.jevans.sc4menu.menu.FloraCycleIndex
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginFile, PluginFileKind, PluginFileState, PluginScanner, ScanDiagnostic}
import ch.jevans.sc4menu.workspace.{PluginMenuMetadataAnalysis, PluginVanillaAnalysis}

import java.nio.file.{Files, Path}

class PluginVanillaAnalysisSuite extends munit.FunSuite:
  test("builds Fire menu plugin entries from cached vanilla placement metadata when the local sample is available") {
    val sampleFolder = LocalTestPaths.plugin("610-safety")

    if !Files.exists(sampleFolder) then
      println(s"Skipping local plugin vanilla analysis integration test; missing $sampleFolder")
    else
      val cacheRoot = Files.createTempDirectory("sc4-menu-plugin-analysis-cache")
      try
        val scan = PluginScanner().scan(sampleFolder, includeDisabled = true)
        val analysis =
          PluginVanillaAnalysis.build(
            pluginFiles = scan.files,
            includeDisabled = true,
            corePackages = Vector.empty,
            parallelism = 1,
            directoryCache = Some(PluginDirectoryCache(cacheRoot = cacheRoot.resolve("directory"), parallelism = 1)),
            exemplarCache = Some(PluginExemplarMetadataCache(cacheRoot = cacheRoot.resolve("exemplars"), parallelism = 1))
          )

        val fireEntries = analysis.vanillaEntries.entriesForParent(Hex.u32(TopLevelMenuIds.Fire))
        assert(fireEntries.exists(_.sourceFile.toString.contains("Pyrmont_Fire_Station")))
      finally
        deleteTree(cacheRoot)
  }

  test("builds vanilla analysis from startup plugin metadata without rereading cache records") {
    val sampleFolder = LocalTestPaths.plugin("610-safety")

    if !Files.exists(sampleFolder) then
      println(s"Skipping local metadata reuse integration test; missing $sampleFolder")
    else
      val cacheRoot = Files.createTempDirectory("sc4-menu-plugin-analysis-cache")
      try
        val scan = PluginScanner().scan(sampleFolder, includeDisabled = true)
        val metadata =
          PluginMenuMetadataAnalysis.build(
            pluginFiles = scan.files,
            includeDisabled = true,
            parallelism = 1,
            directoryCache = Some(PluginDirectoryCache(cacheRoot = cacheRoot.resolve("directory"), parallelism = 1)),
            exemplarCache = Some(PluginExemplarMetadataCache(cacheRoot = cacheRoot.resolve("exemplars"), parallelism = 1)),
            metadataBundleCache = Some(PluginMenuMetadataBundleCache(cacheRoot.resolve("metadata-bundle.bin")))
          )

        val analysis =
          PluginVanillaAnalysis.fromMetadata(
            metadata = metadata,
            corePackages = Vector.empty,
            parallelism = 1
          )

        val fireEntries = analysis.vanillaEntries.entriesForParent(Hex.u32(TopLevelMenuIds.Fire))
        assert(fireEntries.exists(_.sourceFile.toString.contains("Pyrmont_Fire_Station")))
        assert(fireEntries.exists(entry => analysis.displaySnapshotsByTgi.contains(entry.targetTgi)))
        assertEquals(analysis.pluginIndex.packages.size, metadata.pluginIndex.packages.size)
        assertEquals(analysis.pluginTgiIndex.size, metadata.pluginTgiIndex.size)
      finally
        deleteTree(cacheRoot)
  }

  test("fromMetadata can reuse supplied core snapshot metadata") {
    val diagnostic = ScanDiagnostic(None, DiagnosticSeverity.Warning, "core snapshots supplied")
    val metadata =
      PluginMenuMetadataAnalysis(
        pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
        pluginTgiIndex = TgiIndex.Empty,
        packageSnapshots = Vector.empty,
        menuPackageIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
        menuTgiIndex = TgiIndex.Empty,
        submenuFacts = Vector.empty,
        floraCycleIndex = FloraCycleIndex.Empty,
        directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
        exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
        diagnostics = Vector.empty,
        elapsed = scala.concurrent.duration.Duration.Zero
      )

    val analysis =
      PluginVanillaAnalysis.fromMetadata(
        metadata = metadata,
        corePackages = Vector.empty,
        coreSnapshots = PluginVanillaAnalysis.CoreSnapshotMetadata(Vector.empty, Vector(diagnostic)),
        parallelism = 1,
        progress = _ => ()
      )

    assert(analysis.diagnostics.contains(diagnostic))
    assertEquals(analysis.pluginTgiIndex, TgiIndex.Empty)
  }

  test("fromMetadataTargets resolves only candidate targets with inherited parent properties") {
    val parent = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000001)
    val kept = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000002)
    val dropped = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000003)
    val packageIndex =
      dbpfPackage(
        "plugins/filtered.dat",
        Vector(
          DbpfEntryRef(parent, ResourceKind.Exemplar, parent.display),
          DbpfEntryRef(kept, ResourceKind.Exemplar, kept.display),
          DbpfEntryRef(dropped, ResourceKind.Exemplar, dropped.display)
        )
      )
    val snapshots =
      Vector(
        ExemplarPropertySnapshot(
          entryTgi = parent,
          isCohort = false,
          parent = TgiKey.DbdfDirectory,
          properties = Map(
            Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
            Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single(Hex.u32(ItemButtonClass.BuildingUnhiddenInSubmenu.id)),
            Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0xAAAA0001")
          ),
          entryOrdinal = 0
        ),
        ExemplarPropertySnapshot(
          entryTgi = kept,
          isCohort = false,
          parent = parent,
          properties = Map(Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single("Kept Building")),
          entryOrdinal = 1
        ),
        ExemplarPropertySnapshot(
          entryTgi = dropped,
          isCohort = false,
          parent = parent,
          properties = Map(Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single("Dropped Building")),
          entryOrdinal = 2
        )
      )
    val pluginIndex = DbpfPackageIndexResult(Vector(packageIndex), Vector.empty)
    val metadata =
      PluginMenuMetadataAnalysis(
        pluginIndex = pluginIndex,
        pluginTgiIndex = TgiIndex.fromPackages(pluginIndex.packages),
        packageSnapshots = Vector(packageIndex -> snapshots),
        menuPackageIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
        menuTgiIndex = TgiIndex.Empty,
        submenuFacts = Vector.empty,
        floraCycleIndex = FloraCycleIndex.Empty,
        directoryStats = PluginDirectoryCacheStats(1, 1, 1, 0, 0, 0),
        exemplarStats = PluginExemplarMetadataCacheStats(1, 1, 0, 0, 0),
        diagnostics = Vector.empty,
        elapsed = scala.concurrent.duration.Duration.Zero
      )

    val analysis =
      PluginVanillaAnalysis.fromMetadataTargets(
        metadata = metadata,
        corePackages = Vector.empty,
        coreSnapshots = PluginVanillaAnalysis.CoreSnapshotMetadata(Vector.empty, Vector.empty),
        targetTgis = Set(kept)
      )

    assertEquals(analysis.displaySnapshotsByTgi.keySet, Set(kept))
    assertEquals(analysis.displaySnapshotsByTgi(kept).property(Sc4SubmenuProperties.ItemSubmenuParentId).map(_.display), Some("0xAAAA0001"))
    assertEquals(analysis.displaySnapshotsByTgi(kept).property(Sc4SubmenuProperties.ItemButtonClass).map(_.display), Some("0x00000008"))
    assertEquals(analysis.vanillaEntries.allEntries.map(_.targetTgi), Vector(kept))
    assertEquals(analysis.vanillaEntries.entries.map(_.targetTgi), Vector(kept))
    assertEquals(analysis.vanillaEntries.entries.head.displayProperties(Sc4SubmenuProperties.ExemplarName).display, "Kept Building")
  }

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally paths.close()

  private def dbpfPackage(relativePath: String, entries: Vector[DbpfEntryRef]): DbpfPackageIndex =
    DbpfPackageIndex(
      PluginFile(
        path = Path.of("/plugins").resolve(relativePath),
        relativePath = Path.of(relativePath),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 1,
        modifiedMillis = 1
      ),
      DbpfIndex(entries)
    )
end PluginVanillaAnalysisSuite
