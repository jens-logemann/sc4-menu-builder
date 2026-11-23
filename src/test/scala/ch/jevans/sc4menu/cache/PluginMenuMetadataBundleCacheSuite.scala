package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{PluginMenuMetadataBundleCache, PluginMenuMetadataBundleCacheStatus}
import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex, DbpfPackageIndexResult, DbpfPropertyValue, ExemplarPropertySnapshot, TgiIndex}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ResourceKind, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginFile, PluginFileKind, PluginFileState, ScanDiagnostic}
import ch.jevans.sc4menu.workspace.PluginMenuMetadataAnalysis

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class PluginMenuMetadataBundleCacheSuite extends munit.FunSuite:
  test("round-trips package indexes, exemplar snapshots, and diagnostics") {
    val root = Files.createTempDirectory("sc4-menu-metadata-bundle")
    val cachePath = root.resolve("bundle.bin")
    try
      val sample = samplePackage(root, modifiedMillis = 100)
      val directoryDiagnostic = ScanDiagnostic(Some(sample.packageIndex.file.path), DiagnosticSeverity.Warning, "directory warning")
      val exemplarDiagnostic = ScanDiagnostic(Some(sample.packageIndex.file.path), DiagnosticSeverity.Warning, "exemplar warning")
      val cache = PluginMenuMetadataBundleCache(cachePath)

      assertEquals(
        cache.save(
          Vector(sample.packageIndex.file),
          includeDisabled = true,
          DbpfPackageIndexResult(Vector(sample.packageIndex), Vector(directoryDiagnostic)),
          TgiIndex.fromPackages(Vector(sample.packageIndex)),
          Vector(sample.packageIndex -> Vector(sample.snapshot)),
          Vector(exemplarDiagnostic)
        ),
        Right(true)
      )
      val loaded = cache.load(Vector(sample.packageIndex.file), includeDisabled = true)

      assertEquals(loaded.status, PluginMenuMetadataBundleCacheStatus.Hit)
      assertEquals(loaded.bundle.map(_.pluginIndex.packages.map(_.file.relativePath.toString)), Some(Vector("submenu-test.dat")))
      assertEquals(loaded.bundle.map(_.pluginIndex.diagnostics), Some(Vector(directoryDiagnostic)))
      assertEquals(loaded.bundle.map(_.exemplarDiagnostics), Some(Vector(exemplarDiagnostic)))
      assertEquals(loaded.bundle.map(_.packageSnapshots.flatMap(_._2).map(_.entryTgi)), Some(Vector(sample.buttonTgi)))
      assertEquals(
        loaded.bundle.flatMap(_.pluginTgiIndex.effectiveOccurrence(sample.buttonTgi).map(_.file.relativePath.toString)),
        Some("submenu-test.dat")
      )
    finally
      deleteTree(root)
  }

  test("treats changed plugin metadata as stale without deleting the cache") {
    val root = Files.createTempDirectory("sc4-menu-metadata-bundle")
    val cachePath = root.resolve("bundle.bin")
    try
      val original = samplePackage(root, modifiedMillis = 100)
      val changed = samplePackage(root, modifiedMillis = 200)
      val cache = PluginMenuMetadataBundleCache(cachePath)

      assertEquals(
        cache.save(
          Vector(original.packageIndex.file),
          includeDisabled = true,
          DbpfPackageIndexResult(Vector(original.packageIndex), Vector.empty),
          TgiIndex.fromPackages(Vector(original.packageIndex)),
          Vector(original.packageIndex -> Vector(original.snapshot)),
          Vector.empty
        ),
        Right(true)
      )
      val loaded = cache.load(Vector(changed.packageIndex.file), includeDisabled = true)

      assertEquals(loaded.status, PluginMenuMetadataBundleCacheStatus.Mismatch)
      assert(loaded.bundle.isEmpty)
      assert(Files.exists(cachePath))
    finally
      deleteTree(root)
  }

  test("removes corrupt plugin metadata bundle files") {
    val root = Files.createTempDirectory("sc4-menu-metadata-bundle")
    val cachePath = root.resolve("bundle.bin")
    try
      Files.write(cachePath, "not a plugin metadata bundle".getBytes(StandardCharsets.UTF_8))
      val sample = samplePackage(root, modifiedMillis = 100)

      val loaded = PluginMenuMetadataBundleCache(cachePath).load(Vector(sample.packageIndex.file), includeDisabled = true)

      assertEquals(loaded.status, PluginMenuMetadataBundleCacheStatus.Corrupt)
      assert(!Files.exists(cachePath))
    finally
      deleteTree(root)
  }

  test("PluginMenuMetadataAnalysis can derive menu facts from the bundle without reading DBPF files") {
    val root = Files.createTempDirectory("sc4-menu-metadata-bundle")
    val cachePath = root.resolve("bundle.bin")
    try
      val sample = samplePackage(root, modifiedMillis = 100)
      val cache = PluginMenuMetadataBundleCache(cachePath)
      assertEquals(
        cache.save(
          Vector(sample.packageIndex.file),
          includeDisabled = true,
          DbpfPackageIndexResult(Vector(sample.packageIndex), Vector.empty),
          TgiIndex.fromPackages(Vector(sample.packageIndex)),
          Vector(sample.packageIndex -> Vector(sample.snapshot)),
          Vector.empty
        ),
        Right(true)
      )

      val analysis =
        PluginMenuMetadataAnalysis.build(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          parallelism = 1,
          directoryCache = None,
          exemplarCache = None,
          metadataBundleCache = Some(cache)
        )

      assertEquals(analysis.directoryStats.cacheHits, 1)
      assertEquals(analysis.directoryStats.cacheMisses, 0)
      assertEquals(analysis.exemplarStats.cacheHits, 1)
      assertEquals(analysis.pluginTgiIndex.effectiveOccurrence(sample.buttonTgi).map(_.file.relativePath.toString), Some("submenu-test.dat"))
      assertEquals(analysis.submenuFacts.flatMap(_.submenuButtons).flatMap(_.buttonId), Vector("0x12345678"))
      assert(analysis.phaseTimings.exists(_.label == "plugin metadata: bundle cache load"))
      assert(analysis.phaseTimings.exists(_.label == "plugin metadata: plugin TGI index cache hit"))
    finally
      deleteTree(root)
  }

  private def samplePackage(root: Path, modifiedMillis: Long): SamplePackage =
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x12345678)
    val packageIndex =
      DbpfPackageIndex(
        PluginFile(
          path = root.resolve("submenu-test.dat").toAbsolutePath.normalize(),
          relativePath = Path.of("submenu-test.dat"),
          kind = PluginFileKind.Dat,
          state = PluginFileState.Enabled,
          sizeBytes = 1024,
          modifiedMillis = modifiedMillis
        ),
        DbpfIndex(Vector(DbpfEntryRef(buttonTgi, ResourceKind.Exemplar, "button")))
      )
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = buttonTgi,
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
          Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
          Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x12345678"),
          Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(Hex.u32(TopLevelMenuIds.Fire))
        )
      )
    SamplePackage(packageIndex, snapshot, buttonTgi)

  private def deleteTree(root: Path): Unit =
    if root != null && Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally paths.close()

  private final case class SamplePackage(
      packageIndex: DbpfPackageIndex,
      snapshot: ExemplarPropertySnapshot,
      buttonTgi: TgiKey
  )
end PluginMenuMetadataBundleCacheSuite
