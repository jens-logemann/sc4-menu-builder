package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{
  ButtonResourceCache,
  ButtonResourceCacheStatus,
  CacheLayerStatus,
  CacheMaintenance,
  CoreDirectoryCache,
  CoreExemplarMetadataCache,
  EntryDisplayNameSearchStore,
  EntryDisplayResourceStore,
  EntryRowSearchStore,
  PluginDirectoryCache,
  PluginExemplarMetadataCache,
  PluginManifestCache,
  PluginMenuMetadataBundleCache,
  PluginVanillaGraphCache,
  StartupMenuGraphCache,
  StartupMenuGraphCacheStatus,
  TreeEntrySummaryCache
}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfExemplarResource, DbpfLTextResource, DbpfPackageWriter, DbpfPngResource, DbpfWritableEntry, DbpfWritableProperty}
import ch.jevans.sc4menu.model.{ExemplarTypes, Sc4SubmenuProperties, TgiKey}

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Path}
import ch.jevans.sc4menu.testing.PluginScannerForTest
import javax.imageio.ImageIO

class CacheMaintenanceSuite extends munit.FunSuite:
  test("cache-maintenance test construction remains confined to the isolated fixture") {
    val currentFile = Path.of("src/test/scala/ch/jevans/sc4menu/cache/CacheMaintenanceSuite.scala").toAbsolutePath.normalize()
    val stream = Files.walk(Path.of("src/test"))
    val unexpected =
      try
        stream
          .toArray
          .iterator
          .map(_.asInstanceOf[Path].toAbsolutePath.normalize())
          .filter(path => path.toString.endsWith(".scala") && path != currentFile)
          .filter(path => Files.readString(path).contains("CacheMaintenance("))
          .toVector
      finally stream.close()

    assert(unexpected.isEmpty, s"CacheMaintenance test construction bypasses the isolated fixture: ${unexpected.mkString(", ")}")
  }

  test("release builds run tests with an isolated application home") {
    val script = Files.readString(Path.of("tools/build-fat-jar"))

    assert(script.contains("test_home=\"$(mktemp -d"))
    assert(script.contains("SC4_MENU_BUILDER_HOME=\"$test_home\""))
    assert(script.contains("release_notes_source=\"RELEASE_NOTES.md\""))
    assert(script.contains("./tools/verify-release-zip --write-checksum"))
  }

  test("rebuild cannot replace a newer manifest published after its scan") {
    withManifestRebuild { (maintenance, config, cache) =>
      var bytes = Vector.empty[Byte]
      var injected = false
      val result = maintenance.rebuildPluginCaches(config, progress = message =>
        if message.startsWith("Indexing and caching metadata") && !injected then
          injected = true
          Files.write(config.pluginsFolder.resolve("newer.dat"), Array[Byte](1))
          val newer = PluginScannerForTest.scanLike(config.pluginsFolder)
          assertEquals(cache.save(config.pluginsFolder, true, newer.files, newer.directories), Right(()))
          bytes = Files.readAllBytes(cache.pathFor(config.pluginsFolder, true)).toVector
      )
      assert(injected)
      assertEquals(Files.readAllBytes(cache.pathFor(config.pluginsFolder, true)).toVector, bytes)
      assert(!result.manifestSaved)
      assert(result.diagnostics.exists(_.message.contains("superseded")))
      assertEquals(result.pluginScan.files, Vector.empty)
    }
  }

  test("rebuild captures its fence after its own clear and rejects a later clear") {
    withManifestRebuild { (maintenance, config, cache) =>
      val ordinary = maintenance.rebuildPluginCaches(config)
      assert(ordinary.manifestSaved)
      assert(cache.load(config.pluginsFolder, true).result.nonEmpty)
      val cleared = maintenance.rebuildPluginCaches(config, progress = message =>
        if message == "Scanning plugin files..." then cache.clear()
      )
      assert(!cleared.manifestSaved)
      assert(cleared.diagnostics.exists(_.message.contains("invalidated")))
      assert(!Files.exists(cache.pathFor(config.pluginsFolder, true)))
    }
  }

  test("failed rebuild scan does not create authoritative empty manifest") {
    withManifestRebuild { (maintenance, config, cache) =>
      val result = maintenance.rebuildPluginCaches(config, progress = message =>
        if message == "Scanning plugin files..." then
          Files.delete(config.pluginsFolder)
          Files.write(config.pluginsFolder, Array[Byte](1))
      )
      assert(!result.manifestSaved)
      assert(result.pluginScan.diagnostics.exists(_.severity == ch.jevans.sc4menu.scan.DiagnosticSeverity.Error))
      assert(result.diagnostics.exists(_.message.contains("manifest cache was not updated")))
      assert(!Files.exists(cache.pathFor(config.pluginsFolder, true)))
    }
  }

  private def withManifestRebuild(body: (CacheMaintenance, AppConfig, PluginManifestCache) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-rebuild-manifest-admission")
    val plugins = Files.createDirectory(root.resolve("Plugins"))
    val manifest = PluginManifestCache(root.resolve("manifest"))
    val maintenance = CacheMaintenance(
      directoryCache = PluginDirectoryCache(root.resolve("directory"), parallelism = 1),
      exemplarCache = PluginExemplarMetadataCache(root.resolve("exemplar"), parallelism = 1),
      coreDirectoryCache = CoreDirectoryCache(root.resolve("core-directory"), parallelism = 1),
      coreExemplarCache = CoreExemplarMetadataCache(root.resolve("core-exemplar"), parallelism = 1),
      coreMenuIconCache = CoreMenuIconCache(root.resolve("core-icons.bin")),
      manifestCache = manifest,
      metadataBundleCache = PluginMenuMetadataBundleCache(root.resolve("bundle.bin")),
      pluginVanillaGraphCache = PluginVanillaGraphCache(root.resolve("vanilla.bin")),
      buttonResourceCache = ButtonResourceCache(root.resolve("buttons.bin")),
      startupMenuGraphCache = StartupMenuGraphCache(root.resolve("startup.bin")),
      treeEntrySummaryCache = TreeEntrySummaryCache(root.resolve("tree.bin")),
      entryDisplayResourceStore = EntryDisplayResourceStore(Vector.empty, root.resolve("display")),
      entryDisplayNameSearchStore = EntryDisplayNameSearchStore(Vector.empty, root.resolve("names.bin")),
      entryRowSearchStore = EntryRowSearchStore(Vector.empty, root.resolve("rows.bin")), parallelism = 1)
    assertCachePathsAreIsolated(maintenance, root)
    try body(maintenance, AppConfig.Default.copy(pluginsFolder = plugins, includeDisabledFiles = true), manifest)
    finally deleteTree(root)

  test("rebuild clears existing cache records before scanning plugins") {
    val root = Files.createTempDirectory("sc4-menu-cache-maintenance")
    val plugins = Files.createDirectory(root.resolve("Plugins"))
    val directoryRoot = root.resolve("directory-cache")
    val exemplarRoot = root.resolve("exemplar-cache")
    val coreDirectoryRoot = root.resolve("core-directory-cache")
    val coreExemplarRoot = root.resolve("core-exemplar-cache")
    val bundlePath = root.resolve("bundle-cache.bin")
    val graphPath = root.resolve("plugin-vanilla-graph-cache.bin")
    val buttonResourcePath = root.resolve("button-resources.bin")
    val startupGraphPath = root.resolve("startup-graph-cache.bin")
    val oldDirectoryRecord = directoryRoot.resolve("old.bin")
    val oldExemplarRecord = exemplarRoot.resolve("old.bin")
    val oldCoreDirectoryRecord = coreDirectoryRoot.resolve("old.bin")
    val oldCoreExemplarRecord = coreExemplarRoot.resolve("old.bin")
    try
      Files.createDirectories(directoryRoot)
      Files.createDirectories(exemplarRoot)
      Files.createDirectories(coreDirectoryRoot)
      Files.createDirectories(coreExemplarRoot)
      Files.write(oldDirectoryRecord, Array[Byte](1, 2, 3))
      Files.write(oldExemplarRecord, Array[Byte](4, 5, 6))
      Files.write(oldCoreDirectoryRecord, Array[Byte](6, 7, 8))
      Files.write(oldCoreExemplarRecord, Array[Byte](7, 8, 9))
      Files.write(bundlePath, Array[Byte](7, 8, 9))
      Files.write(graphPath, Array[Byte](13, 14, 15))
      Files.write(buttonResourcePath, Array[Byte](16, 17, 18))
      Files.write(startupGraphPath, Array[Byte](10, 11, 12))
      Files.write(root.resolve("core-menu-icons.bin"), Array[Byte](30, 31))

      val maintenance =
        CacheMaintenance(
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          coreDirectoryCache = CoreDirectoryCache(cacheRoot = coreDirectoryRoot, parallelism = 1),
          coreMenuIconCache = CoreMenuIconCache(root.resolve("core-menu-icons.bin")),
          coreExemplarCache = CoreExemplarMetadataCache(cacheRoot = coreExemplarRoot, parallelism = 1),
          manifestCache = PluginManifestCache(root.resolve("manifest-cache")),
          metadataBundleCache = PluginMenuMetadataBundleCache(bundlePath),
          pluginVanillaGraphCache = PluginVanillaGraphCache(graphPath),
          buttonResourceCache = ButtonResourceCache(buttonResourcePath),
          startupMenuGraphCache = StartupMenuGraphCache(startupGraphPath),
          treeEntrySummaryCache = TreeEntrySummaryCache(root.resolve("tree-entry-summary.bin")),
          entryDisplayResourceStore = EntryDisplayResourceStore(Vector.empty, root.resolve("entry-display-resources")),
          entryDisplayNameSearchStore = EntryDisplayNameSearchStore(Vector.empty, root.resolve("entry-display-name-search.bin")),
          entryRowSearchStore = EntryRowSearchStore(Vector.empty, root.resolve("entry-row-search.bin"))
        )
      assertCachePathsAreIsolated(maintenance, root)
      val result =
        maintenance.rebuildPluginCaches(
          AppConfig.Default.copy(pluginsFolder = plugins),
          progress = _ => ()
        )

      assertEquals(result.fileCount, 0)
      assertEquals(result.directoryStats.eligibleFiles, 0)
      assertEquals(result.exemplarStats.eligiblePackages, 0)
      assert(result.manifestSaved)
      assert(!Files.exists(oldDirectoryRecord))
      assert(!Files.exists(oldExemplarRecord))
      assert(!Files.exists(oldCoreDirectoryRecord))
      assert(!Files.exists(oldCoreExemplarRecord))
      assert(!Files.exists(root.resolve("core-menu-icons.bin")))
      assert(Files.exists(bundlePath))
      assert(!Files.exists(graphPath))
      assert(Files.exists(buttonResourcePath))
      assert(Files.exists(startupGraphPath))
      assertEquals(maintenance.status().totalRecords, 4)
    finally
      deleteTree(root)
  }

  test("reports cache record counts and byte size") {
    val root = Files.createTempDirectory("sc4-menu-cache-status")
    val directoryRoot = root.resolve("directory-cache")
    val exemplarRoot = root.resolve("exemplar-cache")
    val coreDirectoryRoot = root.resolve("core-directory-cache")
    val coreExemplarRoot = root.resolve("core-exemplar-cache")
    val bundlePath = root.resolve("bundle-cache.bin")
    val graphPath = root.resolve("plugin-vanilla-graph-cache.bin")
    val buttonResourcePath = root.resolve("button-resources.bin")
    val startupGraphPath = root.resolve("startup-graph-cache.bin")
    val manifestRoot = root.resolve("manifest-cache")
    try
      Files.createDirectories(directoryRoot)
      Files.createDirectories(exemplarRoot)
      Files.createDirectories(coreDirectoryRoot)
      Files.createDirectories(coreExemplarRoot)
      Files.write(directoryRoot.resolve("a.bin"), Array[Byte](1, 2, 3))
      Files.write(directoryRoot.resolve("b.bin"), Array[Byte](4, 5))
      Files.write(exemplarRoot.resolve("c.bin"), Array[Byte](6, 7, 8, 9))
      Files.write(coreDirectoryRoot.resolve("cd.bin"), Array[Byte](10, 11, 12, 13))
      Files.write(coreExemplarRoot.resolve("d.bin"), Array[Byte](12, 13, 14))
      Files.write(bundlePath, Array[Byte](10, 11))
      Files.write(graphPath, Array[Byte](20, 21, 22, 23, 24, 25))
      Files.write(buttonResourcePath, Array[Byte](21, 22, 23, 24, 25, 26, 27))
      Files.write(startupGraphPath, Array[Byte](15, 16, 17, 18, 19))
      Files.write(root.resolve("core-menu-icons.bin"), Array[Byte](30, 31))

      val maintenance =
        CacheMaintenance(
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          coreDirectoryCache = CoreDirectoryCache(cacheRoot = coreDirectoryRoot, parallelism = 1),
          coreMenuIconCache = CoreMenuIconCache(root.resolve("core-menu-icons.bin")),
          coreExemplarCache = CoreExemplarMetadataCache(cacheRoot = coreExemplarRoot, parallelism = 1),
          manifestCache = PluginManifestCache(manifestRoot),
          metadataBundleCache = PluginMenuMetadataBundleCache(bundlePath),
          pluginVanillaGraphCache = PluginVanillaGraphCache(graphPath),
          buttonResourceCache = ButtonResourceCache(buttonResourcePath),
          startupMenuGraphCache = StartupMenuGraphCache(startupGraphPath),
          treeEntrySummaryCache = TreeEntrySummaryCache(root.resolve("tree-entry-summary.bin")),
          entryDisplayResourceStore = EntryDisplayResourceStore(Vector.empty, root.resolve("entry-display-resources")),
          entryDisplayNameSearchStore = EntryDisplayNameSearchStore(Vector.empty, root.resolve("entry-display-name-search.bin")),
          entryRowSearchStore = EntryRowSearchStore(Vector.empty, root.resolve("entry-row-search.bin"))
        )
      assertCachePathsAreIsolated(maintenance, root)
      val status = maintenance.status()

      assertEquals(status.directory.recordCount, 2)
      assertEquals(status.exemplar.recordCount, 1)
      assertEquals(status.coreDirectory.recordCount, 1)
      assertEquals(status.coreExemplar.recordCount, 1)
      assertEquals(status.pluginManifest.recordCount, 0)
      assertEquals(status.pluginMetadataBundle.recordCount, 1)
      assertEquals(status.pluginVanillaGraph.recordCount, 1)
      assertEquals(status.buttonResources.recordCount, 1)
      assertEquals(status.startupMenuGraph.recordCount, 1)
      assertEquals(status.coreMenuIcons.recordCount, 1)
      assertEquals(status.totalRecords, 10)
      assertEquals(status.totalBytes, 38L)
    finally
      deleteTree(root)
  }

  test("rebuild populates directory and exemplar caches through the one-pass package path") {
    val root = Files.createTempDirectory("sc4-menu-cache-maintenance-one-pass")
    val plugins = Files.createDirectory(root.resolve("Plugins"))
    val directoryRoot = root.resolve("directory-cache")
    val exemplarRoot = root.resolve("exemplar-cache")
    val packagePath = plugins.resolve("sample.dat")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    try
      writeExemplarPackage(packagePath, exemplarTgi, "One-Pass Rebuild")

      val maintenance =
        CacheMaintenance(
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          coreDirectoryCache = CoreDirectoryCache(root.resolve("core-directory-cache"), parallelism = 1),
          coreMenuIconCache = CoreMenuIconCache(root.resolve("core-menu-icons.bin")),
          coreExemplarCache = CoreExemplarMetadataCache(root.resolve("core-exemplar-cache"), parallelism = 1),
          manifestCache = PluginManifestCache(root.resolve("manifest-cache")),
          metadataBundleCache = PluginMenuMetadataBundleCache(root.resolve("bundle-cache.bin")),
          pluginVanillaGraphCache = PluginVanillaGraphCache(root.resolve("plugin-vanilla-graph-cache.bin")),
          buttonResourceCache = ButtonResourceCache(root.resolve("button-resources.bin")),
          startupMenuGraphCache = StartupMenuGraphCache(root.resolve("startup-graph-cache.bin")),
          treeEntrySummaryCache = TreeEntrySummaryCache(root.resolve("tree-entry-summary.bin")),
          entryDisplayResourceStore = EntryDisplayResourceStore(Vector.empty, root.resolve("entry-display-resources")),
          entryDisplayNameSearchStore = EntryDisplayNameSearchStore(Vector.empty, root.resolve("entry-display-name-search.bin")),
          entryRowSearchStore = EntryRowSearchStore(Vector.empty, root.resolve("entry-row-search.bin")),
          parallelism = 1
        )
      assertCachePathsAreIsolated(maintenance, root)
      val result =
        maintenance.rebuildPluginCaches(
          AppConfig.Default.copy(pluginsFolder = plugins),
          progress = _ => ()
        )

      assertEquals(result.fileCount, 1)
      assertEquals(result.directoryStats.cacheMisses, 1)
      assertEquals(result.directoryStats.parsedFiles, 1)
      assertEquals(result.exemplarStats.cacheMisses, 1)
      assertEquals(result.exemplarStats.parsedPackages, 1)
      assertEquals(
        spanDetail(result.directoryStats.phaseTimings, "directory cache: parse misses", "onePassExemplarPackages"),
        Some("1")
      )
      assertEquals(
        spanDetail(result.exemplarStats.phaseTimings, "exemplar cache: miss reused directory DBPF read task time", "parsed"),
        Some("1")
      )
      assertEquals(
        spanDetail(result.exemplarStats.phaseTimings, "exemplar cache: miss DBPF read task time", "parsed"),
        Some("0")
      )
    finally
      deleteTree(root)
  }

  test("rebuild warms submenu button resources and startup menu graph") {
    val root = Files.createTempDirectory("sc4-menu-cache-maintenance-startup-graph")
    val plugins = Files.createDirectory(root.resolve("Plugins"))
    val packagePath = plugins.resolve("submenu-button.dat")
    val buttonResourcePath = root.resolve("button-resources.bin")
    val startupGraphPath = root.resolve("startup-graph-cache.bin")
    val nameTgi = TgiKey(TgiKey.LTextType, 0x12345678, 0x00000001)
    val descriptionTgi = TgiKey(TgiKey.LTextType, 0x12345678, 0x00000002)
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x0825d627)
    try
      writeSubmenuButtonPackage(packagePath, nameTgi, descriptionTgi, iconTgi)

      val maintenance =
        CacheMaintenance(
          directoryCache = PluginDirectoryCache(root.resolve("directory-cache"), parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(root.resolve("exemplar-cache"), parallelism = 1),
          coreDirectoryCache = CoreDirectoryCache(root.resolve("core-directory-cache"), parallelism = 1),
          coreMenuIconCache = CoreMenuIconCache(root.resolve("core-menu-icons.bin")),
          coreExemplarCache = CoreExemplarMetadataCache(root.resolve("core-exemplar-cache"), parallelism = 1),
          manifestCache = PluginManifestCache(root.resolve("manifest-cache")),
          metadataBundleCache = PluginMenuMetadataBundleCache(root.resolve("bundle-cache.bin")),
          pluginVanillaGraphCache = PluginVanillaGraphCache(root.resolve("plugin-vanilla-graph-cache.bin")),
          buttonResourceCache = ButtonResourceCache(buttonResourcePath),
          startupMenuGraphCache = StartupMenuGraphCache(startupGraphPath),
          treeEntrySummaryCache = TreeEntrySummaryCache(root.resolve("tree-entry-summary.bin")),
          entryDisplayResourceStore = EntryDisplayResourceStore(Vector.empty, root.resolve("entry-display-resources")),
          entryDisplayNameSearchStore = EntryDisplayNameSearchStore(Vector.empty, root.resolve("entry-display-name-search.bin")),
          entryRowSearchStore = EntryRowSearchStore(Vector.empty, root.resolve("entry-row-search.bin")),
          parallelism = 1
        )
      assertCachePathsAreIsolated(maintenance, root)
      val result =
        maintenance.rebuildPluginCaches(
          AppConfig.Default.copy(pluginsFolder = plugins),
          progress = _ => ()
        )

      assertEquals(result.fileCount, 1)
      assertEquals(result.menuDefinitionPackageCount, 1)
      assert(result.buttonResourcesSaved)
      assert(result.startupMenuGraphSaved)
      val startupLoad = StartupMenuGraphCache(startupGraphPath).load(result.pluginScan.files, includeDisabled = AppConfig.Default.includeDisabledFiles)
      assertEquals(startupLoad.status, StartupMenuGraphCacheStatus.Hit)
      val graph = startupLoad.graph.getOrElse(fail("startup graph cache did not load"))
      assertEquals(graph.pluginPackageCount, 1)
      assertEquals(graph.submenuFacts.size, 1)
      assertEquals(graph.buttonResources.text.textsByTgi(nameTgi), "SimFox Trees")
      assertEquals(graph.buttonResources.text.textsByTgi(descriptionTgi), "Click to open submenu.")
      assertEquals(graph.buttonResources.icons.images.map(_.entryTgi), Vector(iconTgi))

      val buttonLoad = ButtonResourceCache(buttonResourcePath).load(graph.submenuFacts, graph.menuPackageIndex.packages)
      assertEquals(buttonLoad.status, ButtonResourceCacheStatus.Hit)
      assertEquals(buttonLoad.payload.map(_.text.textsByTgi(nameTgi)), Some("SimFox Trees"))
    finally
      deleteTree(root)
  }

  test("prunes obsolete cache versions only after current cache has content") {
    val root = Files.createTempDirectory("sc4-menu-cache-prune")
    val directoryRoot = root.resolve("plugin-directory-packed-v1")
    val legacyDirectoryRoot = root.resolve("plugin-directory-v1")
    val exemplarRoot = root.resolve("plugin-exemplars-packed-v1")
    val legacyExemplarRoot = root.resolve("plugin-exemplars-v1")
    val bundleV4 = root.resolve("plugin-menu-metadata-bundle-v4.bin")
    val bundleV3 = root.resolve("plugin-menu-metadata-bundle-v3.bin")
    val bundleV2 = root.resolve("plugin-menu-metadata-bundle-v2.bin")
    val bundleV1 = root.resolve("plugin-menu-metadata-bundle-v1.bin")
    val graphCurrent = root.resolve(PluginVanillaGraphCache.DefaultPath.getFileName.toString)
    val graphV12 = root.resolve("plugin-vanilla-graph-v12.bin")
    val graphV12Sidecar = root.resolve("plugin-vanilla-graph-tgis-v12.bin")
    val graphV12DisplaySidecar = root.resolve("plugin-vanilla-graph-display-snapshots-v12.bin")
    val graphV11 = root.resolve("plugin-vanilla-graph-v11.bin")
    val graphV11Sidecar = root.resolve("plugin-vanilla-graph-tgis-v11.bin")
    val graphV11DisplaySidecar = root.resolve("plugin-vanilla-graph-display-snapshots-v11.bin")
    val graphV10 = root.resolve("plugin-vanilla-graph-v10.bin")
    val graphV10Sidecar = root.resolve("plugin-vanilla-graph-tgis-v10.bin")
    val graphV10DisplaySidecar = root.resolve("plugin-vanilla-graph-display-snapshots-v10.bin")
    val graphV9 = root.resolve("plugin-vanilla-graph-v9.bin")
    val graphV9Sidecar = root.resolve("plugin-vanilla-graph-tgis-v9.bin")
    val graphV9DisplaySidecar = root.resolve("plugin-vanilla-graph-display-snapshots-v9.bin")
    val graphV8 = root.resolve("plugin-vanilla-graph-v8.bin")
    val graphV8Sidecar = root.resolve("plugin-vanilla-graph-tgis-v8.bin")
    val graphV8DisplaySidecar = root.resolve("plugin-vanilla-graph-display-snapshots-v8.bin")
    val graphV7 = root.resolve("plugin-vanilla-graph-v7.bin")
    val graphV7Sidecar = root.resolve("plugin-vanilla-graph-tgis-v7.bin")
    val graphV7DisplaySidecar = root.resolve("plugin-vanilla-graph-display-snapshots-v7.bin")
    val graphV5 = root.resolve("plugin-vanilla-graph-v5.bin")
    val graphV5Sidecar = root.resolve("plugin-vanilla-graph-tgis-v5.bin")
    val graphV4 = root.resolve("plugin-vanilla-graph-v4.bin")
    val graphV4Sidecar = root.resolve("plugin-vanilla-graph-tgis-v4.bin")
    val graphV3 = root.resolve("plugin-vanilla-graph-v3.bin")
    val graphV2 = root.resolve("plugin-vanilla-graph-v2.bin")
    val graphV1 = root.resolve("plugin-vanilla-graph-v1.bin")
    val treeSummaryCurrent = root.resolve(TreeEntrySummaryCache.DefaultPath.getFileName.toString)
    val treeSummaryV9 = root.resolve("tree-entry-summary-v9.bin")
    val treeSummaryV8 = root.resolve("tree-entry-summary-v8.bin")
    val treeSummaryV7 = root.resolve("tree-entry-summary-v7.bin")
    val treeSummaryV6 = root.resolve("tree-entry-summary-v6.bin")
    val treeSummaryV5 = root.resolve("tree-entry-summary-v5.bin")
    val treeSummaryV4 = root.resolve("tree-entry-summary-v4.bin")
    val treeSummaryV3 = root.resolve("tree-entry-summary-v3.bin")
    val treeSummaryV2 = root.resolve("tree-entry-summary-v2.bin")
    val treeSummaryV1 = root.resolve("tree-entry-summary-v1.bin")
    val displayResourceRoot = root.resolve(EntryDisplayResourceStore.DefaultRoot.getFileName.toString)
    val displayLocationRoot = root.resolve("entry-display-resource-locations-v1")
    val manifestRoot = root.resolve("manifest-cache")
    try
      Vector(legacyDirectoryRoot, legacyExemplarRoot, displayLocationRoot).foreach(Files.createDirectories(_))
      Files.write(legacyDirectoryRoot.resolve("old.bin"), Array[Byte](1))
      Files.write(legacyExemplarRoot.resolve("old.bin"), Array[Byte](2))
      Files.write(displayLocationRoot.resolve("old.bin"), Array[Byte](3))
      Vector(
        bundleV3,
        bundleV2,
        bundleV1,
        graphV12,
        graphV12Sidecar,
        graphV12DisplaySidecar,
        graphV11,
        graphV11Sidecar,
        graphV11DisplaySidecar,
        graphV10,
        graphV10Sidecar,
        graphV10DisplaySidecar,
        graphV9,
        graphV9Sidecar,
        graphV9DisplaySidecar,
        graphV8,
        graphV8Sidecar,
        graphV8DisplaySidecar,
        graphV7,
        graphV7Sidecar,
        graphV7DisplaySidecar,
        graphV5,
        graphV5Sidecar,
        graphV4,
        graphV4Sidecar,
        graphV3,
        graphV2,
        graphV1,
        treeSummaryV9,
        treeSummaryV8,
        treeSummaryV7,
        treeSummaryV6,
        treeSummaryV5,
        treeSummaryV4,
        treeSummaryV3,
        treeSummaryV2,
        treeSummaryV1
      )
        .foreach(path => Files.write(path, Array[Byte](3)))

      val maintenance =
        CacheMaintenance(
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          coreDirectoryCache = CoreDirectoryCache(root.resolve("core-directory-cache"), parallelism = 1),
          coreMenuIconCache = CoreMenuIconCache(root.resolve("core-menu-icons.bin")),
          coreExemplarCache = CoreExemplarMetadataCache(root.resolve("core-exemplar-cache"), parallelism = 1),
          manifestCache = PluginManifestCache(manifestRoot),
          metadataBundleCache = PluginMenuMetadataBundleCache(bundleV4),
          pluginVanillaGraphCache = PluginVanillaGraphCache(graphCurrent),
          buttonResourceCache = ButtonResourceCache(root.resolve("button-resources.bin")),
          startupMenuGraphCache = StartupMenuGraphCache(root.resolve("startup-graph-cache.bin")),
          treeEntrySummaryCache = TreeEntrySummaryCache(treeSummaryCurrent),
          entryDisplayResourceStore = EntryDisplayResourceStore(Vector.empty, displayResourceRoot),
          entryDisplayNameSearchStore = EntryDisplayNameSearchStore(Vector.empty, root.resolve("entry-display-name-search.bin")),
          entryRowSearchStore = EntryRowSearchStore(Vector.empty, root.resolve("entry-row-search.bin"))
        )
      assertCachePathsAreIsolated(maintenance, root)

      val skipped = maintenance.pruneObsoleteVersions()
      assertEquals(skipped.deletedCount, 0)
      assert(Files.exists(legacyDirectoryRoot))
      assert(Files.exists(legacyExemplarRoot))
      assert(Files.exists(bundleV3))
      assert(Files.exists(bundleV2))
      assert(Files.exists(bundleV1))
      assert(Files.exists(graphV12))
      assert(Files.exists(graphV12Sidecar))
      assert(Files.exists(graphV12DisplaySidecar))
      assert(Files.exists(graphV11))
      assert(Files.exists(graphV11Sidecar))
      assert(Files.exists(graphV11DisplaySidecar))
      assert(Files.exists(graphV10))
      assert(Files.exists(graphV10Sidecar))
      assert(Files.exists(graphV10DisplaySidecar))
      assert(Files.exists(graphV9))
      assert(Files.exists(graphV9Sidecar))
      assert(Files.exists(graphV9DisplaySidecar))
      assert(Files.exists(graphV8))
      assert(Files.exists(graphV8Sidecar))
      assert(Files.exists(graphV8DisplaySidecar))
      assert(Files.exists(graphV7))
      assert(Files.exists(graphV7Sidecar))
      assert(Files.exists(graphV7DisplaySidecar))
      assert(Files.exists(graphV5))
      assert(Files.exists(graphV5Sidecar))
      assert(Files.exists(graphV4))
      assert(Files.exists(graphV4Sidecar))
      assert(Files.exists(graphV3))
      assert(Files.exists(graphV2))
      assert(Files.exists(graphV1))
      assert(Files.exists(treeSummaryV9))
      assert(Files.exists(treeSummaryV8))
      assert(Files.exists(treeSummaryV7))
      assert(Files.exists(treeSummaryV6))
      assert(Files.exists(treeSummaryV5))
      assert(Files.exists(treeSummaryV4))
      assert(Files.exists(treeSummaryV3))
      assert(Files.exists(treeSummaryV2))
      assert(Files.exists(treeSummaryV1))
      assert(Files.exists(displayLocationRoot))

      Files.createDirectories(directoryRoot.resolve("shards"))
      Files.createDirectories(exemplarRoot.resolve("shards"))
      Files.createDirectories(displayResourceRoot.resolve("shards"))
      Files.write(directoryRoot.resolve("shards").resolve("00.bin"), Array[Byte](4))
      Files.write(exemplarRoot.resolve("shards").resolve("00.bin"), Array[Byte](5))
      Files.write(displayResourceRoot.resolve("shards").resolve("00.bin"), Array[Byte](6))
      Files.write(bundleV4, Array[Byte](6))
      Files.write(graphCurrent, Array[Byte](7))
      Files.write(treeSummaryCurrent, Array[Byte](8))

      val pruned = maintenance.pruneObsoleteVersions()
      assertEquals(
        pruned.deleted.toSet,
        Set(
          legacyDirectoryRoot,
          legacyExemplarRoot,
          bundleV3,
          bundleV2,
          bundleV1,
          graphV12,
          graphV12Sidecar,
          graphV12DisplaySidecar,
          graphV11,
          graphV11Sidecar,
          graphV11DisplaySidecar,
          graphV10,
          graphV10Sidecar,
          graphV10DisplaySidecar,
          graphV9,
          graphV9Sidecar,
          graphV9DisplaySidecar,
          graphV8,
          graphV8Sidecar,
          graphV8DisplaySidecar,
          graphV7,
          graphV7Sidecar,
          graphV7DisplaySidecar,
          graphV5,
          graphV5Sidecar,
          graphV4,
          graphV4Sidecar,
          graphV3,
          graphV2,
          graphV1,
          treeSummaryV9,
          treeSummaryV8,
          treeSummaryV7,
          treeSummaryV6,
          treeSummaryV5,
          treeSummaryV4,
          treeSummaryV3,
          treeSummaryV2,
          treeSummaryV1,
          displayLocationRoot
        )
      )
      assert(!Files.exists(legacyDirectoryRoot))
      assert(!Files.exists(legacyExemplarRoot))
      assert(!Files.exists(bundleV3))
      assert(!Files.exists(bundleV2))
      assert(!Files.exists(bundleV1))
      assert(!Files.exists(graphV12))
      assert(!Files.exists(graphV12Sidecar))
      assert(!Files.exists(graphV12DisplaySidecar))
      assert(!Files.exists(graphV11))
      assert(!Files.exists(graphV11Sidecar))
      assert(!Files.exists(graphV11DisplaySidecar))
      assert(!Files.exists(graphV10))
      assert(!Files.exists(graphV10Sidecar))
      assert(!Files.exists(graphV10DisplaySidecar))
      assert(!Files.exists(graphV9))
      assert(!Files.exists(graphV9Sidecar))
      assert(!Files.exists(graphV9DisplaySidecar))
      assert(!Files.exists(graphV8))
      assert(!Files.exists(graphV8Sidecar))
      assert(!Files.exists(graphV8DisplaySidecar))
      assert(!Files.exists(graphV7))
      assert(!Files.exists(graphV7Sidecar))
      assert(!Files.exists(graphV7DisplaySidecar))
      assert(!Files.exists(graphV5))
      assert(!Files.exists(graphV5Sidecar))
      assert(!Files.exists(graphV4))
      assert(!Files.exists(graphV4Sidecar))
      assert(!Files.exists(graphV3))
      assert(!Files.exists(graphV2))
      assert(!Files.exists(graphV1))
      assert(!Files.exists(treeSummaryV9))
      assert(!Files.exists(treeSummaryV8))
      assert(!Files.exists(treeSummaryV7))
      assert(!Files.exists(treeSummaryV6))
      assert(!Files.exists(treeSummaryV5))
      assert(!Files.exists(treeSummaryV4))
      assert(!Files.exists(treeSummaryV3))
      assert(!Files.exists(treeSummaryV2))
      assert(!Files.exists(treeSummaryV1))
      assert(!Files.exists(displayLocationRoot))
      assert(Files.exists(directoryRoot))
      assert(Files.exists(exemplarRoot))
      assert(Files.exists(displayResourceRoot))
      assert(Files.exists(bundleV4))
      assert(Files.exists(graphCurrent))
      assert(Files.exists(treeSummaryCurrent))
    finally
      deleteTree(root)
  }

  test("cache maintenance prunes stale temporary plugin manifest profiles") {
    val root = Files.createTempDirectory("sc4-menu-cache-prune-manifest")
    val stalePluginRoot = Files.createTempDirectory("sc4-post-export-refresh")
    val activePluginRoot = Files.createTempDirectory("sc4-post-export-refresh")
    val manifestCache = PluginManifestCache(root.resolve("manifest-cache"))
    try
      val stalePath = manifestCache.pathFor(stalePluginRoot, includeDisabled = true)
      val activePath = manifestCache.pathFor(activePluginRoot, includeDisabled = true)
      assertEquals(manifestCache.save(stalePluginRoot, includeDisabled = true, Vector.empty), Right(()))
      assertEquals(manifestCache.save(activePluginRoot, includeDisabled = true, Vector.empty), Right(()))
      Files.delete(stalePluginRoot)

      val maintenance =
        CacheMaintenance(
          directoryCache = PluginDirectoryCache(root.resolve("directory-cache"), parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(root.resolve("exemplar-cache"), parallelism = 1),
          coreDirectoryCache = CoreDirectoryCache(root.resolve("core-directory-cache"), parallelism = 1),
          coreMenuIconCache = CoreMenuIconCache(root.resolve("core-menu-icons.bin")),
          coreExemplarCache = CoreExemplarMetadataCache(root.resolve("core-exemplar-cache"), parallelism = 1),
          manifestCache = manifestCache,
          metadataBundleCache = PluginMenuMetadataBundleCache(root.resolve("bundle-cache.bin")),
          pluginVanillaGraphCache = PluginVanillaGraphCache(root.resolve("plugin-vanilla-graph-cache.bin")),
          buttonResourceCache = ButtonResourceCache(root.resolve("button-resources.bin")),
          startupMenuGraphCache = StartupMenuGraphCache(root.resolve("startup-graph-cache.bin")),
          treeEntrySummaryCache = TreeEntrySummaryCache(root.resolve("tree-entry-summary.bin")),
          entryDisplayResourceStore = EntryDisplayResourceStore(Vector.empty, root.resolve("entry-display-resources")),
          entryDisplayNameSearchStore = EntryDisplayNameSearchStore(Vector.empty, root.resolve("entry-display-name-search.bin")),
          entryRowSearchStore = EntryRowSearchStore(Vector.empty, root.resolve("entry-row-search.bin"))
        )
      assertCachePathsAreIsolated(maintenance, root)
      val pruned = maintenance.pruneObsoleteVersions()

      assertEquals(pruned.deleted.map(_.toAbsolutePath.normalize()), Vector(stalePath.toAbsolutePath.normalize()))
      assert(!Files.exists(stalePath))
      assert(Files.exists(activePath))
    finally
      deleteTree(root)
      deleteTree(activePluginRoot)
      deleteTree(stalePluginRoot)
  }

  private def assertCachePathsAreIsolated(maintenance: CacheMaintenance, root: Path): Unit =
    val normalizedRoot = root.toAbsolutePath.normalize()
    val outsidePaths =
      maintenance
        .status()
        .productIterator
        .collect { case layer: CacheLayerStatus => layer.path.toAbsolutePath.normalize() }
        .filterNot(_.startsWith(normalizedRoot))
        .toVector
    assert(outsidePaths.isEmpty, s"Cache-maintenance test paths escaped the temporary root: ${outsidePaths.mkString(", ")}")

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally paths.close()

  private def writeExemplarPackage(path: Path, exemplarTgi: TgiKey, name: String): Unit =
    DbpfPackageWriter
      .write(
        path,
        Vector(
          DbpfWritableEntry.LText(DbpfLTextResource(TgiKey(TgiKey.LTextType, 0x12345678, 0x90abcdef), "Text")),
          DbpfWritableEntry.Exemplar(
            DbpfExemplarResource(
              entryTgi = exemplarTgi,
              parent = TgiKey.DbdfDirectory,
              isCohort = false,
              properties = Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, name))
            )
          )
        )
      )
      .fold(fail(_), _ => ())

  private def writeSubmenuButtonPackage(
      path: Path,
      nameTgi: TgiKey,
      descriptionTgi: TgiKey,
      iconTgi: TgiKey
  ): Unit =
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x0825d627)
    DbpfPackageWriter
      .write(
        path,
        Vector(
          DbpfWritableEntry.Exemplar(
            DbpfExemplarResource(
              entryTgi = buttonTgi,
              parent = TgiKey(0, 0, 0),
              isCohort = false,
              properties = Vector(
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarType, ExemplarTypes.MiscCatalog),
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, 1),
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonId, 0x0825d627),
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemSubmenuParentId, 3),
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, 0x0825d627),
                DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.UserVisibleNameKey, Vector(nameTgi.tid, nameTgi.gid, nameTgi.iid)),
                DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.ItemDescriptionKey, Vector(descriptionTgi.tid, descriptionTgi.gid, descriptionTgi.iid))
              )
            )
          ),
          DbpfWritableEntry.LText(DbpfLTextResource(nameTgi, "SimFox Trees")),
          DbpfWritableEntry.LText(DbpfLTextResource(descriptionTgi, "Click to open submenu.")),
          DbpfWritableEntry.Png(DbpfPngResource(iconTgi, onePixelPng()))
        )
      )
      .fold(fail(_), _ => ())

  private def onePixelPng(): Array[Byte] =
    val image = BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB)
    image.setRGB(0, 0, 0xff44aa77)
    val output = ByteArrayOutputStream()
    try
      ImageIO.write(image, "png", output)
      output.toByteArray
    finally output.close()

  private def spanDetail(spans: Vector[ch.jevans.sc4menu.perf.PerformanceSpan], label: String, key: String): Option[String] =
    spans.find(_.label == label).flatMap(_.details.find(_._1 == key).map(_._2))
end CacheMaintenanceSuite
