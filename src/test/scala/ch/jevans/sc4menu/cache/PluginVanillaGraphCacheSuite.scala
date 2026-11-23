package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{
  DisplaySnapshotCoverage,
  DisplaySnapshotRequest,
  PluginVanillaGraph,
  PluginVanillaGraphCache,
  PluginVanillaGraphCacheStatus
}
import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex, DbpfPackageIndexResult, DbpfPropertyValue, ExemplarPropertySnapshot, TgiIndex, TgiIndexSource}
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  CatalogLoadOrder,
  CatalogLotSize,
  FloraCycle,
  FloraCycleIndex,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuEntryIndex,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{Hex, ResourceKind, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginFile, PluginFileKind, PluginFileState, ScanDiagnostic}
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, FutureTask, TimeUnit, TimeoutException}
import scala.concurrent.duration.DurationInt

class PluginVanillaGraphCacheSuite extends munit.FunSuite:
  private def waitFor(latch: CountDownLatch): Unit =
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Timed out waiting for staged serialization")

  private def pauseSerialization(graph: PluginVanillaGraph, staged: CountDownLatch, release: CountDownLatch): PluginVanillaGraph =
    val source = graph.pluginTgiIndexSource
    graph.copy(pluginTgiIndexSource = new TgiIndexSource:
      override def summary =
        staged.countDown()
        if !release.await(5, TimeUnit.SECONDS) then throw IllegalStateException("Timed out releasing serialization")
        source.summary
      override def lookup = source.lookup
      override def materialize() = source.materialize()
    )

  test("incomplete source graph is withheld before sidecar serialization and preserves complete records") {
    val root = Files.createTempDirectory("graph-incomplete-source")
    try
      val sample = sampleGraph(root, 100, 200)
      val cache = PluginVanillaGraphCache(root.resolve("graph.bin"))
      def save(graph: PluginVanillaGraph) = cache.save(Vector(sample.packageIndex.file), true,
        Vector(sample.coreFile), Vector(sample.localeFile), graph)
      assertEquals(save(sample.graph), Right(true))
      val paths = Vector(cache.cachePath, PluginVanillaGraphCache.tgiSidecarPath(cache.cachePath), PluginVanillaGraphCache.displaySnapshotSidecarPath(cache.cachePath))
      val before = paths.map(path => Files.readAllBytes(path).toVector)
      val failed = sample.graph.copy(diagnostics = Vector(ScanDiagnostic(Some(sample.coreFile.path),
        DiagnosticSeverity.Warning, "core exemplar failed", ch.jevans.sc4menu.scan.DiagnosticCode.DbpfDecodeFailed)))
      assertEquals(save(failed), Right(false))
      assertEquals(paths.map(path => Files.readAllBytes(path).toVector), before)
    finally deleteTree(root)
  }

  test("overlapping saves through separate instances keep their staging files independent") {
    val root = Files.createTempDirectory("graph-overlapping-save")
    val path = root.resolve("graph.bin")
    val sample = sampleGraph(root, 100, 200)
    val staged = CountDownLatch(1)
    val release = CountDownLatch(1)
    val firstGraph = pauseSerialization(sample.graph, staged, release)
    val first = FutureTask[Either[String, Boolean]](() => PluginVanillaGraphCache(path).save(
      Vector(sample.packageIndex.file), true, Vector(sample.coreFile), Vector(sample.localeFile), firstGraph))
    val worker = Thread(first)
    try
      worker.start()
      waitFor(staged)
      val secondGraph = sample.graph.copy(diagnostics = Vector.empty)
      assertEquals(PluginVanillaGraphCache(path).save(Vector(sample.packageIndex.file), true,
        Vector(sample.coreFile), Vector(sample.localeFile), secondGraph), Right(true))
      release.countDown()
      assertEquals(first.get(5, TimeUnit.SECONDS), Right(true))
      val loaded = PluginVanillaGraphCache(path).load(Vector(sample.packageIndex.file), true,
        Vector(sample.coreFile), Vector(sample.localeFile), DisplaySnapshotRequest.All)
      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
      assertEquals(loaded.graph.get.diagnostics, sample.graph.diagnostics)
      assertEquals(loaded.graph.get.displaySnapshotsByTgi, sample.graph.displaySnapshotsByTgi)
    finally
      release.countDown()
      worker.join(5000)
      deleteTree(root)
  }

  test("corruption cleanup invalidates a save staged before cleanup") {
    val root = Files.createTempDirectory("graph-corruption-save")
    val path = root.resolve("graph.bin")
    val sample = sampleGraph(root, 100, 200)
    val staged = CountDownLatch(1)
    val release = CountDownLatch(1)
    val first = FutureTask[Either[String, Boolean]](() => PluginVanillaGraphCache(path).save(
      Vector(sample.packageIndex.file), true, Vector(sample.coreFile), Vector(sample.localeFile),
      pauseSerialization(sample.graph, staged, release)))
    val worker = Thread(first)
    try
      worker.start()
      waitFor(staged)
      Files.write(path, Array[Byte](1, 2, 3))
      val cache = PluginVanillaGraphCache(path)
      assertEquals(cache.load(Vector(sample.packageIndex.file), true, Vector(sample.coreFile),
        Vector(sample.localeFile)).status, PluginVanillaGraphCacheStatus.Corrupt)
      release.countDown()
      assert(first.get(5, TimeUnit.SECONDS).isLeft)
      assert(!Files.exists(path))
    finally
      release.countDown()
      worker.join(5000)
      deleteTree(root)
  }

  test("failed sidecar replacement cannot leave the old main graph as a successful hit") {
    val root = Files.createTempDirectory("graph-partial-publication")
    val path = root.resolve("graph.bin")
    val sample = sampleGraph(root, 100, 200)
    val cache = PluginVanillaGraphCache(path)
    def save() = cache.save(Vector(sample.packageIndex.file), true, Vector(sample.coreFile), Vector(sample.localeFile), sample.graph)
    try
      assertEquals(save(), Right(true))
      val displayPath = PluginVanillaGraphCache.displaySnapshotSidecarPath(path)
      Files.delete(displayPath)
      Files.createDirectory(displayPath)
      Files.write(displayPath.resolve("prevent-replacement"), Array[Byte](1))
      assert(save().isLeft)
      assertEquals(cache.load(Vector(sample.packageIndex.file), true, Vector(sample.coreFile),
        Vector(sample.localeFile)).status, PluginVanillaGraphCacheStatus.Missing)
    finally deleteTree(root)
  }

  test("load waits through the publication gap while other destinations remain available") {
    val root = Files.createTempDirectory("graph-load-publication")
    val path = root.resolve("graph.bin")
    val other = root.resolve("other.bin")
    val sample = sampleGraph(root, 100, 200)
    val gap = CountDownLatch(1)
    val release = CountDownLatch(1)
    val readStarted = CountDownLatch(1)
    def save(at: Path) = PluginVanillaGraphCache(at).save(Vector(sample.packageIndex.file), true,
      Vector(sample.coreFile), Vector(sample.localeFile), sample.graph)
    def load(at: Path) = PluginVanillaGraphCache(at).load(Vector(sample.packageIndex.file), true,
      Vector(sample.coreFile), Vector(sample.localeFile))
    val publisher = FutureTask[Unit](() => GraphCachePublication.withOwnership(path) {
      val backup = root.resolve("main-staged.bin")
      Files.move(path, backup)
      gap.countDown()
      try
        if !release.await(5, TimeUnit.SECONDS) then throw IllegalStateException("Publication release timed out")
      finally Files.move(backup, path)
    })
    val reader = FutureTask[PluginVanillaGraphCacheLoad](() => {
      readStarted.countDown()
      load(root.resolve("./graph.bin"))
    })
    val publishThread = Thread(publisher)
    val readThread = Thread(reader)
    try
      assertEquals(save(path), Right(true))
      assertEquals(save(other), Right(true))
      publishThread.start()
      waitFor(gap)
      readThread.start()
      waitFor(readStarted)
      intercept[TimeoutException](reader.get(100, TimeUnit.MILLISECONDS))
      assertEquals(load(other).status, PluginVanillaGraphCacheStatus.Hit)
      release.countDown()
      publisher.get(5, TimeUnit.SECONDS)
      assertEquals(reader.get(5, TimeUnit.SECONDS).status, PluginVanillaGraphCacheStatus.Hit)
    finally
      release.countDown()
      publishThread.join(5000)
      readThread.join(5000)
      deleteTree(root)
  }

  test("old lazy lookup survives replacement and clear without reading a newer sidecar") {
    val root = Files.createTempDirectory("graph-preserve-reader")
    val path = root.resolve("graph.bin")
    val sample = sampleGraph(root, 100, 200)
    val cache = PluginVanillaGraphCache(path)
    def save(graph: PluginVanillaGraph) = cache.save(Vector(sample.packageIndex.file), true,
      Vector(sample.coreFile), Vector(sample.localeFile), graph)
    def load() = cache.load(Vector(sample.packageIndex.file), true, Vector(sample.coreFile), Vector(sample.localeFile)).graph.get
    try
      assertEquals(save(sample.graph), Right(true))
      val oldLookup = load().pluginTgiIndexSource.lookup
      val extra = DbpfEntryRef(sample.entryTgi.copy(iid = 99), ResourceKind.Exemplar, "extra")
      val replacementPackage = sample.packageIndex.copy(index = DbpfIndex(extra +: sample.packageIndex.index.entries))
      val replacement = sample.graph.copy(pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.fromPackages(Vector(replacementPackage))))
      assertEquals(save(replacement), Right(true))
      val newLookup = load().pluginTgiIndexSource.lookup
      assertEquals(oldLookup.effectiveOccurrence(sample.entryTgi).map(_.entryOrdinal), Some(0))
      assertEquals(newLookup.effectiveOccurrence(sample.entryTgi).map(_.entryOrdinal), Some(1))
      cache.clear()
      assertEquals(newLookup.effectiveOccurrence(sample.entryTgi).map(_.entryOrdinal), Some(1))
      assertEquals(oldLookup.effectiveOccurrence(sample.entryTgi).map(_.entryOrdinal), Some(0))
      assert(!Files.exists(path))
    finally deleteTree(root)
  }

  test("clear invalidates serialization already in progress and removes its unique staging files") {
    val root = Files.createTempDirectory("graph-clear-staged-save")
    val path = root.resolve("graph.bin")
    val sample = sampleGraph(root, 100, 200)
    val staged = CountDownLatch(1)
    val release = CountDownLatch(1)
    val saving = FutureTask[Either[String, Boolean]](() => PluginVanillaGraphCache(path).save(
      Vector(sample.packageIndex.file), true, Vector(sample.coreFile), Vector(sample.localeFile),
      pauseSerialization(sample.graph, staged, release)))
    val worker = Thread(saving)
    try
      worker.start()
      waitFor(staged)
      PluginVanillaGraphCache(path).clear()
      release.countDown()
      assert(saving.get(5, TimeUnit.SECONDS).isLeft)
      val files = Files.list(root)
      try assertEquals(files.count(), 0L)
      finally files.close()
    finally
      release.countDown()
      worker.join(5000)
      deleteTree(root)
  }

  test("multi-megabyte display properties round-trip through main and targeted sidecar readers") {
    val root = Files.createTempDirectory("sc4-menu-graph-large-value")
    val cachePath = root.resolve("graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val value = "x" * (2 * 1024 * 1024)
      val snapshot = sample.graph.displaySnapshotsByTgi(sample.entryTgi).copy(
        properties = Map(0x1234 -> DbpfPropertyValue.Single(value))
      )
      val graph = sample.graph.copy(displaySnapshotsByTgi = Map(sample.entryTgi -> snapshot))
      val cache = PluginVanillaGraphCache(cachePath)
      val plugins = Vector(sample.packageIndex.file)
      val cores = Vector(sample.coreFile)
      val locales = Vector(sample.localeFile)
      assertEquals(cache.save(plugins, true, cores, locales, graph), Right(true))
      Vector(DisplaySnapshotRequest.All, DisplaySnapshotRequest.Targeted(Set(sample.entryTgi))).foreach { request =>
        val loaded = cache.load(plugins, true, cores, locales, request)
        assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
        assertEquals(loaded.graph.get.displaySnapshotsByTgi(sample.entryTgi), snapshot)
      }
    finally deleteTree(root)
  }

  test("rejects a final TGI bucket whose skipped payload exceeds the remaining file") {
    val root = Files.createTempDirectory("sc4-menu-graph-truncated-payload")
    val cachePath = root.resolve("graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val plugins = Vector(sample.packageIndex.file)
      val cores = Vector(sample.coreFile)
      val locales = Vector(sample.localeFile)
      val cache = PluginVanillaGraphCache(cachePath)
      assertEquals(cache.save(plugins, true, cores, locales, sample.graph), Right(true))
      val sidecar = PluginVanillaGraphCache.tgiSidecarPath(cachePath)
      val output = java.io.DataOutputStream(Files.newOutputStream(sidecar))
      try
        output.writeUTF(PluginVanillaGraphCache.TgiSidecarMagic)
        output.writeInt(PluginVanillaGraphCache.Version)
        CacheBinaryCodecs.writeString(output, PluginVanillaGraphCache.fingerprint(plugins, true, cores, locales))
        output.writeInt(1)
        output.writeInt(Int.MaxValue)
      finally output.close()
      val loaded = cache.load(plugins, true, cores, locales)
      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Corrupt)
      assertEquals(loaded.graph, None)
    finally deleteTree(root)
  }

  test("round-trips the derived plugin vanilla graph without metadata snapshots") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val cache = PluginVanillaGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = sample.graph
        ),
        Right(true)
      )

      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          displaySnapshotRequest = DisplaySnapshotRequest.All
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
      val graph = loaded.graph.get
      assertEquals(graph.pluginIndex.packages.map(_.file.relativePath.toString), Vector("sample.dat"))
      assertEquals(graph.pluginTgiIndexSource.lookup.effectiveOccurrence(sample.entryTgi).map(_.entryOrdinal), Some(0))
      assertEquals(graph.vanillaEntries.entries.map(_.targetTgi), Vector(sample.entryTgi))
      assertEquals(graph.lotBindingIndex.lotSizesByLotResourceKey.get(0xCAFE), Some(CatalogLotSize(2, 3)))
      assertEquals(graph.lotBindingIndex.invalidLotResourceKeys, Set(0xDEAD))
      assertEquals(graph.lotBindingIndex.effectiveBuildingLoadOrderByTgi, Map(sample.entryTgi -> CatalogLoadOrder(1, 0)))
      assertEquals(graph.lotBindingIndex.effectiveBuildingLoadOrderByLotResourceKey, Map(0xCAFE -> Map(sample.entryTgi.iid -> CatalogLoadOrder(1, 0))))
      assertEquals(graph.floraCycleIndex.cycleFor(sample.floraTgi).map(_.members), Some(Vector(sample.floraTgi, sample.relatedFloraTgi)))
      assertEquals(graph.nativeBuildingOrdering, NativeBuildingOrdering(1, 4))
      assertEquals(graph.nativeFloraOrdering.orderByTarget.get(sample.floraTgi), Some(7L))
      assertEquals(graph.displaySnapshotsByTgi.keySet, Set(sample.entryTgi))
      assertEquals(graph.displaySnapshotCoverage, DisplaySnapshotCoverage.All)
      assertEquals(graph.diagnostics.map(_.message), Vector("graph warning"))
      assertEquals(
        loaded.phaseTimings.map(_.label),
        Vector(
          "plugin vanilla graph: read plugin index",
          "plugin vanilla graph: read TGI summary",
          "plugin vanilla graph: read vanilla entries",
          "plugin vanilla graph: read lot bindings",
          "plugin vanilla graph: read flora cycles",
          "plugin vanilla graph: read native ordering",
          "plugin vanilla graph: read diagnostics",
          "plugin vanilla graph: read display snapshots"
        )
      )

      val analysis =
        PluginVanillaAnalysis.fromGraph(
          graph = graph,
          corePackageCount = 0,
          coreTgiIndex = TgiIndex.Empty,
          pluginFileCount = 1,
          elapsed = 5.millis,
          cachePhaseTimings = loaded.phaseTimings
      )
      assert(analysis.phaseTimings.exists(_.label == "plugin vanilla: graph cache hit"))
      assert(analysis.phaseTimings.exists(_.label == "plugin vanilla graph: read TGI summary"))
      assertEquals(analysis.vanillaEntries.entries.map(_.targetTgi), Vector(sample.entryTgi))
      assertEquals(analysis.pluginTgiIndex.effectiveOccurrence(sample.entryTgi).map(_.file.relativePath.toString), Some("sample.dat"))
      assertEquals(analysis.tgiIndex.effectiveOccurrence(sample.entryTgi).map(_.file.relativePath.toString), Some("sample.dat"))
    finally
      deleteTree(root)
  }

  test("can skip large display snapshot section on normal graph loads") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val cache = PluginVanillaGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = sample.graph
        ),
        Right(true)
      )

      Files.deleteIfExists(PluginVanillaGraphCache.displaySnapshotSidecarPath(cachePath))
      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile)
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
      assertEquals(loaded.graph.get.displaySnapshotsByTgi, Map.empty)
      assertEquals(loaded.graph.get.displaySnapshotCoverage, DisplaySnapshotCoverage.None)
      assertEquals(loaded.graph.get.vanillaEntries.entries.map(_.targetTgi), Vector(sample.entryTgi))
      assertEquals(spanDetail(loaded, "plugin vanilla graph: read display snapshots", "source"), Some("none"))
    finally
      deleteTree(root)
  }

  test("can load targeted display snapshots from the sidecar") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val extraTgi = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
      val missingTgi = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x00000001)
      val graph =
        sample.graph.copy(
          displaySnapshotsByTgi =
            sample.graph.displaySnapshotsByTgi +
              (extraTgi -> sample.graph.displaySnapshotsByTgi(sample.entryTgi).copy(entryTgi = extraTgi))
        )
      val cache = PluginVanillaGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = graph
        ),
        Right(true)
      )

      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          displaySnapshotRequest = DisplaySnapshotRequest.targeted(Set(missingTgi, sample.entryTgi))
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
      assertEquals(loaded.graph.get.displaySnapshotsByTgi.keySet, Set(sample.entryTgi))
      assertEquals(loaded.graph.get.displaySnapshotCoverage, DisplaySnapshotCoverage.Targeted(Set(missingTgi, sample.entryTgi)))
      assertEquals(spanDetail(loaded, "plugin vanilla graph: read display snapshots", "source"), Some("sidecar"))
      assertEquals(spanDetail(loaded, "plugin vanilla graph: read display snapshots", "bucketCount"), Some("65536"))
      assert(spanDetail(loaded, "plugin vanilla graph: read display snapshots", "bucketsRead").exists(_.toInt > 0))
    finally
      deleteTree(root)
  }

  test("targeted display snapshot sidecar skips earlier nonrequested snapshots in the same bucket") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val sameBucketEarlier =
        TgiKey(sample.entryTgi.tid, sample.entryTgi.gid, sample.entryTgi.iid - 0x00010000)
      val graph =
        sample.graph.copy(
          displaySnapshotsByTgi =
            sample.graph.displaySnapshotsByTgi +
              (sameBucketEarlier -> sample.graph.displaySnapshotsByTgi(sample.entryTgi).copy(entryTgi = sameBucketEarlier))
        )
      val cache = PluginVanillaGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = graph
        ),
        Right(true)
      )

      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          displaySnapshotRequest = DisplaySnapshotRequest.targeted(Set(sample.entryTgi))
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
      assertEquals(loaded.graph.get.displaySnapshotsByTgi.keySet, Set(sample.entryTgi))
      assertEquals(spanDetail(loaded, "plugin vanilla graph: read display snapshots", "source"), Some("sidecar"))
    finally
      deleteTree(root)
  }

  test("falls back to terminal display snapshots when the sidecar is missing") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val cache = PluginVanillaGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = sample.graph
        ),
        Right(true)
      )
      Files.deleteIfExists(PluginVanillaGraphCache.displaySnapshotSidecarPath(cachePath))

      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          displaySnapshotRequest = DisplaySnapshotRequest.targeted(Set(sample.entryTgi))
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
      assertEquals(loaded.graph.get.displaySnapshotsByTgi.keySet, Set(sample.entryTgi))
      assertEquals(loaded.graph.get.displaySnapshotCoverage, DisplaySnapshotCoverage.Targeted(Set(sample.entryTgi)))
      assertEquals(spanDetail(loaded, "plugin vanilla graph: read display snapshots", "source"), Some("main"))
    finally
      deleteTree(root)
  }

  test("falls back to terminal display snapshots and removes corrupt sidecars") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val cache = PluginVanillaGraphCache(cachePath)
      val sidecarPath = PluginVanillaGraphCache.displaySnapshotSidecarPath(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = sample.graph
        ),
        Right(true)
      )
      Files.write(sidecarPath, "not a display sidecar".getBytes(StandardCharsets.UTF_8))

      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          displaySnapshotRequest = DisplaySnapshotRequest.targeted(Set(sample.entryTgi))
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
      assertEquals(loaded.graph.get.displaySnapshotsByTgi.keySet, Set(sample.entryTgi))
      assertEquals(spanDetail(loaded, "plugin vanilla graph: read display snapshots", "source"), Some("main"))
      assert(!Files.exists(sidecarPath))
    finally
      deleteTree(root)
  }

  test("targeted TGI sidecar prefetch handles missing keys before later present keys in a bucket") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = multiTgiGraph(root)
      val cache = PluginVanillaGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = sample.graph
        ),
        Right(true)
      )

      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile)
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)
      val lookup = loaded.graph.get.pluginTgiIndexSource.lookup
      lookup.prefetch(Set(sample.missingBefore, sample.laterEntryTgi))

      assertEquals(lookup.occurrences(sample.missingBefore), Vector.empty)
      assertEquals(lookup.effectiveOccurrence(sample.laterEntryTgi).map(_.entryOrdinal), Some(1))
    finally
      deleteTree(root)
  }

  test("treats changed core or locale file metadata as stale without deleting the cache") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val original = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val changedCore = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 201)
      val cache = PluginVanillaGraphCache(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(original.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(original.coreFile),
          localeFiles = Vector(original.localeFile),
          graph = original.graph
        ),
        Right(true)
      )

      val loaded =
        cache.load(
          pluginFiles = Vector(changedCore.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(changedCore.coreFile),
          localeFiles = Vector(changedCore.localeFile)
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Mismatch)
      assert(loaded.graph.isEmpty)
      assert(Files.exists(cachePath))
    finally
      deleteTree(root)
  }

  test("removes corrupt plugin vanilla graph files") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      Files.write(cachePath, "not a graph".getBytes(StandardCharsets.UTF_8))
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)

      val loaded =
        PluginVanillaGraphCache(cachePath).load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile)
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Corrupt)
      assert(!Files.exists(cachePath))
    finally
      deleteTree(root)
  }

  test("rejects TGI sidecars truncated after a valid header") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val cache = PluginVanillaGraphCache(cachePath)
      val tgiSidecarPath = PluginVanillaGraphCache.tgiSidecarPath(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = sample.graph
        ),
        Right(true)
      )
      val completeSidecar = Files.readAllBytes(tgiSidecarPath)
      Files.write(tgiSidecarPath, completeSidecar.dropRight(1))

      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile)
        )

      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Corrupt)
      assert(loaded.graph.isEmpty)
      assert(!Files.exists(cachePath))
      assert(!Files.exists(tgiSidecarPath))
      assert(!Files.exists(PluginVanillaGraphCache.displaySnapshotSidecarPath(cachePath)))
    finally
      deleteTree(root)
  }

  test("clear removes graph sidecars") {
    val root = Files.createTempDirectory("sc4-menu-plugin-vanilla-graph")
    val cachePath = root.resolve("plugin-vanilla-graph.bin")
    try
      val sample = sampleGraph(root, pluginModifiedMillis = 100, coreModifiedMillis = 200)
      val cache = PluginVanillaGraphCache(cachePath)
      val tgiSidecarPath = PluginVanillaGraphCache.tgiSidecarPath(cachePath)
      val displaySidecarPath = PluginVanillaGraphCache.displaySnapshotSidecarPath(cachePath)

      assertEquals(
        cache.save(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile),
          graph = sample.graph
        ),
        Right(true)
      )
      assert(Files.exists(cachePath))
      assert(Files.exists(tgiSidecarPath))
      assert(Files.exists(displaySidecarPath))

      val loaded =
        cache.load(
          pluginFiles = Vector(sample.packageIndex.file),
          includeDisabled = true,
          coreFiles = Vector(sample.coreFile),
          localeFiles = Vector(sample.localeFile)
        )
      assertEquals(loaded.status, PluginVanillaGraphCacheStatus.Hit)

      cache.clear()

      assert(!Files.exists(cachePath))
      assert(!Files.exists(tgiSidecarPath))
      assert(!Files.exists(displaySidecarPath))
      assertEquals(loaded.graph.get.pluginTgiIndexSource.lookup.effectiveOccurrence(sample.entryTgi).map(_.entryOrdinal), Some(0))
    finally
      deleteTree(root)
  }

  private def sampleGraph(root: Path, pluginModifiedMillis: Long, coreModifiedMillis: Long): SampleGraph =
    val entryTgi = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val floraTgi = TgiKey(TgiKey.ExemplarType, 0xE83E0437, 0x11111111)
    val relatedFloraTgi = TgiKey(TgiKey.ExemplarType, 0xE83E0437, 0x11111112)
    val pluginFile =
      PluginFile(
        path = root.resolve("sample.dat").toAbsolutePath.normalize(),
        relativePath = Path.of("sample.dat"),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 1024,
        modifiedMillis = pluginModifiedMillis
      )
    val packageIndex =
      DbpfPackageIndex(
        pluginFile,
        DbpfIndex(Vector(DbpfEntryRef(entryTgi, ResourceKind.Exemplar, "building")))
      )
    val placement =
      VanillaMenuPlacement(
        menuId = Hex.u32(TopLevelMenuIds.Fire),
        menuLabel = "Fire",
        source = VanillaMenuPlacementSource.ItemSubmenuParentId,
        sourceValue = Hex.u32(TopLevelMenuIds.Fire),
        sourcePropertyId = Some(Sc4SubmenuProperties.ItemSubmenuParentId)
      )
    val entry =
      VanillaMenuEntry(
        parentId = placement.menuId,
        itemKind = PatchedItemKind.Building,
        placement = placement,
        targetTgi = entryTgi,
        sourcePath = pluginFile.path,
        sourceFile = pluginFile.relativePath,
        sourceState = pluginFile.state,
        sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId,
        displayProperties = Map(Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single("Sample Building")),
        entryOrdinal = 0
      )
    val diagnostic = ScanDiagnostic(Some(pluginFile.path), DiagnosticSeverity.Warning, "graph warning")
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = entryTgi,
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = entry.displayProperties,
        entryOrdinal = 0
      )
    val graph =
      PluginVanillaGraph(
        pluginIndex = DbpfPackageIndexResult(Vector(packageIndex), Vector.empty),
        pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.fromPackages(Vector(packageIndex))),
        vanillaEntries = VanillaMenuEntryIndex(Vector(entry), Vector.empty, Vector.empty, Vector.empty),
        lotBindingIndex = CatalogLotBindingIndex(
          buildingIidsByLotResourceKey = Map(0xCAFE -> Set(entryTgi.iid)),
          lotSizesByLotResourceKey = Map(0xCAFE -> CatalogLotSize(2, 3)),
          effectiveBuildingIidsByLotResourceKey = Map(0xCAFE -> Set(entryTgi.iid)),
          invalidLotResourceKeys = Set(0xDEAD),
          effectiveBuildingLoadOrderByTgi = Map(entryTgi -> CatalogLoadOrder(1, 0)),
          effectiveBuildingLoadOrderByLotResourceKey = Map(0xCAFE -> Map(entryTgi.iid -> CatalogLoadOrder(1, 0)))
        ),
        floraCycleIndex = FloraCycleIndex.fromCycles(Vector(FloraCycle(floraTgi, Vector(floraTgi, relatedFloraTgi)))),
        nativeBuildingOrdering = NativeBuildingOrdering(1, 4),
        nativeFloraOrdering = NativeFloraOrdering(Map(floraTgi -> 7L)),
        diagnostics = Vector(diagnostic),
        displaySnapshotsByTgi = Map(entryTgi -> snapshot)
      )
    val coreFile =
      PluginFile(
        path = root.resolve("SimCity_1.dat").toAbsolutePath.normalize(),
        relativePath = Path.of("SimCity_1.dat"),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 2048,
        modifiedMillis = coreModifiedMillis
      )
    val localeFile =
      PluginFile(
        path = root.resolve("SimCityLocale.dat").toAbsolutePath.normalize(),
        relativePath = Path.of("SimCityLocale.dat"),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 256,
        modifiedMillis = 300
      )
    SampleGraph(packageIndex, coreFile, localeFile, graph, entryTgi, floraTgi, relatedFloraTgi)

  private def multiTgiGraph(root: Path): MultiTgiGraph =
    val earlyEntryTgi = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x00020000)
    val laterEntryTgi = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x00030000)
    val missingBefore = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x00010000)
    val pluginFile =
      PluginFile(
        path = root.resolve("multi.dat").toAbsolutePath.normalize(),
        relativePath = Path.of("multi.dat"),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 1024,
        modifiedMillis = 100
      )
    val packageIndex =
      DbpfPackageIndex(
        pluginFile,
        DbpfIndex(
          Vector(
            DbpfEntryRef(earlyEntryTgi, ResourceKind.Exemplar, "early"),
            DbpfEntryRef(laterEntryTgi, ResourceKind.Exemplar, "later")
          )
        )
      )
    val graph =
      PluginVanillaGraph(
        pluginIndex = DbpfPackageIndexResult(Vector(packageIndex), Vector.empty),
        pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.fromPackages(Vector(packageIndex))),
        vanillaEntries = VanillaMenuEntryIndex.Empty,
        lotBindingIndex = CatalogLotBindingIndex.Empty,
        floraCycleIndex = FloraCycleIndex.Empty,
        nativeBuildingOrdering = NativeBuildingOrdering.Empty,
        nativeFloraOrdering = NativeFloraOrdering.Empty,
        diagnostics = Vector.empty,
        displaySnapshotsByTgi = Map.empty
      )
    val coreFile =
      PluginFile(
        path = root.resolve("SimCity_1.dat").toAbsolutePath.normalize(),
        relativePath = Path.of("SimCity_1.dat"),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 2048,
        modifiedMillis = 200
      )
    val localeFile =
      PluginFile(
        path = root.resolve("SimCityLocale.dat").toAbsolutePath.normalize(),
        relativePath = Path.of("SimCityLocale.dat"),
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 256,
        modifiedMillis = 300
      )
    MultiTgiGraph(packageIndex, coreFile, localeFile, graph, missingBefore, laterEntryTgi)

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally paths.close()

  private def spanDetail(load: ch.jevans.sc4menu.cache.PluginVanillaGraphCacheLoad, label: String, key: String): Option[String] =
    load.phaseTimings.find(_.label == label).flatMap(_.details.toMap.get(key))

  private final case class SampleGraph(
      packageIndex: DbpfPackageIndex,
      coreFile: PluginFile,
      localeFile: PluginFile,
      graph: PluginVanillaGraph,
      entryTgi: TgiKey,
      floraTgi: TgiKey,
      relatedFloraTgi: TgiKey
  )

  private final case class MultiTgiGraph(
      packageIndex: DbpfPackageIndex,
      coreFile: PluginFile,
      localeFile: PluginFile,
      graph: PluginVanillaGraph,
      missingBefore: TgiKey,
      laterEntryTgi: TgiKey
  )
end PluginVanillaGraphCacheSuite
