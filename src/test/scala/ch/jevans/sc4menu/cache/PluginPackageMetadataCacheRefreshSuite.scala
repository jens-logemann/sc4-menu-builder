package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{
  PluginDirectoryCache,
  PluginDirectoryCacheStore,
  PluginExemplarMetadataCache,
  PluginPackageMetadataCacheRefresh
}
import ch.jevans.sc4menu.dbpf.{
  DbpfExemplarResource,
  DbpfIndexReader,
  DbpfLTextResource,
  DbpfPackageWriter,
  ExemplarProperties,
  DbpfWritableEntry,
  DbpfWritableProperty
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Path}

class PluginPackageMetadataCacheRefreshSuite extends munit.FunSuite:
  test("combined DBPF reader matches separate directory and exemplar reads") {
    val root = Files.createTempDirectory("sc4-menu-combined-reader")
    val packagePath = root.resolve("sample.dat")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    try
      writeExemplarPackage(packagePath, exemplarTgi, "Combined Reader")

      val directory = DbpfIndexReader.readIndexProfiled(packagePath).fold(diagnostic => fail(diagnostic.message), identity)
      val exemplars =
        DbpfIndexReader
          .readExemplarSnapshotsProfiled(packagePath, Set(Sc4SubmenuProperties.ExemplarName))
          .fold(diagnostic => fail(diagnostic.message), identity)
      val combined =
        DbpfIndexReader
          .readPackageMetadataProfiled(packagePath, Set(Sc4SubmenuProperties.ExemplarName))
          .fold(diagnostic => fail(diagnostic.message), identity)

      assertEquals(combined.index.entries.map(entry => entry.tgi -> entry.kind), directory.index.entries.map(entry => entry.tgi -> entry.kind))
      assert(combined.index.entries.forall(_.label.isEmpty))
      assertEquals(combined.entryCount, directory.entryCount)
      assertEquals(combined.snapshots, exemplars.snapshots)
      assertEquals(combined.candidateCount, exemplars.candidateCount)
      assertEquals(combined.snapshots.head.entryOrdinal, 1)
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("combined reader keeps only requested exemplar properties while iterating source properties") {
    val root = Files.createTempDirectory("sc4-menu-combined-reader-filter")
    val packagePath = root.resolve("sample.dat")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val interesting =
      Set(
        Sc4SubmenuProperties.ExemplarName,
        Sc4SubmenuProperties.OccupantGroups,
        Sc4SubmenuProperties.LotObjectPropertyFirst
      )
    try
      DbpfPackageWriter
        .write(
          packagePath,
          Vector(
            DbpfWritableEntry.Exemplar(
              DbpfExemplarResource(
                entryTgi = exemplarTgi,
                parent = TgiKey.DbdfDirectory,
                isCohort = false,
                properties = Vector(
                  DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, "Filtered Reader"),
                  DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.OccupantGroups, Vector(0x00001502, 0x00001503)),
                  DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.LotObjectPropertyFirst, Vector(0x00000001, 0x00000002)),
                  DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, 1234)
                )
              )
            )
          )
        )
        .fold(fail(_), _ => ())

      val separate =
        DbpfIndexReader
          .readExemplarSnapshotsProfiled(packagePath, interesting)
          .fold(diagnostic => fail(diagnostic.message), identity)
      val combined =
        DbpfIndexReader
          .readPackageMetadataProfiled(packagePath, interesting)
          .fold(diagnostic => fail(diagnostic.message), identity)

      assertEquals(combined.snapshots, separate.snapshots)
      val snapshot = combined.snapshots.head
      assertEquals(snapshot.properties.keySet, interesting)
      assertEquals(ExemplarProperties.first(snapshot, Sc4SubmenuProperties.ExemplarName), Some("Filtered Reader"))
      assertEquals(ExemplarProperties.u32Values(snapshot, Sc4SubmenuProperties.OccupantGroups), Vector(0x00001502, 0x00001503))
      assertEquals(ExemplarProperties.u32Values(snapshot, Sc4SubmenuProperties.LotObjectPropertyFirst), Vector(0x00000001, 0x00000002))
      assert(!snapshot.hasProperty(Sc4SubmenuProperties.ItemOrder))
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("combined reader preserves DBPF entry order when physical exemplar offsets differ") {
    val root = Files.createTempDirectory("sc4-menu-combined-reader-offset-order")
    val packagePath = root.resolve("sample.dat")
    val firstTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000001)
    val secondTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000002)
    try
      DbpfPackageWriter
        .write(
          packagePath,
          Vector(
            exemplarEntry(firstTgi, "First"),
            exemplarEntry(secondTgi, "Second")
          )
        )
        .fold(fail(_), _ => ())
      reverseDbpfIndexEntries(packagePath)

      val separate =
        DbpfIndexReader
          .readExemplarSnapshotsProfiled(packagePath, Set(Sc4SubmenuProperties.ExemplarName))
          .fold(diagnostic => fail(diagnostic.message), identity)
      val combined =
        DbpfIndexReader
          .readPackageMetadataProfiled(packagePath, Set(Sc4SubmenuProperties.ExemplarName))
          .fold(diagnostic => fail(diagnostic.message), identity)

      assertEquals(combined.index.entries.map(_.tgi), Vector(secondTgi, firstTgi))
      assertEquals(combined.snapshots, separate.snapshots)
      assertEquals(
        combined.snapshots.flatMap(snapshot => ExemplarProperties.first(snapshot, Sc4SubmenuProperties.ExemplarName)),
        Vector("Second", "First")
      )
      assertEquals(combined.snapshots.map(_.entryOrdinal), Vector(0, 1))
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("cold package refresh writes directory and exemplar caches from one DBPF read") {
    val root = Files.createTempDirectory("sc4-menu-combined-cache")
    val directoryRoot = root.resolve("directory")
    val exemplarRoot = root.resolve("exemplars")
    val packagePath = root.resolve("sample.dat")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    try
      writeExemplarPackage(packagePath, exemplarTgi, "One Pass")
      val file = pluginFile(packagePath)

      val first =
        PluginPackageMetadataCacheRefresh.refresh(
          files = Vector(file),
          includeDisabled = true,
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          parallelism = 1
        )

      assertEquals(first.directory.stats.cacheMisses, 1)
      assertEquals(first.directory.stats.parsedFiles, 1)
      assertEquals(first.exemplars.stats.cacheMisses, 1)
      assertEquals(first.exemplars.stats.parsedPackages, 1)
      assertEquals(first.exemplars.packageSnapshots.head._2.head.entryTgi, exemplarTgi)
      assertEquals(
        spanDetail(first.exemplars.stats.phaseTimings, "exemplar cache: miss reused directory DBPF read task time", "parsed"),
        Some("1")
      )
      assertEquals(
        spanDetail(first.exemplars.stats.phaseTimings, "exemplar cache: miss reused directory DBPF read task time", "additionalReads"),
        Some("0")
      )
      assertEquals(
        spanDetail(first.exemplars.stats.phaseTimings, "exemplar cache: miss exemplar content conversion task time", "candidateEntries"),
        Some("1")
      )
      assertEquals(
        spanDetail(first.exemplars.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "fastParserSnapshots"),
        Some("1")
      )
      assertEquals(
        spanDetail(first.exemplars.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "scdbpfFallbackSnapshots"),
        Some("0")
      )
      assertEquals(
        spanDetail(first.exemplars.stats.phaseTimings, "exemplar cache: miss exemplar property extraction task time", "snapshots"),
        Some("1")
      )
      assertEquals(
        spanDetail(first.exemplars.stats.phaseTimings, "exemplar cache: miss DBPF read task time", "parsed"),
        Some("0")
      )

      val second =
        PluginPackageMetadataCacheRefresh.refresh(
          files = Vector(file),
          includeDisabled = true,
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          parallelism = 1
        )

      assertEquals(second.directory.stats.cacheHits, 1)
      assertEquals(second.directory.stats.parsedFiles, 0)
      assertEquals(second.exemplars.stats.cacheHits, 1)
      assertEquals(second.exemplars.stats.parsedPackages, 0)
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("one-pass refresh does not create exemplar records for non-exemplar packages") {
    val root = Files.createTempDirectory("sc4-menu-combined-non-exemplar")
    val directoryRoot = root.resolve("directory")
    val exemplarRoot = root.resolve("exemplars")
    val packagePath = root.resolve("texts.dat")
    try
      DbpfPackageWriter
        .write(
          packagePath,
          Vector(DbpfWritableEntry.LText(DbpfLTextResource(TgiKey(TgiKey.LTextType, 0x12345678, 0x90abcdef), "Only text")))
        )
        .fold(fail(_), _ => ())
      val file = pluginFile(packagePath)

      val result =
        PluginPackageMetadataCacheRefresh.refresh(
          files = Vector(file),
          includeDisabled = true,
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          parallelism = 1
        )

      assertEquals(result.directory.stats.parsedFiles, 1)
      assertEquals(result.exemplars.stats.eligiblePackages, 0)
      assertEquals(result.exemplars.stats.cacheHits, 0)
      assertEquals(result.exemplars.stats.cacheMisses, 0)
      assertEquals(result.exemplars.stats.parsedPackages, 0)
      assertEquals(result.exemplars.packageSnapshots, Vector.empty)
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("one-pass refresh reports fast parser fallback reason details") {
    val root = Files.createTempDirectory("sc4-menu-combined-fallback-reasons")
    val directoryRoot = root.resolve("directory")
    val exemplarRoot = root.resolve("exemplars")
    val packagePath = root.resolve("sample.dat")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    try
      writeExemplarPackage(packagePath, exemplarTgi, "Fallback Reason")
      val file = pluginFile(packagePath)

      val result =
        PluginPackageMetadataCacheRefresh.refresh(
          files = Vector(file),
          includeDisabled = true,
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1, interestingProperties = Set.empty),
          parallelism = 1
        )

      assertEquals(
        spanDetail(result.exemplars.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "fastParserSnapshots"),
        Some("0")
      )
      assertEquals(
        spanDetail(result.exemplars.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "scdbpfFallbackSnapshots"),
        Some("1")
      )
      assertEquals(
        spanDetail(result.exemplars.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "fastParserFallback.emptyInterestingProperties"),
        Some("1")
      )
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("directory hit with exemplar miss still parses exemplar metadata") {
    val root = Files.createTempDirectory("sc4-menu-combined-exemplar-miss")
    val directoryRoot = root.resolve("directory")
    val exemplarRoot = root.resolve("exemplars")
    val packagePath = root.resolve("sample.dat")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    try
      writeExemplarPackage(packagePath, exemplarTgi, "Standalone")
      val file = pluginFile(packagePath)
      PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1)
        .refresh(Vector(file), includeDisabled = true)

      val result =
        PluginPackageMetadataCacheRefresh.refresh(
          files = Vector(file),
          includeDisabled = true,
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          parallelism = 1
        )

      assertEquals(result.directory.stats.cacheHits, 1)
      assertEquals(result.directory.stats.parsedFiles, 0)
      assertEquals(result.exemplars.stats.cacheMisses, 1)
      assertEquals(result.exemplars.stats.parsedPackages, 1)
      assertEquals(
        spanDetail(result.exemplars.stats.phaseTimings, "exemplar cache: miss DBPF read task time", "parsed"),
        Some("1")
      )
      assertEquals(result.exemplars.packageSnapshots.head._2.head.entryTgi, exemplarTgi)
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("directory miss with fresh exemplar cache preserves the exemplar hit") {
    val root = Files.createTempDirectory("sc4-menu-combined-exemplar-hit")
    val directoryRoot = root.resolve("directory")
    val exemplarRoot = root.resolve("exemplars")
    val packagePath = root.resolve("sample.dat")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    try
      writeExemplarPackage(packagePath, exemplarTgi, "Cached Exemplar")
      val file = pluginFile(packagePath)
      val index = DbpfIndexReader.readIndex(packagePath).fold(diagnostic => fail(diagnostic.message), identity)
      val snapshots =
        DbpfIndexReader
          .readExemplarSnapshots(packagePath, Set(Sc4SubmenuProperties.ExemplarName))
          .fold(diagnostic => fail(diagnostic.message), identity)
      val packageIndex = ch.jevans.sc4menu.dbpf.DbpfPackageIndex(file, index)
      PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1).refresh(Vector(packageIndex))

      val result =
        PluginPackageMetadataCacheRefresh.refresh(
          files = Vector(file),
          includeDisabled = true,
          directoryCache = PluginDirectoryCache(cacheRoot = directoryRoot, parallelism = 1),
          exemplarCache = PluginExemplarMetadataCache(cacheRoot = exemplarRoot, parallelism = 1),
          parallelism = 1
        )

      assertEquals(result.directory.stats.cacheMisses, 1)
      assertEquals(result.directory.stats.parsedFiles, 1)
      assertEquals(result.exemplars.stats.cacheHits, 1)
      assertEquals(result.exemplars.stats.cacheMisses, 0)
      assertEquals(result.exemplars.stats.parsedPackages, 0)
      assertEquals(result.exemplars.packageSnapshots.head._2, snapshots)
      assertEquals(
        spanDetail(result.exemplars.stats.phaseTimings, "exemplar cache: miss reused directory DBPF read task time", "parsed"),
        Some("0")
      )
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  for workers <- Vector(1, 4) do
    test(s"combined stale exemplar decode preserves healthy hits and reopened warm coverage with $workers workers") {
      val root = Files.createTempDirectory("sc4-combined-stale")
      try
        val changed = root.resolve("changed.dat")
        val healthy = root.resolve("healthy.dat")
        val changedTgi = TgiKey(TgiKey.ExemplarType, 1, 1)
        val healthyTgi = TgiKey(TgiKey.ExemplarType, 1, 2)
        writeExemplarPackage(changed, changedTgi, "Before")
        writeExemplarPackage(healthy, healthyTgi, "Healthy")
        val fresh = root.resolve("fresh.dat")
        var includeFresh = false
        def refresh() = PluginPackageMetadataCacheRefresh.refresh(
          Vector(pluginFile(changed), pluginFile(healthy)) ++ Option.when(includeFresh)(pluginFile(fresh)).toVector, true,
          PluginDirectoryCache(root.resolve("directory"), parallelism = workers),
          PluginExemplarMetadataCache(root.resolve("exemplars"), parallelism = workers), parallelism = workers)
        assertEquals(refresh().exemplars.stats.parsedPackages, 2)
        val oldSize = Files.size(changed)
        writeExemplarPackage(changed, changedTgi, "After metadata change with a longer name")
        assert(Files.size(changed) != oldSize)
        writeExemplarPackage(fresh, TgiKey(TgiKey.ExemplarType, 1, 3), "Fresh")
        includeFresh = true
        val result = refresh()
        assertEquals(result.directory.stats.cacheHits, 1)
        assertEquals(result.directory.stats.parsedFiles, 2)
        assertEquals(result.exemplars.stats.cacheHits, 1)
        assertEquals(result.exemplars.stats.cacheMisses, 2)
        assertEquals(result.exemplars.stats.staleOrUnreadableRecords, 1)
        assertEquals(result.exemplars.stats.parsedPackages, 2)
        assertEquals(result.exemplars.diagnostics, Vector.empty)
        val snapshots = result.exemplars.packageSnapshots.find(_._1.file.path == changed).get._2
        assertEquals(snapshots.flatMap(ExemplarProperties.first(_, Sc4SubmenuProperties.ExemplarName)),
          Vector("After metadata change with a longer name"))
        val spans = result.exemplars.stats.phaseTimings
        assertEquals(spanDetail(spans, "exemplar cache: miss reused directory DBPF read task time", "parsed"), Some("2"))
        assertEquals(spanDetail(spans, "exemplar cache: miss reused directory DBPF read task time", "additionalReads"), Some("0"))
        assertEquals(spanDetail(spans, "exemplar cache: miss DBPF read task time", "parsed"), Some("0"))
        assertEquals(spanDetail(spans, "exemplar cache: miss record staging", "records"), Some("2"))
        val warm = refresh()
        assertEquals(warm.directory.stats.cacheHits, 3)
        assertEquals(warm.exemplars.stats.cacheHits, 3)
        assertEquals(warm.exemplars.stats.parsedPackages, 0)
        assertEquals(warm.exemplars.stats.staleOrUnreadableRecords, 0)
        assertEquals(warm.exemplars.packageSnapshots.map(_._2), result.exemplars.packageSnapshots.map(_._2))
      finally PluginDirectoryCacheStore.deleteTree(root)
    }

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

  private def exemplarEntry(tgi: TgiKey, name: String): DbpfWritableEntry =
    DbpfWritableEntry.Exemplar(
      DbpfExemplarResource(
        entryTgi = tgi,
        parent = TgiKey.DbdfDirectory,
        isCohort = false,
        properties = Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, name))
      )
    )

  private def reverseDbpfIndexEntries(path: Path): Unit =
    val bytes = Files.readAllBytes(path)
    val header = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
    val entryCount = header.getInt(36)
    val indexOffset = header.getInt(40)
    val indexSize = header.getInt(44)
    assert(entryCount > 1, "fixture must contain multiple index entries")
    assert(indexSize >= entryCount * 20, "fixture index is smaller than its declared entry count")

    val entries =
      (0 until entryCount).map { index =>
        java.util.Arrays.copyOfRange(bytes, indexOffset + index * 20, indexOffset + (index + 1) * 20)
      }
    entries.reverse.zipWithIndex.foreach { case (entryBytes, index) =>
      System.arraycopy(entryBytes, 0, bytes, indexOffset + index * 20, 20)
    }
    Files.write(path, bytes)

  private def pluginFile(path: Path): PluginFile =
    PluginFile(
      path = path,
      relativePath = path.getFileName,
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = Files.size(path),
      modifiedMillis = Files.getLastModifiedTime(path).toMillis
    )

  private def spanDetail(spans: Vector[ch.jevans.sc4menu.perf.PerformanceSpan], label: String, key: String): Option[String] =
    spans.find(_.label == label).flatMap(_.details.find(_._1 == key).map(_._2))
end PluginPackageMetadataCacheRefreshSuite
