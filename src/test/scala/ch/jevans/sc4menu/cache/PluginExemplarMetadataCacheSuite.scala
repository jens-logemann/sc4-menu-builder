package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{PluginExemplarMetadataCache, PluginExemplarMetadataCacheRecord, PluginExemplarMetadataCacheStore}
import ch.jevans.sc4menu.dbpf.{
  DbpfEntryRef,
  DbpfExemplarResource,
  DbpfIndex,
  DbpfIndexReader,
  DbpfPackageIndex,
  DbpfPackageWriter,
  DbpfPropertyValue,
  DbpfWritableEntry,
  DbpfWritableProperty,
  ExemplarPropertySnapshot
}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}
import java.nio.charset.StandardCharsets
import java.security.MessageDigest

class PluginExemplarMetadataCacheSuite extends munit.FunSuite:
  test("round-trips cached exemplar menu metadata") {
    val root = Files.createTempDirectory("sc4-menu-exemplar-cache")
    val file = pluginFile(root.resolve("sample.sc4lot"), sizeBytes = 123L, modifiedMillis = 456L)
    val recordPath = root.resolve("record.bin")
    try
      val snapshot =
        ExemplarPropertySnapshot(
          entryTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222),
          isCohort = false,
          parent = TgiKey.DbdfDirectory,
          properties = Map(
            Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single("Sample Fire Station"),
            Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x00001502", "0x00001A00"))
          )
        )
      val record = PluginExemplarMetadataCacheRecord.fromSnapshots(
        ch.jevans.sc4menu.dbpf.DbpfPackageIndex(file, ch.jevans.sc4menu.dbpf.DbpfIndex(Vector.empty)),
        Vector(snapshot)
      )

      PluginExemplarMetadataCacheStore.write(recordPath, record)
      val loaded = PluginExemplarMetadataCacheStore.read(recordPath)

      assertEquals(loaded, Right(record))
      assert(loaded.exists(_.isFreshFor(file)))
      assertEquals(loaded.toOption.get.snapshots, Vector(snapshot))
    finally
      Files.deleteIfExists(recordPath)
      Files.deleteIfExists(root)
  }

  test("detects stale exemplar metadata records") {
    val root = Files.createTempDirectory("sc4-menu-exemplar-cache-stale")
    val original = pluginFile(root.resolve("sample.sc4lot"), sizeBytes = 123L, modifiedMillis = 456L)
    val changed = original.copy(modifiedMillis = 789L)
    try
      val record = PluginExemplarMetadataCacheRecord(
        absolutePath = PluginExemplarMetadataCacheStore.absoluteKey(original.path),
        relativePath = original.relativePath.toString,
        kind = original.kind,
        state = original.state,
        sizeBytes = original.sizeBytes,
        modifiedMillis = original.modifiedMillis,
        snapshots = Vector.empty
      )

      assert(record.isFreshFor(original))
      assert(!record.isFreshFor(changed))
    finally
      Files.deleteIfExists(root)
  }

  test("keeps exemplar cache records fresh when the same file is scanned from a different root") {
    val root = Files.createTempDirectory("sc4-menu-exemplar-cache-relative")
    val original = pluginFile(root.resolve("sample.sc4lot"), sizeBytes = 123L, modifiedMillis = 456L)
    val nestedRelative = original.copy(relativePath = Path.of("nested/sample.sc4lot"))
    try
      val record = PluginExemplarMetadataCacheRecord(
        absolutePath = PluginExemplarMetadataCacheStore.absoluteKey(original.path),
        relativePath = original.relativePath.toString,
        kind = original.kind,
        state = original.state,
        sizeBytes = original.sizeBytes,
        modifiedMillis = original.modifiedMillis,
        snapshots = Vector.empty
      )

      assert(record.isFreshFor(nestedRelative))
    finally
      Files.deleteIfExists(root)
  }

  test("record keys include exemplar snapshot property semantics") {
    val path = Path.of("/plugins/sample.dat")
    val legacyBarePathKey =
      MessageDigest
        .getInstance("SHA-256")
        .digest(PluginExemplarMetadataCacheStore.absoluteKey(path).getBytes(StandardCharsets.UTF_8))
        .map(byte => f"${byte & 0xff}%02x")
        .mkString

    assertNotEquals(PluginExemplarMetadataCacheStore.recordKey(path), legacyBarePathKey)
  }

  test("deletes unreadable exemplar metadata records during refresh") {
    val root = Files.createTempDirectory("sc4-menu-exemplar-cache-corrupt")
    val cacheRoot = root.resolve("cache")
    val packagePath = root.resolve("broken.sc4lot")
    val file = pluginFile(packagePath, sizeBytes = 3L, modifiedMillis = 456L)
    val recordKey = PluginExemplarMetadataCacheStore.recordKey(packagePath)
    val recordPath = cacheRoot.resolve("shards").resolve(s"${recordKey.take(2)}.bin")
    try
      Files.write(packagePath, Array[Byte](1, 2, 3))
      Files.createDirectories(recordPath.getParent)
      Files.write(recordPath, Array[Byte](99, 98, 97))
      val packageIndex =
        DbpfPackageIndex(
          file,
          DbpfIndex(Vector(DbpfEntryRef(TgiKey(TgiKey.ExemplarType, 0, 1), ResourceKind.Exemplar, "Exemplar")))
        )

      val result = PluginExemplarMetadataCache(cacheRoot = cacheRoot, parallelism = 1).refresh(Vector(packageIndex))

      assertEquals(result.stats.staleOrUnreadableRecords, 1)
      assert(result.stats.phaseTimings.exists(_.label == "exemplar cache: packed shard load"))
      assert(result.stats.phaseTimings.exists(_.label == "exemplar cache: freshness lookup"))
      assert(result.diagnostics.nonEmpty)
      assert(!Files.exists(recordPath))
    finally
      Files.deleteIfExists(recordPath)
      Files.deleteIfExists(packagePath)
      PluginExemplarMetadataCacheStore.deleteTree(cacheRoot)
      PluginExemplarMetadataCacheStore.deleteTree(root)
  }

  test("records cold miss read, decode, staging, and checkpoint timings") {
    val root = Files.createTempDirectory("sc4-menu-exemplar-cache-timings")
    val cacheRoot = root.resolve("cache")
    val packagePath = root.resolve("sample.sc4lot")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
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
                properties = Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, "Timed Sample"))
              )
            )
          )
        )
        .fold(fail(_), _ => ())
      val file = pluginFile(packagePath, sizeBytes = Files.size(packagePath), modifiedMillis = Files.getLastModifiedTime(packagePath).toMillis)
      val index = DbpfIndexReader.readIndex(packagePath).fold(diagnostic => fail(diagnostic.message), identity)
      val packageIndex = DbpfPackageIndex(file, index)

      val result = PluginExemplarMetadataCache(cacheRoot = cacheRoot, parallelism = 1).refresh(Vector(packageIndex))

      assertEquals(result.stats.cacheMisses, 1)
      assertEquals(result.stats.parsedPackages, 1)
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss checkpoint planning", "misses"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss DBPF read task time", "parsed"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "candidateEntries"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "snapshots"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "fastParserSnapshots"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "scdbpfFallbackSnapshots"), Some("0"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar content conversion task time", "candidateEntries"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar property extraction task time", "snapshots"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss record staging", "records"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: checkpoint flush", "flushFailures"), Some("0"))
      assertEquals(result.packageSnapshots.head._2.head.entryTgi, exemplarTgi)
    finally
      PluginExemplarMetadataCacheStore.deleteTree(root)
  }

  test("records fast parser fallback reason details") {
    val root = Files.createTempDirectory("sc4-menu-exemplar-cache-fallback-reasons")
    val cacheRoot = root.resolve("cache")
    val packagePath = root.resolve("sample.sc4lot")
    val exemplarTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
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
                properties = Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, "Fallback Sample"))
              )
            )
          )
        )
        .fold(fail(_), _ => ())
      val file = pluginFile(packagePath, sizeBytes = Files.size(packagePath), modifiedMillis = Files.getLastModifiedTime(packagePath).toMillis)
      val index = DbpfIndexReader.readIndex(packagePath).fold(diagnostic => fail(diagnostic.message), identity)
      val packageIndex = DbpfPackageIndex(file, index)

      val result =
        PluginExemplarMetadataCache(cacheRoot = cacheRoot, parallelism = 1, interestingProperties = Set.empty)
          .refresh(Vector(packageIndex))

      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "fastParserSnapshots"), Some("0"))
      assertEquals(spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "scdbpfFallbackSnapshots"), Some("1"))
      assertEquals(
        spanDetail(result.stats.phaseTimings, "exemplar cache: miss exemplar decode task time", "fastParserFallback.emptyInterestingProperties"),
        Some("1")
      )
      assertEquals(result.packageSnapshots.head._2.head.entryTgi, exemplarTgi)
    finally
      PluginExemplarMetadataCacheStore.deleteTree(root)
  }

  private def pluginFile(path: Path, sizeBytes: Long, modifiedMillis: Long): PluginFile =
    PluginFile(
      path = path,
      relativePath = path.getFileName,
      kind = PluginFileKind.Sc4Lot,
      state = PluginFileState.Enabled,
      sizeBytes = sizeBytes,
      modifiedMillis = modifiedMillis
    )

  private def spanDetail(spans: Vector[ch.jevans.sc4menu.perf.PerformanceSpan], label: String, key: String): Option[String] =
    spans.find(_.label == label).flatMap(_.details.find(_._1 == key).map(_._2))
end PluginExemplarMetadataCacheSuite
