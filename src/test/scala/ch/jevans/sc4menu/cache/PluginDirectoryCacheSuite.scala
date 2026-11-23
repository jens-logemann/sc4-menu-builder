package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{PluginDirectoryCache, PluginDirectoryCacheRecord, PluginDirectoryCacheStore}
import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfLTextResource, DbpfPackageIndex, DbpfPackageWriter, DbpfWritableEntry}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}

class PluginDirectoryCacheSuite extends munit.FunSuite:
  test("round-trips cached DBPF directory records") {
    val root = Files.createTempDirectory("sc4-menu-cache")
    val file = pluginFile(root.resolve("sample.dat"), sizeBytes = 123L, modifiedMillis = 456L)
    val recordPath = root.resolve("record.bin")
    try
      val packageIndex =
        DbpfPackageIndex(
          file,
          DbpfIndex(
            Vector(
              DbpfEntryRef(TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222), ResourceKind.Exemplar, "Exemplar"),
              DbpfEntryRef(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x33333333), ResourceKind.PngImage, "PNG")
            )
          )
        )

      val record = PluginDirectoryCacheRecord.fromPackage(packageIndex)
      PluginDirectoryCacheStore.write(recordPath, record)

      val loaded = PluginDirectoryCacheStore.read(recordPath)

      assertEquals(loaded, Right(record))
      assert(loaded.exists(_.isFreshFor(file)))
      assertEquals(loaded.toOption.get.toPackage(file).index.entries, packageIndex.index.entries)
    finally
      Files.deleteIfExists(recordPath)
      Files.deleteIfExists(root)
  }

  test("detects stale records when file metadata changes") {
    val root = Files.createTempDirectory("sc4-menu-cache-stale")
    val original = pluginFile(root.resolve("sample.dat"), sizeBytes = 123L, modifiedMillis = 456L)
    val changed = original.copy(sizeBytes = 124L)
    try
      val record =
        PluginDirectoryCacheRecord.fromPackage(
          DbpfPackageIndex(original, DbpfIndex(Vector.empty))
        )

      assert(record.isFreshFor(original))
      assert(!record.isFreshFor(changed))
    finally
      Files.deleteIfExists(root)
  }

  test("keeps cache records fresh when the same file is scanned from a different root") {
    val root = Files.createTempDirectory("sc4-menu-cache-relative")
    val original = pluginFile(root.resolve("sample.dat"), sizeBytes = 123L, modifiedMillis = 456L)
    val nestedRelative = original.copy(relativePath = Path.of("nested/sample.dat"))
    try
      val record =
        PluginDirectoryCacheRecord.fromPackage(
          DbpfPackageIndex(original, DbpfIndex(Vector.empty))
        )

      assert(record.isFreshFor(nestedRelative))
    finally
      Files.deleteIfExists(root)
  }

  test("deletes unreadable cache records during refresh") {
    val root = Files.createTempDirectory("sc4-menu-cache-corrupt")
    val cacheRoot = root.resolve("cache")
    val packagePath = root.resolve("broken.dat")
    val file = pluginFile(packagePath, sizeBytes = 3L, modifiedMillis = 456L)
    val recordKey = PluginDirectoryCacheStore.recordKey(packagePath)
    val recordPath = cacheRoot.resolve("shards").resolve(s"${recordKey.take(2)}.bin")
    try
      Files.write(packagePath, Array[Byte](1, 2, 3))
      Files.createDirectories(recordPath.getParent)
      Files.write(recordPath, Array[Byte](99, 98, 97))

      val result = PluginDirectoryCache(cacheRoot = cacheRoot, parallelism = 1).refresh(Vector(file), includeDisabled = true)

      assertEquals(result.stats.staleOrUnreadableRecords, 1)
      assert(result.stats.phaseTimings.exists(_.label == "directory cache: packed shard load"))
      assert(result.stats.phaseTimings.exists(_.label == "directory cache: freshness lookup"))
      assert(result.index.diagnostics.nonEmpty)
      assert(!Files.exists(recordPath))
    finally
      Files.deleteIfExists(recordPath)
      Files.deleteIfExists(packagePath)
      PluginDirectoryCacheStore.deleteTree(cacheRoot)
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("records cold miss read, decode, staging, and checkpoint timings") {
    val root = Files.createTempDirectory("sc4-menu-cache-timings")
    val cacheRoot = root.resolve("cache")
    val packagePath = root.resolve("sample.dat")
    try
      DbpfPackageWriter
        .write(
          packagePath,
          Vector(DbpfWritableEntry.LText(DbpfLTextResource(TgiKey(TgiKey.LTextType, 0x12345678, 0x90abcdef), "Sample")))
        )
        .fold(fail(_), _ => ())
      val file = pluginFile(packagePath, sizeBytes = Files.size(packagePath), modifiedMillis = Files.getLastModifiedTime(packagePath).toMillis)

      val result = PluginDirectoryCache(cacheRoot = cacheRoot, parallelism = 1).refresh(Vector(file), includeDisabled = true)

      assertEquals(result.stats.cacheMisses, 1)
      assertEquals(result.stats.parsedFiles, 1)
      assertEquals(spanDetail(result.stats.phaseTimings, "directory cache: miss checkpoint planning", "misses"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "directory cache: miss DBPF read task time", "parsed"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "directory cache: miss DBPF read task time", "entries"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "directory cache: miss directory decode task time", "entries"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "directory cache: miss record staging", "records"), Some("1"))
      assertEquals(spanDetail(result.stats.phaseTimings, "directory cache: checkpoint flush", "flushFailures"), Some("0"))
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  private def pluginFile(path: Path, sizeBytes: Long, modifiedMillis: Long): PluginFile =
    PluginFile(
      path = path,
      relativePath = path.getFileName,
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = sizeBytes,
      modifiedMillis = modifiedMillis
    )

  private def spanDetail(spans: Vector[ch.jevans.sc4menu.perf.PerformanceSpan], label: String, key: String): Option[String] =
    spans.find(_.label == label).flatMap(_.details.find(_._1 == key).map(_._2))
end PluginDirectoryCacheSuite
