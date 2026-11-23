package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{TreeEntrySummaryCache, TreeEntrySummaryCacheStatus}
import ch.jevans.sc4menu.menu.{MenuEditOperation, MenuEntryRef, MenuTreeEntryCounts, MenuTreeEntrySummary, PatchedItemKind, PatchTargetReference}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class TreeEntrySummaryCacheSuite extends munit.FunSuite:
  test("round-trips tree entry counts for a matching snapshot and draft fingerprint") {
    val root = Files.createTempDirectory("sc4-tree-entry-summary-cache")
    val cachePath = root.resolve("summary.bin")
    try
      val cache = TreeEntrySummaryCache(cachePath)
      val fingerprint = sampleFingerprint(root, Vector.empty)
      val summary =
        MenuTreeEntrySummary(
          Map(
            "0xFire" -> MenuTreeEntryCounts(totalEntries = 3, installedEntries = 2),
            "0xParks" -> MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1)
          )
        )

      assertEquals(cache.save(fingerprint, summary), Right(()))
      val loaded = cache.load(fingerprint)

      assertEquals(loaded.status, TreeEntrySummaryCacheStatus.Hit)
      assertEquals(loaded.summary, Some(summary))
    finally deleteTree(root)
  }

  test("treats draft operation changes as a cache mismatch without deleting the cache") {
    val root = Files.createTempDirectory("sc4-tree-entry-summary-cache")
    val cachePath = root.resolve("summary.bin")
    try
      val cache = TreeEntrySummaryCache(cachePath)
      val original = sampleFingerprint(root, Vector.empty)
      val changed =
        sampleFingerprint(
          root,
          Vector(
            MenuEditOperation.Add(
              "0xFire",
              MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(2, 3))
            )
          )
        )

      assertEquals(cache.save(original, MenuTreeEntrySummary.Empty), Right(()))
      val loaded = cache.load(changed)

      assertEquals(loaded.status, TreeEntrySummaryCacheStatus.Mismatch)
      assert(loaded.summary.isEmpty)
      assert(Files.exists(cachePath))
    finally deleteTree(root)
  }

  test("retains corrupt summary cache bytes with diagnostics until replacement or clear") {
    val root = Files.createTempDirectory("sc4-tree-entry-summary-cache")
    val cachePath = root.resolve("summary.bin")
    try
      Files.write(cachePath, "broken".getBytes(StandardCharsets.UTF_8))

      val loaded = TreeEntrySummaryCache(cachePath).load(sampleFingerprint(root, Vector.empty))

      assertEquals(loaded.status, TreeEntrySummaryCacheStatus.Corrupt)
      assert(loaded.summary.isEmpty)
      assert(loaded.message.exists(_.nonEmpty))
      assertEquals(Files.readAllBytes(cachePath).toVector, "broken".getBytes(StandardCharsets.UTF_8).toVector)
    finally deleteTree(root)
  }

  test("loadOrBuildAndSave reuses hits without rebuilding") {
    val root = Files.createTempDirectory("sc4-tree-entry-summary-cache")
    val cachePath = root.resolve("summary.bin")
    try
      val cache = TreeEntrySummaryCache(cachePath)
      val fingerprint = sampleFingerprint(root, Vector.empty)
      val summary = MenuTreeEntrySummary(Map("0xFire" -> MenuTreeEntryCounts(2, 1)))
      assertEquals(cache.save(fingerprint, summary), Right(()))

      var built = false
      val resolved =
        cache.loadOrBuildAndSave(fingerprint, shouldSave = () => fail("Cache hit consulted save eligibility")) {
          built = true
          MenuTreeEntrySummary.Empty
        }

      assert(!built)
      assert(!resolved.built)
      assertEquals(resolved.summary, summary)
      assertEquals(resolved.load.status, TreeEntrySummaryCacheStatus.Hit)
    finally deleteTree(root)
  }

  test("loadOrBuildAndSave saves misses unless the caller vetoes stale output") {
    val root = Files.createTempDirectory("sc4-tree-entry-summary-cache")
    val cachePath = root.resolve("summary.bin")
    try
      val cache = TreeEntrySummaryCache(cachePath)
      val fingerprint = sampleFingerprint(root, Vector.empty)
      val summary = MenuTreeEntrySummary(Map("0xParks" -> MenuTreeEntryCounts(4, 4)))

      val skipped =
        cache.loadOrBuildAndSave(fingerprint, shouldSave = () => false) {
          summary
        }
      assert(skipped.built)
      assert(skipped.saveSkipped)
      assertEquals(cache.load(fingerprint).status, TreeEntrySummaryCacheStatus.Missing)

      val saved =
        cache.loadOrBuildAndSave(fingerprint) {
          summary
        }
      assert(saved.built)
      assert(!saved.saveSkipped)
      assertEquals(saved.saveMessage, None)
      assertEquals(cache.load(fingerprint).summary, Some(summary))
    finally deleteTree(root)
  }

  private def sampleFingerprint(root: Path, operations: Vector[MenuEditOperation]): String =
    val plugin = sampleFile(root, "Plugins/sample.dat", modifiedMillis = 100)
    val core = sampleFile(root, "SimCity_1.dat", modifiedMillis = 200)
    val locale = sampleFile(root, "English/SimCityLocale.dat", modifiedMillis = 300)
    TreeEntrySummaryCache.fingerprint(
      includeDisabled = true,
      pluginFiles = Vector(plugin),
      coreFiles = Vector(core),
      localeFiles = Vector(locale),
      operations = operations
    )

  private def sampleFile(root: Path, relative: String, modifiedMillis: Long): PluginFile =
    PluginFile(
      path = root.resolve(relative).toAbsolutePath.normalize(),
      relativePath = Path.of(relative),
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = 1024,
      modifiedMillis = modifiedMillis
    )

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally paths.close()
end TreeEntrySummaryCacheSuite
