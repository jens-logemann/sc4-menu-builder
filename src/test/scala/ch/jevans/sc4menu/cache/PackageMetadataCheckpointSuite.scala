package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.*
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import java.nio.file.{Files, Path}
import java.util.concurrent.CancellationException
import java.util.concurrent.atomic.AtomicBoolean

class PackageMetadataCheckpointSuite extends munit.FunSuite:
  test("cancellation between checkpoint layers retains exactly the first directory batch and retries exemplars") {
    withFixture { fixture =>
      val cancelled = AtomicBoolean(false)
      val error = CancellationException("after directory checkpoint")
      var messages = Vector.empty[String]
      val observed = intercept[CancellationException] {
        fixture.refresh(message => {
          messages :+= message
          if message.startsWith("Checkpointing plugin DBPF directory cache:") then cancelled.set(true)
        }, () => if cancelled.get() then throw error)
      }
      assert(observed eq error)
      assertEquals(messages.count(_.startsWith("Checkpointing plugin DBPF directory cache:")), 1)
      assertEquals(messages.count(_.startsWith("Checkpointing plugin exemplar metadata cache:")), 0)
      val firstBatch = fixture.files.sortBy(file => ShardedCacheStore.shardId(PluginDirectoryCacheStore.recordKey(file.path))).take(16)
      assertEquals(fixture.cachedDirectories, firstBatch.map(_.path).toSet)
      assertEquals(fixture.cachedExemplars, Set.empty[Path])
      val resumed = fixture.refresh()
      assertEquals(resumed.directory.stats.cacheHits, 16)
      assertEquals(resumed.directory.stats.parsedFiles, 1)
      assertEquals(resumed.exemplars.stats.cacheHits, 0)
      assertEquals(resumed.exemplars.stats.parsedPackages, 17)
      assertEquals(detail(resumed.exemplars.stats.phaseTimings, "exemplar cache: miss reused directory DBPF read task time", "parsed"), Some("1"))
      assertEquals(detail(resumed.exemplars.stats.phaseTimings, "exemplar cache: miss DBPF read task time", "parsed"), Some("16"))
      fixture.assertComplete(resumed)
      fixture.assertWarm()
    }
  }

  for blocked <- Vector("directory", "exemplars") do
    test(s"failed $blocked checkpoints retain results and peer persistence, then retry after restart") {
      withFixture { fixture =>
        val blockedRoot = if blocked == "directory" then fixture.directory else fixture.exemplars
        Files.createDirectories(blockedRoot)
        val sentinel = blockedRoot.resolve("shards")
        Files.writeString(sentinel, "checkpoint blocker")
        var messages = Vector.empty[String]
        val result = fixture.refresh(message => messages :+= message)
        fixture.assertComplete(result)
        assertEquals(Files.readString(sentinel), "checkpoint blocker")
        val spans = if blocked == "directory" then result.directory.stats.phaseTimings else result.exemplars.stats.phaseTimings
        val layer = if blocked == "directory" then "directory" else "exemplar"
        assertEquals(detail(spans, s"$layer cache: checkpoint flush", "flushes"), Some("2"))
        assertEquals(detail(spans, s"$layer cache: checkpoint flush", "flushFailures"), Some("2"))
        assertEquals(detail(spans, s"$layer cache: checkpoint flush", "status"), Some("failed"))
        assertEquals(messages.count(_.contains("write failed; continuing without persistent update")), 1)
        if blocked == "directory" then
          assertEquals(fixture.cachedDirectories, Set.empty[Path])
          assertEquals(fixture.cachedExemplars, fixture.files.map(_.path).toSet)
        else
          assertEquals(fixture.cachedDirectories, fixture.files.map(_.path).toSet)
          assertEquals(fixture.cachedExemplars, Set.empty[Path])
        Files.delete(sentinel)
        Files.createDirectory(sentinel)
        val resumed = fixture.refresh()
        fixture.assertComplete(resumed)
        if blocked == "directory" then
          assertEquals(resumed.directory.stats.parsedFiles, 17)
          assertEquals(resumed.exemplars.stats.cacheHits, 17)
          assertEquals(resumed.exemplars.stats.parsedPackages, 0)
        else
          assertEquals(resumed.directory.stats.cacheHits, 17)
          assertEquals(resumed.directory.stats.parsedFiles, 0)
          assertEquals(resumed.exemplars.stats.parsedPackages, 17)
        fixture.assertWarm()
      }
    }

  private def withFixture(body: Fixture => Unit): Unit =
    val root = Files.createTempDirectory("sc4-package-checkpoint")
    try body(Fixture(root))
    finally PluginDirectoryCacheStore.deleteTree(root)

  private final class Fixture(root: Path):
    val directory = root.resolve("directory")
    val exemplars = root.resolve("exemplars")
    val paths = (0 until 10000).iterator.map(n => root.resolve(s"source-$n.dat"))
      .distinctBy(path => ShardedCacheStore.shardId(PluginDirectoryCacheStore.recordKey(path))).take(17).toVector
    assertEquals(paths.size, 17)
    paths.zipWithIndex.foreach { (path, n) =>
      DbpfPackageWriter.write(path, Vector(DbpfWritableEntry.Exemplar(DbpfExemplarResource(
        TgiKey(TgiKey.ExemplarType, 1, n + 1), TgiKey.DbdfDirectory, false,
        Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, s"Entry $n"))))))
        .fold(fail(_), _ => ())
    }
    val files = paths.map(path => PluginFile(path, root.relativize(path), PluginFileKind.Dat,
      PluginFileState.Enabled, Files.size(path), Files.getLastModifiedTime(path).toMillis))
    def refresh(progress: String => Unit = _ => (), cancel: () => Unit = () => ()) =
      PluginPackageMetadataCacheRefresh.refresh(files, true, PluginDirectoryCache(directory, parallelism = 4),
        PluginExemplarMetadataCache(exemplars, parallelism = 4), parallelism = 4, progress = progress, cancelIfRequested = cancel)
    def cachedDirectories: Set[Path] =
      val cache = ShardedCacheStore.open(directory, PluginDirectoryCache.PackedMagic, PluginDirectoryCache.PackedVersion,
        files.map(file => PluginDirectoryCacheStore.recordKey(file.path)), PluginDirectoryCacheStore)
      files.filter(file => cache.get(PluginDirectoryCacheStore.recordKey(file.path)).nonEmpty).map(_.path).toSet
    def cachedExemplars: Set[Path] =
      val cache = ShardedCacheStore.open(exemplars, PluginExemplarMetadataCache.PackedMagic, PluginExemplarMetadataCache.PackedVersion,
        files.map(file => PluginExemplarMetadataCacheStore.recordKey(file.path)), PluginExemplarMetadataCacheStore)
      files.filter(file => cache.get(PluginExemplarMetadataCacheStore.recordKey(file.path)).nonEmpty).map(_.path).toSet
    def assertComplete(result: PluginPackageMetadataCacheRefreshResult): Unit =
      assertEquals(result.directory.index.packages.size, 17)
      assertEquals(result.directory.index.diagnostics, Vector.empty)
      assertEquals(result.exemplars.diagnostics, Vector.empty)
      assertEquals(result.exemplars.packageSnapshots.flatMap(_._2).map(_.entryTgi).toSet,
        (1 to 17).map(n => TgiKey(TgiKey.ExemplarType, 1, n)).toSet)
    def assertWarm(): Unit =
      val warm = refresh()
      assertComplete(warm)
      assertEquals(warm.directory.stats.cacheHits, 17)
      assertEquals(warm.exemplars.stats.cacheHits, 17)
      assertEquals(warm.directory.stats.parsedFiles, 0)
      assertEquals(warm.exemplars.stats.parsedPackages, 0)

  private def detail(spans: Vector[ch.jevans.sc4menu.perf.PerformanceSpan], label: String, key: String): Option[String] =
    spans.find(_.label == label).flatMap(_.details.find(_._1 == key)).map(_._2)
