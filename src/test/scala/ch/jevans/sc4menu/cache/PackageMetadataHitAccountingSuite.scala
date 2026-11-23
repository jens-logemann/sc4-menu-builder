package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.{DbpfExemplarResource, DbpfIndexReader, DbpfPackageIndex, DbpfPackageWriter, DbpfWritableEntry, DbpfWritableProperty}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import io.github.memo33.scdbpf.{BufferedEntry, DbpfFile, RawType, Tgi}
import io.github.memo33.scdbpf.compat.strategy.throwExceptions
import java.nio.file.Files

class PackageMetadataHitAccountingSuite extends munit.FunSuite:
  for workers <- Vector(1, 4) do
    test(s"usable hits exclude failed sources and parsed partials with $workers workers") {
      val root = Files.createTempDirectory("sc4-metadata-hit-accounting")
      try
        val paths = Vector("a", "b", "c", "d", "e", "f").map(name => root.resolve(s"$name.dat"))
        val tgis = paths.indices.map(i => TgiKey(TgiKey.ExemplarType, 1, i + 1)).toVector
        paths.zip(tgis).foreach { case (path, tgi) =>
          DbpfPackageWriter.write(path, Vector(DbpfWritableEntry.Exemplar(DbpfExemplarResource(
            tgi, TgiKey.DbdfDirectory, false,
            Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, path.getFileName.toString))
          )))).fold(fail(_), _ => ())
        }
        val corruptTgi = TgiKey(TgiKey.ExemplarType, 1, 99)
        val goodEntries = DbpfFile.read(paths(3).toFile).entries.map(_.toBufferedEntry).toVector
        DbpfFile.write(goodEntries :+ BufferedEntry(Tgi(corruptTgi.tid, corruptTgi.gid, corruptTgi.iid),
          RawType(Array[Byte](1)), compressed = false), paths(3).toFile)
        val files = paths.map(path => PluginFile(path, path.getFileName, PluginFileKind.Dat,
          PluginFileState.Enabled, Files.size(path), Files.getLastModifiedTime(path).toMillis))
        val directoryRoot = root.resolve("directory")
        val exemplarRoot = root.resolve("exemplars")
        PluginDirectoryCache(directoryRoot, parallelism = workers).refresh(Vector(files(0), files(3), files(4)), false)
        val indexes = Vector(0, 1, 2).map(i => DbpfPackageIndex(files(i),
          DbpfIndexReader.readIndex(paths(i)).fold(d => fail(d.message), identity)))
        PluginExemplarMetadataCache(exemplarRoot, parallelism = workers).refresh(indexes)
        // Simulate disappearance after scanning, preserving the captured freshness metadata.
        Files.delete(paths(2))
        Files.delete(paths(4))
        def refresh() = PluginPackageMetadataCacheRefresh.refresh(files, false,
          PluginDirectoryCache(directoryRoot, parallelism = workers),
          PluginExemplarMetadataCache(exemplarRoot, parallelism = workers), parallelism = workers)
        def assertResults(result: PluginPackageMetadataCacheRefreshResult): Unit =
          assertEquals(result.exemplars.packageSnapshots.map(_._1.file.path).toSet,
            Set(paths(0), paths(1), paths(3), paths(5)))
          assertEquals(result.exemplars.packageSnapshots.flatMap(_._2.map(_.entryTgi)).toSet,
            Set(tgis(0), tgis(1), tgis(3), tgis(5)))
          assert(result.directory.index.diagnostics.exists(_.path.contains(paths(2))))
          assert(result.exemplars.diagnostics.exists(_.path.contains(paths(4))))
          assert(result.exemplars.diagnostics.exists(_.message.contains(corruptTgi.display)))
        val first = refresh()
        assertResults(first)
        assertEquals((first.directory.stats.cacheHits, first.directory.stats.cacheMisses, first.directory.stats.parsedFiles), (3, 3, 2))
        val stats = first.exemplars.stats
        assertEquals((stats.eligiblePackages, stats.cacheHits, stats.cacheMisses, stats.parsedPackages, stats.staleOrUnreadableRecords),
          (5, 2, 3, 2, 0))
        val lookup = stats.phaseTimings.find(_.label == "exemplar cache: freshness lookup").get
        assertEquals(lookup.details.find(_._1 == "hits").map(_._2), Some("3"))
        val reopened = refresh()
        assertResults(reopened)
        assertEquals((reopened.exemplars.stats.cacheHits, reopened.exemplars.stats.cacheMisses,
          reopened.exemplars.stats.parsedPackages), (3, 2, 1))
      finally ShardedCacheStore.deleteTree(root)
    }
