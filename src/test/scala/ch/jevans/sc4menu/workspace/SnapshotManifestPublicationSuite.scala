package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.cache.PluginManifestCache
import ch.jevans.sc4menu.scan.PluginScanSource
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.testing.PluginScannerForTest

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class SnapshotManifestPublicationSuite extends munit.FunSuite:
  test("snapshot admitted before core IO cannot replace a newer successful manifest") {
    withProfile { (config, cache) =>
      var newerBytes = Vector.empty[Byte]
      var once = false
      val loaded = MenuBuilderSnapshot.load(config, progress = _ =>
        if !once then
          once = true
          val transient = config.pluginsFolder.resolve("newer.dat")
          Files.write(transient, Array[Byte](1))
          val newer = PluginScannerForTest.scanLike(config.pluginsFolder)
          assertEquals(cache.save(config.pluginsFolder, true, newer.files, newer.directories), Right(()))
          newerBytes = Files.readAllBytes(cache.pathFor(config.pluginsFolder, true)).toVector
          Files.delete(transient)
      , parallelism = 1)
      assertEquals(Files.readAllBytes(cache.pathFor(config.pluginsFolder, true)).toVector, newerBytes)
      assert(loaded.pluginsScan.diagnostics.exists(_.message.contains("superseded")))
      assertEquals(loaded.pluginsScan.files, Vector.empty)
    }
  }

  test("authoritative unchanged scan blocks an older admitted manifest writer without replacing bytes") {
    withProfile { (config, cache) =>
      val scan = PluginScannerForTest.scanLike(config.pluginsFolder)
      assertEquals(cache.save(config.pluginsFolder, true, scan.files, scan.directories), Right(()))
      val path = cache.pathFor(config.pluginsFolder, true)
      val bytes = Files.readAllBytes(path).toVector
      val modified = Files.getLastModifiedTime(path)
      val older = cache.prepareSave(config.pluginsFolder, true)
      try
        val loaded = MenuBuilderSnapshot.load(config, parallelism = 1)
        val saved = older.run(_.saveInventory(Vector.empty, Vector.empty).toEither)
        assert(saved.left.exists(_.contains("superseded")))
        assertEquals(Files.readAllBytes(path).toVector, bytes)
        assertEquals(Files.getLastModifiedTime(path), modified)
        assert(loaded.phaseTimings.find(_.label == "snapshot: plugin manifest cache save").get.details.contains("status" -> "unchanged"))
      finally older.abandonQueued()
    }
  }

  test("older publication during a matching scan forces original-ticket rewrite") {
    withProfile { (config, cache) =>
      val scan = PluginScannerForTest.scanLike(config.pluginsFolder)
      assertEquals(cache.save(config.pluginsFolder, true, scan.files, scan.directories), Right(()))
      val older = cache.prepareSave(config.pluginsFolder, true)
      var replaced = false
      try
        val loaded = MenuBuilderSnapshot.load(config, progress = message =>
          if message.startsWith("Scanning Plugins folder:") && !replaced then
            replaced = true
            assertEquals(older.run(_.saveInventory(Vector.empty, Vector.empty).toEither), Right(()))
        , parallelism = 1)
        assert(replaced)
        assertEquals(cache.load(config.pluginsFolder, true).result.get.directories, loaded.pluginsScan.directories)
        assert(loaded.phaseTimings.find(_.label == "snapshot: plugin manifest cache save").get.details.contains("status" -> "saved"))
      finally older.abandonQueued()
    }
  }

  test("directory-only changes update the manifest even when files match") {
    withProfile { (config, cache) =>
      val scan = PluginScannerForTest.scanLike(config.pluginsFolder)
      val obsolete = scan.directories.map(directory => directory.copy(modifiedMillis = directory.modifiedMillis - 1))
      assertEquals(cache.save(config.pluginsFolder, true, scan.files, obsolete), Right(()))
      val loaded = MenuBuilderSnapshot.load(config, parallelism = 1)
      assertEquals(cache.load(config.pluginsFolder, true).result.get.directories, loaded.pluginsScan.directories)
      assert(loaded.phaseTimings.find(_.label == "snapshot: plugin manifest cache save").get.details.contains("status" -> "saved"))
    }
  }

  test("cached-only selection does not claim authoritative scan publication") {
    withProfile { (config, cache) =>
      val scan = PluginScannerForTest.scanLike(config.pluginsFolder)
      assertEquals(cache.save(config.pluginsFolder, true, scan.files, scan.directories), Right(()))
      val older = cache.prepareSave(config.pluginsFolder, true)
      try
        val loaded = MenuBuilderSnapshot.load(config, pluginManifestMode = PluginManifestStartupMode.UseCachedIfAvailable, parallelism = 1)
        assertEquals(loaded.pluginsScan.source, PluginScanSource.CachedManifest)
        assertEquals(older.run(_.saveInventory(Vector.empty, Vector.empty).toEither), Right(()))
        assert(!loaded.phaseTimings.exists(_.label == "snapshot: plugin manifest cache save"))
      finally older.abandonQueued()
    }
  }

  test("prepared snapshot rejects foreign profile or cache before progress and IO") {
    withProfile { (config, cache) =>
      val foreignCache = PluginManifestCache(config.pluginsFolder.resolve("foreign-cache"))
      for (root, mode, suppliedCache) <- Vector(
        (config.pluginsFolder.resolve("other"), true, cache),
        (config.pluginsFolder, false, cache),
        (config.pluginsFolder, true, foreignCache)) do
        val request = cache.prepareSave(root, mode)
        try
          intercept[IllegalArgumentException] {
            request.run(writer => MenuBuilderSnapshot.loadPrepared(config, _ => fail("Progress after rejected profile"),
              PluginManifestStartupMode.ForceScan, 1, suppliedCache, writer))
          }
          assert(!Files.exists(cache.pathFor(root, mode)))
        finally request.abandonQueued()
    }
  }

  test("failed full scan preserves prior manifest and older successful producer eligibility") {
    withProfile { (config, cache) =>
      val scan = PluginScannerForTest.scanLike(config.pluginsFolder)
      assertEquals(cache.save(config.pluginsFolder, true, scan.files, scan.directories), Right(()))
      val path = cache.pathFor(config.pluginsFolder, true)
      val prior = Files.readAllBytes(path).toVector
      val older = cache.prepareSave(config.pluginsFolder, true)
      var removed = false
      try
        val loaded = MenuBuilderSnapshot.load(config, progress = _ =>
          if !removed then
            removed = true
            Files.delete(config.pluginsFolder)
            Files.write(config.pluginsFolder, Array[Byte](1))
        , parallelism = 1)
        assert(loaded.pluginsScan.diagnostics.exists(_.severity == ch.jevans.sc4menu.scan.DiagnosticSeverity.Error))
        assertEquals(Files.readAllBytes(path).toVector, prior)
        assertEquals(older.run(_.saveInventory(scan.files, scan.directories).toEither), Right(()))
        assertEquals(Files.readAllBytes(path).toVector, prior)
      finally older.abandonQueued()
    }
  }

  private def withProfile(body: (AppConfig, PluginManifestCache) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-snapshot-manifest")
    val config = AppConfig.Default.copy(pluginsFolder = root, gameDataFolder = None, localeDatFile = None,
      canonicalTreeSourceFolder = None, buttonOverlaySourceFolder = None, outputFolder = root.resolve("output"),
      includeDisabledFiles = true)
    val cache = PluginManifestCache()
    try body(config, cache)
    finally
      Files.deleteIfExists(cache.pathFor(root, true))
      if Files.exists(root) then
        val stream = Files.walk(root)
        try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
        finally stream.close()
