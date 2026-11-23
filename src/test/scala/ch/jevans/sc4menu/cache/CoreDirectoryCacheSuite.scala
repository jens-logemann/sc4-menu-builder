package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{CoreDirectoryCache, PluginDirectoryCacheStore}
import ch.jevans.sc4menu.dbpf.{DbpfLTextResource, DbpfPackageWriter, DbpfWritableEntry}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}

class CoreDirectoryCacheSuite extends munit.FunSuite:
  test("reuses fresh core DBPF directory records") {
    val root = Files.createTempDirectory("sc4-menu-core-directory-cache")
    val cacheRoot = root.resolve("cache")
    val packagePath = root.resolve("SimCity_1.dat")
    try
      writePackage(packagePath, Vector(TgiKey(TgiKey.LTextType, 0x11111111, 0x22222222)))
      val file = pluginFile(packagePath)
      val cache = CoreDirectoryCache(cacheRoot = cacheRoot, parallelism = 1)

      val populated = cache.refresh(Vector(file))
      val reused = cache.refresh(Vector(file))

      assertEquals(populated.stats.cacheMisses, 1)
      assertEquals(populated.stats.parsedFiles, 1)
      assertEquals(reused.stats.cacheHits, 1)
      assertEquals(reused.stats.parsedFiles, 0)
      assertEquals(reused.index.packages.head.index.count(ResourceKind.LText), 1)
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  test("invalidates core DBPF directory records when file metadata changes") {
    val root = Files.createTempDirectory("sc4-menu-core-directory-cache-stale")
    val cacheRoot = root.resolve("cache")
    val packagePath = root.resolve("SimCity_1.dat")
    try
      writePackage(packagePath, Vector(TgiKey(TgiKey.LTextType, 0x11111111, 0x22222222)))
      val original = pluginFile(packagePath)
      val cache = CoreDirectoryCache(cacheRoot = cacheRoot, parallelism = 1)
      cache.refresh(Vector(original))

      writePackage(
        packagePath,
        Vector(
          TgiKey(TgiKey.LTextType, 0x11111111, 0x22222222),
          TgiKey(TgiKey.LTextType, 0x11111111, 0x33333333)
        )
      )
      val changed = pluginFile(packagePath)
      val refreshed = cache.refresh(Vector(changed))

      assertEquals(refreshed.stats.cacheHits, 0)
      assertEquals(refreshed.stats.cacheMisses, 1)
      assertEquals(refreshed.stats.staleOrUnreadableRecords, 1)
      assertEquals(refreshed.index.packages.head.index.count(ResourceKind.LText), 2)
    finally
      PluginDirectoryCacheStore.deleteTree(root)
  }

  private def writePackage(path: Path, tgis: Vector[TgiKey]): Unit =
    DbpfPackageWriter
      .write(path, tgis.zipWithIndex.map { case (tgi, index) => DbpfWritableEntry.LText(DbpfLTextResource(tgi, s"Text $index")) })
      .fold(fail(_), _ => ())

  private def pluginFile(path: Path): PluginFile =
    PluginFile(
      path = path,
      relativePath = path.getFileName,
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = Files.size(path),
      modifiedMillis = Files.getLastModifiedTime(path).toMillis
    )
end CoreDirectoryCacheSuite
