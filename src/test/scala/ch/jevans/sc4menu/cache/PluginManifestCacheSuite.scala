package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{PluginManifestCache, PluginManifestCacheStatus, PluginManifestFastValidationStatus}
import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectStore}
import ch.jevans.sc4menu.scan.{PluginDirectoryMetadata, PluginFile, PluginFileKind, PluginFileState, PluginScanSource}
import ch.jevans.sc4menu.testing.PluginScannerForTest

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.nio.file.attribute.FileTime
import java.util.concurrent.CancellationException

class PluginManifestCacheSuite extends munit.FunSuite:
  test("round-trips a sorted plugin file manifest") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val cache = PluginManifestCache(Files.createTempDirectory("sc4-menu-manifest-cache"))
    val files = Vector(
      plugin(root, "a.dat", PluginFileKind.Dat, PluginFileState.Enabled, 10, 100),
      plugin(root, "nested/b.SC4Lot.disabled", PluginFileKind.Sc4Lot, PluginFileState.Disabled, 20, 200)
    )
    val directories = Vector(directory(root, "", 50), directory(root, "nested", 60))

    assertEquals(cache.save(root, includeDisabled = true, files, directories), Right(()))
    val loaded = cache.load(root, includeDisabled = true)

    assertEquals(loaded.status, PluginManifestCacheStatus.Hit)
    assertEquals(loaded.result.map(_.source), Some(PluginScanSource.CachedManifest))
    assertEquals(loaded.result.map(_.files), Some(files))
    assertEquals(loaded.result.map(_.directories), Some(directories))
  }

  test("loads cached manifests in SC4 Windows-like load order") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val cache = PluginManifestCache(Files.createTempDirectory("sc4-menu-manifest-cache"))
    val seba = plugin(
      root,
      "899-submenus/sebamarynissen.sc4-submenu-collection/patches/simfox.treepack-vol02.dat",
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      10,
      100
    )
    val generated = plugin(
      root,
      "899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      20,
      200
    )
    val synthetic = plugin(
      root,
      "899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat",
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      30,
      300
    )

    assertEquals(cache.save(root, includeDisabled = true, Vector(seba, synthetic, generated)), Right(()))
    val loaded = cache.load(root, includeDisabled = true)

    assertEquals(
      loaded.result.map(_.files.map(_.relativePath.toString)),
      Some(
        Vector(
          seba.relativePath.toString,
          generated.relativePath.toString,
          synthetic.relativePath.toString
        )
      )
    )
  }

  test("profile-keyed manifests keep different settings from evicting each other") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val cache = PluginManifestCache(Files.createTempDirectory("sc4-menu-manifest-cache"))
    val enabledFiles = Vector(plugin(root, "a.dat", PluginFileKind.Dat, PluginFileState.Enabled, 10, 100))
    val disabledFiles = enabledFiles :+
      plugin(root, "b.SC4Desc.disabled", PluginFileKind.Sc4Desc, PluginFileState.Disabled, 20, 200)

    assertEquals(cache.save(root, includeDisabled = true, disabledFiles), Right(()))
    assertEquals(cache.save(root, includeDisabled = false, enabledFiles), Right(()))
    val enabledOnly = cache.load(root, includeDisabled = false)
    val loaded = cache.load(root, includeDisabled = true)

    assertEquals(enabledOnly.status, PluginManifestCacheStatus.Hit)
    assertEquals(enabledOnly.result.map(_.files), Some(enabledFiles))
    assertEquals(loaded.status, PluginManifestCacheStatus.Hit)
    assertEquals(loaded.result.map(_.files), Some(disabledFiles))
  }

  test("corrupt manifests retain rejected bytes and are treated as unavailable") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val cache = PluginManifestCache(Files.createTempDirectory("sc4-menu-manifest-cache"))
    val path = cache.pathFor(root, includeDisabled = true)
    Files.createDirectories(path.getParent)
    Files.write(path, "not a manifest".getBytes(StandardCharsets.UTF_8))

    val loaded = cache.load(root, includeDisabled = true)

    assertEquals(loaded.status, PluginManifestCacheStatus.Corrupt)
    assertEquals(Files.readAllBytes(path).toVector, "not a manifest".getBytes(StandardCharsets.UTF_8).toVector)
  }

  test("digest changes when manifest metadata changes") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val first = Vector(plugin(root, "a.dat", PluginFileKind.Dat, PluginFileState.Enabled, 10, 100))
    val second = Vector(plugin(root, "a.dat", PluginFileKind.Dat, PluginFileState.Enabled, 11, 100))

    assert(!PluginManifestCache.sameFiles(first, second))
  }

  test("manifest comparison ignores AppleDouble sidecar records") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val real = plugin(
      root,
      "zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      10,
      100
    )
    val appleDouble = plugin(
      root,
      "zz_sc4-menu-builder/._sc4-menu-builder-patches.dat",
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      4096,
      200
    )

    assert(PluginManifestCache.sameFiles(Vector(real, appleDouble), Vector(real)))
  }

  test("saving a manifest drops AppleDouble sidecar records") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val cache = PluginManifestCache(Files.createTempDirectory("sc4-menu-manifest-cache"))
    val real = plugin(
      root,
      "zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      10,
      100
    )
    val appleDouble = plugin(
      root,
      "zz_sc4-menu-builder/._sc4-menu-builder-patches.dat",
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      4096,
      200
    )

    assertEquals(cache.save(root, includeDisabled = true, Vector(real, appleDouble)), Right(()))
    val loaded = cache.load(root, includeDisabled = true)

    assertEquals(loaded.status, PluginManifestCacheStatus.Hit)
    assertEquals(loaded.result.map(_.files), Some(Vector(real)))
  }

  test("prunes only stale temporary manifest profiles") {
    val tempRoot = Files.createTempDirectory("sc4-menu-manifest-temp-parent")
    val staleTempRoot = tempRoot.resolve("sc4-post-export-refresh123")
    val activeTempRoot = tempRoot.resolve("sc4-post-export-refresh456")
    val missingNonTempRoot = Files.createTempDirectory("sc4-menu-manifest-non-temp-root")
    val cache = PluginManifestCache(Files.createTempDirectory("sc4-menu-manifest-cache"))
    try
      Files.createDirectories(staleTempRoot)
      Files.createDirectories(activeTempRoot)
      val stalePath = cache.pathFor(staleTempRoot, includeDisabled = true)
      val activePath = cache.pathFor(activeTempRoot, includeDisabled = true)
      val missingNonTempPath = cache.pathFor(missingNonTempRoot, includeDisabled = true)

      assertEquals(cache.save(staleTempRoot, includeDisabled = true, Vector.empty), Right(()))
      assertEquals(cache.save(activeTempRoot, includeDisabled = true, Vector.empty), Right(()))
      assertEquals(cache.save(missingNonTempRoot, includeDisabled = true, Vector.empty), Right(()))
      Files.delete(missingNonTempRoot)
      Files.delete(staleTempRoot)

      val pruned = cache.pruneStaleTemporaryProfiles(tempRoot)

      assertEquals(pruned.deleted.map(_.toAbsolutePath.normalize()), Vector(stalePath.toAbsolutePath.normalize()))
      assert(pruned.skipped.isEmpty)
      assert(!Files.exists(stalePath))
      assert(Files.exists(activePath))
      assert(Files.exists(missingNonTempPath))
    finally
      Files.deleteIfExists(activeTempRoot)
      Files.deleteIfExists(staleTempRoot)
      Files.deleteIfExists(missingNonTempRoot)
      Files.deleteIfExists(tempRoot)
  }

  test("fast validation verifies unchanged cached files and directories") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    try
      Files.createDirectory(root.resolve("nested"))
      Files.write(root.resolve("nested/a.dat"), Array[Byte](1, 2, 3))
      Files.setLastModifiedTime(root.resolve("nested/a.dat"), FileTime.fromMillis(3000))
      Files.setLastModifiedTime(root.resolve("nested"), FileTime.fromMillis(2000))
      Files.setLastModifiedTime(root, FileTime.fromMillis(1000))
      val scan = PluginScannerForTest.scanLike(root)

      val validated = PluginManifestCache().fastValidate(root, scan)

      assertEquals(validated.status, PluginManifestFastValidationStatus.Verified)
      assertEquals(validated.checkedFiles, 1)
      assertEquals(validated.checkedDirectories, 2)
      assertEquals(validated.fileParallelism, PluginManifestCache.FastValidationFileParallelismCap)
      assert(validated.directoryElapsedMillis >= 0L)
      assert(validated.fileElapsedMillis >= 0L)
    finally
      Files.deleteIfExists(root.resolve("nested/a.dat"))
      Files.deleteIfExists(root.resolve("nested"))
      Files.deleteIfExists(root)
  }

  test("fast validation caps file metadata parallelism for mounted-volume friendliness") {
    assertEquals(PluginManifestCache.fileMetadataParallelism(1), 1)
    assertEquals(PluginManifestCache.fileMetadataParallelism(4), 4)
    assertEquals(PluginManifestCache.fileMetadataParallelism(18), PluginManifestCache.FastValidationFileParallelismCap)
  }

  test("fast validation defers when projected file metadata time is excessive") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    try
      (0 to 256).foreach { index =>
        val path = root.resolve(f"file-$index%03d.dat")
        Files.write(path, Array[Byte](1))
        Files.setLastModifiedTime(path, FileTime.fromMillis(2000))
      }
      Files.setLastModifiedTime(root, FileTime.fromMillis(1000))
      val scan = PluginScannerForTest.scanLike(root)

      val validated =
        PluginManifestCache().fastValidate(
          root,
          scan,
          fileValidationSampleMillis = 0L,
          maxProjectedFileValidationMillis = 0L
        )

      assertEquals(validated.status, PluginManifestFastValidationStatus.TimedOut)
      assertEquals(validated.checkedFiles, 256)
      assertEquals(validated.checkedDirectories, 1)
      assert(validated.message.contains("background validation was deferred"))
    finally
      (0 to 256).foreach(index => Files.deleteIfExists(root.resolve(f"file-$index%03d.dat")))
      Files.deleteIfExists(root)
  }

  test("fast validation cooperates with foreground cancellation") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))
      Files.setLastModifiedTime(root.resolve("a.dat"), FileTime.fromMillis(2000))
      Files.setLastModifiedTime(root, FileTime.fromMillis(1000))
      val scan = PluginScannerForTest.scanLike(root)

      intercept[CancellationException] {
        PluginManifestCache().fastValidate(
          root,
          scan,
          parallelism = 1,
          cancelIfRequested = () => throw CancellationException("foreground work")
        )
      }
    finally
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
  }

  test("fast validation falls back when cached manifest lacks directory metadata") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    try
      val scan = ch.jevans.sc4menu.scan.PluginScanResult(
        files = Vector(plugin(root, "a.dat", PluginFileKind.Dat, PluginFileState.Enabled, 10, 100)),
        diagnostics = Vector.empty
      )

      val validated = PluginManifestCache().fastValidate(root, scan)

      assertEquals(validated.status, PluginManifestFastValidationStatus.Unavailable)
    finally
      Files.deleteIfExists(root)
  }

  test("fast validation detects plugin folder additions via directory metadata") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))
      Files.setLastModifiedTime(root.resolve("a.dat"), FileTime.fromMillis(2000))
      Files.setLastModifiedTime(root, FileTime.fromMillis(1000))
      val scan = PluginScannerForTest.scanLike(root)
      Files.write(root.resolve("b.dat"), Array[Byte](2))
      Files.setLastModifiedTime(root, FileTime.fromMillis(3000))

      val validated = PluginManifestCache().fastValidate(root, scan)

      assertEquals(validated.status, PluginManifestFastValidationStatus.Changed)
      assertEquals(validated.checkedFiles, 0)
      assertEquals(validated.fileParallelism, 0)
    finally
      Files.deleteIfExists(root.resolve("b.dat"))
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
  }

  test("fast validation reconciles an atomic managed-project save without treating it as plugin drift") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val output = root.resolve("zz_sc4-menu-builder")
    try
      Files.createDirectory(output)
      Files.write(output.resolve("sc4-menu-builder-patches.dat"), Array[Byte](1, 2, 3))
      val projectPath = ManagedProjectStore.defaultPath(output)
      assertEquals(ManagedProjectStore.save(ManagedMenuProject.empty("before"), projectPath), Right(()))
      val scan = PluginScannerForTest.scanLike(root)

      assertEquals(ManagedProjectStore.save(ManagedMenuProject.empty("after"), projectPath), Right(()))
      val cachedOutput = scan.directories.find(_.relativePath == Path.of("zz_sc4-menu-builder")).get
      Files.setLastModifiedTime(output, FileTime.fromMillis(cachedOutput.modifiedMillis + 2000L))

      val validated = PluginManifestCache().fastValidate(root, scan, includeDisabled = true)

      assertEquals(validated.status, PluginManifestFastValidationStatus.Verified)
      assertEquals(validated.checkedFiles, 1)
      assertEquals(validated.refreshedDirectories.map(_.relativePath), Vector(Path.of("zz_sc4-menu-builder")))
      assertEquals(validated.refreshedDirectories.head.modifiedMillis, cachedOutput.modifiedMillis + 2000L)
    finally
      Files.deleteIfExists(ManagedProjectStore.defaultPath(output))
      Files.deleteIfExists(output.resolve("sc4-menu-builder-patches.dat"))
      Files.deleteIfExists(output)
      Files.deleteIfExists(root)
  }

  test("fast validation still detects a plugin addition beside an atomic managed-project save") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val output = root.resolve("zz_sc4-menu-builder")
    try
      Files.createDirectory(output)
      Files.write(output.resolve("sc4-menu-builder-patches.dat"), Array[Byte](1, 2, 3))
      val projectPath = ManagedProjectStore.defaultPath(output)
      assertEquals(ManagedProjectStore.save(ManagedMenuProject.empty("before"), projectPath), Right(()))
      val scan = PluginScannerForTest.scanLike(root)

      assertEquals(ManagedProjectStore.save(ManagedMenuProject.empty("after"), projectPath), Right(()))
      Files.write(output.resolve("unexpected.dat"), Array[Byte](4, 5, 6))
      val cachedOutput = scan.directories.find(_.relativePath == Path.of("zz_sc4-menu-builder")).get
      Files.setLastModifiedTime(output, FileTime.fromMillis(cachedOutput.modifiedMillis + 2000L))

      val validated = PluginManifestCache().fastValidate(root, scan, includeDisabled = true)

      assertEquals(validated.status, PluginManifestFastValidationStatus.Changed)
      assert(validated.message.contains("plugin file membership changed"))
      assertEquals(validated.checkedFiles, 0)
    finally
      Files.deleteIfExists(output.resolve("unexpected.dat"))
      Files.deleteIfExists(ManagedProjectStore.defaultPath(output))
      Files.deleteIfExists(output.resolve("sc4-menu-builder-patches.dat"))
      Files.deleteIfExists(output)
      Files.deleteIfExists(root)
  }

  test("saving reconciled directory metadata clears harmless directory-only drift") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val cache = PluginManifestCache(Files.createTempDirectory("sc4-menu-manifest-cache"))
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))
      Files.setLastModifiedTime(root.resolve("a.dat"), FileTime.fromMillis(2000))
      Files.setLastModifiedTime(root, FileTime.fromMillis(1000))
      val cachedScan = PluginScannerForTest.scanLike(root)
      assertEquals(cache.save(root, includeDisabled = true, cachedScan.files, cachedScan.directories), Right(()))

      Files.setLastModifiedTime(root, FileTime.fromMillis(3000))
      val reconciled = cache.fastValidate(root, cachedScan)
      assertEquals(reconciled.status, PluginManifestFastValidationStatus.Verified)
      assertEquals(reconciled.refreshedDirectories.map(_.relativePath), Vector(Path.of("")))
      val refreshedScan = PluginManifestCache.withRefreshedDirectories(cachedScan, reconciled.refreshedDirectories)
      assertEquals(cache.save(root, includeDisabled = true, refreshedScan.files, refreshedScan.directories), Right(()))

      val loaded = cache.load(root, includeDisabled = true).result.get
      val verified = cache.fastValidate(root, loaded)
      assertEquals(verified.status, PluginManifestFastValidationStatus.Verified)
    finally
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
  }

  test("directory reconciliation ignores symbolic links like the authoritative scanner") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    val outside = Files.createTempDirectory("sc4-menu-manifest-symlink-target")
    val linkedFile = root.resolve("linked.dat")
    val linkedDirectory = root.resolve("linked-directory")
    var linksCreated = false
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))
      Files.write(outside.resolve("outside.dat"), Array[Byte](2))
      try
        Files.createSymbolicLink(linkedFile, outside.resolve("outside.dat"))
        Files.createSymbolicLink(linkedDirectory, outside)
        linksCreated = true
      catch
        case _: UnsupportedOperationException | _: java.io.IOException | _: SecurityException => ()

      if linksCreated then
        val scan = PluginScannerForTest.scanLike(root)
        assertEquals(scan.files.map(_.relativePath), Vector(Path.of("a.dat")))
        assertEquals(scan.directories.map(_.relativePath), Vector(Path.of("")))
        val cachedRoot = scan.directories.head
        Files.setLastModifiedTime(root, FileTime.fromMillis(cachedRoot.modifiedMillis + 2000L))

        val validated = PluginManifestCache().fastValidate(root, scan)

        assertEquals(validated.status, PluginManifestFastValidationStatus.Verified)
        assertEquals(validated.refreshedDirectories.map(_.relativePath), Vector(Path.of("")))
    finally
      Files.deleteIfExists(linkedDirectory)
      Files.deleteIfExists(linkedFile)
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
      Files.deleteIfExists(outside.resolve("outside.dat"))
      Files.deleteIfExists(outside)
  }

  test("directory reconciliation rejects membership captured across directory mutation") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))
      val scan = PluginScannerForTest.scanLike(root)
      val cachedRoot = scan.directories.head
      Files.setLastModifiedTime(root, FileTime.fromMillis(cachedRoot.modifiedMillis + 2000L))

      val reconciled =
        PluginManifestCache.reconcileChangedDirectory(
          root,
          scan,
          cachedRoot,
          includeDisabled = true,
          afterListing = () => {
            Files.write(root.resolve("late.dat"), Array[Byte](2))
            Files.setLastModifiedTime(root, FileTime.fromMillis(cachedRoot.modifiedMillis + 4000L))
          }
        )

      assert(reconciled.left.exists(_.contains("changed while its membership was being checked")))
    finally
      Files.deleteIfExists(root.resolve("late.dat"))
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
  }

  test("fast validation detects cached plugin file metadata changes with capped high requested parallelism") {
    val root = Files.createTempDirectory("sc4-menu-manifest-root")
    try
      Files.write(root.resolve("a.dat"), Array[Byte](1))
      Files.setLastModifiedTime(root.resolve("a.dat"), FileTime.fromMillis(2000))
      Files.setLastModifiedTime(root, FileTime.fromMillis(1000))
      val scan = PluginScannerForTest.scanLike(root)
      Files.setLastModifiedTime(root.resolve("a.dat"), FileTime.fromMillis(3000))
      Files.setLastModifiedTime(root, FileTime.fromMillis(1000))

      val validated = PluginManifestCache().fastValidate(root, scan, parallelism = 18)

      assertEquals(validated.status, PluginManifestFastValidationStatus.Changed)
      assertEquals(validated.fileParallelism, PluginManifestCache.FastValidationFileParallelismCap)
    finally
      Files.deleteIfExists(root.resolve("a.dat"))
      Files.deleteIfExists(root)
  }

  private def plugin(
      root: Path,
      relative: String,
      kind: PluginFileKind,
      state: PluginFileState,
      size: Long,
      modified: Long
  ): PluginFile =
    val relativePath = Path.of(relative)
    PluginFile(
      path = root.resolve(relativePath).toAbsolutePath.normalize(),
      relativePath = relativePath,
      kind = kind,
      state = state,
      sizeBytes = size,
      modifiedMillis = modified
    )

  private def directory(root: Path, relative: String, modified: Long): PluginDirectoryMetadata =
    val relativePath = Path.of(relative)
    PluginDirectoryMetadata(
      path = root.resolve(relativePath).toAbsolutePath.normalize(),
      relativePath = relativePath,
      modifiedMillis = modified
    )
end PluginManifestCacheSuite
