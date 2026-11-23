package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.DbpfPackageIndexResult
import ch.jevans.sc4menu.menu.{CoreMenuIconResolution, CoreMenuIconResolver}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginScanResult, ScanDiagnostic}
import ch.jevans.sc4menu.testing.CoreMenuIconFixture

import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}

class CoreMenuIconCacheSuite extends munit.FunSuite:
  private def withGame(body: (Path, Path) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-core-icons")
    val game = root.resolve("game")
    try
      CoreMenuIconFixture.writeGame(game)
      body(game, root.resolve("cache.bin"))
    finally CoreMenuIconFixture.deleteTree(root)

  test("extracts synthetic game art once, then reloads byte-identical icons without resolver IO") {
    withGame { (game, path) =>
      val (scan, index) = CoreMenuIconFixture.indexed(game)
      var calls = 0
      val cache = CoreMenuIconCache(path, packages => { calls += 1; CoreMenuIconResolver.resolve(packages) })
      val before = scan.files.map(file => Files.readAllBytes(file.path).toVector)
      val cold = cache.refresh(Some(game), scan, index)
      assertEquals(cold.status, CoreMenuIconCacheStatus.Missing)
      assertEquals(cold.icons.parentIcons.size, 18)
      assertEquals(cold.icons.groupIcons.size, 5)
      assertEquals(cold.icons.diagnostics, Vector.empty)
      val warm = cache.refresh(Some(game), scan, index)
      assertEquals(warm.status, CoreMenuIconCacheStatus.Hit)
      assertEquals(calls, 1)
      assertEquals(warm.icons.parentIcons.view.mapValues(_.bytes.toVector).toMap, cold.icons.parentIcons.view.mapValues(_.bytes.toVector).toMap)
      assertEquals(warm.icons.groupIcons.view.mapValues(_.bytes.toVector).toMap, cold.icons.groupIcons.view.mapValues(_.bytes.toVector).toMap)
      assertEquals(scan.files.map(file => Files.readAllBytes(file.path).toVector), before)
    }
  }

  test("legacy core artwork without resource-read semantics regenerates once") {
    withGame { (game, path) =>
      val (scan, index) = CoreMenuIconFixture.indexed(game)
      var calls = 0
      val cache = CoreMenuIconCache(path, packages => { calls += 1; CoreMenuIconResolver.resolve(packages) })
      cache.refresh(Some(game), scan, index)
      // Independent pre-Q10 v1 fingerprint: retain valid image payload bytes so
      // regeneration must be caused by semantic mismatch, not corrupt artwork.
      val digest = java.security.MessageDigest.getInstance("SHA-256")
      def oldField(value: String): Unit = CacheBinaryCodecs.updateDigest(digest, value)
      oldField("SC4MB_CORE_MENU_ICONS")
      oldField("1")
      oldField(game.toAbsolutePath.normalize().toString)
      scan.files.foreach { file =>
        Vector(file.path.toAbsolutePath.normalize().toString, file.relativePath.toString,
          file.kind.toString, file.state.toString, file.sizeBytes.toString, file.modifiedMillis.toString).foreach(oldField)
      }
      (ch.jevans.sc4menu.menu.CoreMenuIconCatalog.ParentIconDescriptors ++
        ch.jevans.sc4menu.menu.CoreMenuIconCatalog.GroupIconDescriptors).foreach { case (key, descriptor) =>
        oldField(key)
        oldField(descriptor.entryTgi.display)
      }
      val legacyFingerprint = digest.digest().map(byte => f"${byte & 0xff}%02x").mkString
      val input = new java.io.DataInputStream(new java.io.ByteArrayInputStream(Files.readAllBytes(path)))
      val magic = input.readUTF()
      val version = input.readInt()
      input.readUTF()
      val payload = input.readAllBytes()
      input.close()
      val bytes = new java.io.ByteArrayOutputStream()
      val output = new java.io.DataOutputStream(bytes)
      output.writeUTF(magic)
      output.writeInt(version)
      output.writeUTF(legacyFingerprint)
      output.write(payload)
      output.close()
      Files.write(path, bytes.toByteArray)
      assertEquals(cache.refresh(Some(game), scan, index).status, CoreMenuIconCacheStatus.Mismatch)
      assertEquals(cache.refresh(Some(game), scan, index).status, CoreMenuIconCacheStatus.Hit)
      assertEquals(calls, 2)
    }
  }

  test("invalidates on configured source, core membership, size, and modification time changes") {
    withGame { (game, path) =>
      val (scan, index) = CoreMenuIconFixture.indexed(game)
      val cache = CoreMenuIconCache(path)
      val mutations = Vector(
        Some(game.resolve("other")) -> scan,
        Some(game) -> scan.copy(files = scan.files.dropRight(1)),
        Some(game) -> scan.copy(files = scan.files :+ scan.files.last.copy(path = game.resolve("extra.dat"))),
        Some(game) -> scan.copy(files = scan.files.updated(0, scan.files.head.copy(sizeBytes = scan.files.head.sizeBytes + 1))),
        Some(game) -> scan.copy(files = scan.files.updated(0, scan.files.head.copy(modifiedMillis = scan.files.head.modifiedMillis + 1)))
      )
      mutations.foreach { case (source, changedScan) =>
        cache.refresh(Some(game), scan, index)
        assertEquals(cache.refresh(source, changedScan, index).status, CoreMenuIconCacheStatus.Mismatch)
      }
    }
  }

  test("missing game data never reuses artwork from an earlier installation") {
    withGame { (game, path) =>
      val (scan, index) = CoreMenuIconFixture.indexed(game)
      val cache = CoreMenuIconCache(path)
      cache.refresh(Some(game), scan, index)
      val missing = cache.refresh(None, PluginScanResult(Vector.empty, Vector.empty), DbpfPackageIndexResult(Vector.empty, Vector.empty))
      assert(missing.icons.parentIcons.isEmpty)
      assert(missing.icons.groupIcons.isEmpty)
    }
  }

  test("truncation, changed image bytes and oversized image lengths regenerate the cache") {
    withGame { (game, path) =>
      val (scan, index) = CoreMenuIconFixture.indexed(game)
      var calls = 0
      val cache = CoreMenuIconCache(path, packages => { calls += 1; CoreMenuIconResolver.resolve(packages) })
      cache.refresh(Some(game), scan, index)
      val good = Files.readAllBytes(path)
      val image = CoreMenuIconFixture.png()
      val offset = good.indices.find(i => i + image.length <= good.length && good.slice(i, i + image.length).sameElements(image)).get
      val corruptImage = good.clone()
      corruptImage(offset + image.length - 1) = (corruptImage(offset + image.length - 1) ^ 1).toByte
      val oversized = good.clone()
      java.nio.ByteBuffer.wrap(oversized, offset - 4, 4).putInt(Int.MaxValue)
      Vector(good.take(16), corruptImage, oversized).foreach { broken =>
        Files.write(path, broken)
        assertEquals(cache.refresh(Some(game), scan, index).status, CoreMenuIconCacheStatus.Corrupt)
        assertEquals(cache.refresh(Some(game), scan, index).status, CoreMenuIconCacheStatus.Hit)
      }
      assertEquals(calls, 4)
    }
  }

  test("index or extraction diagnostics are retried rather than persisted") {
    withGame { (game, path) =>
      val (scan, index) = CoreMenuIconFixture.indexed(game)
      val warning = ScanDiagnostic(Some(game), DiagnosticSeverity.Warning, "temporary read failure")
      val cache = CoreMenuIconCache(path)
      val failed = cache.refresh(Some(game), scan, index.copy(diagnostics = Vector(warning)))
      assertEquals(failed.icons.parentIcons.size, 18)
      assert(!Files.exists(path))
      val failedResolver = CoreMenuIconCache(path, _ => CoreMenuIconResolution(Map.empty, Map.empty, Vector(warning)))
      failedResolver.refresh(Some(game), scan, index)
      assert(!Files.exists(path))
      assertEquals(cache.refresh(Some(game), scan, index).status, CoreMenuIconCacheStatus.Missing)
      assertEquals(cache.refresh(Some(game), scan, index).status, CoreMenuIconCacheStatus.Hit)
    }
  }

  test("an unwritable cache preserves extracted icons and reports the save failure") {
    withGame { (game, path) =>
      val (scan, index) = CoreMenuIconFixture.indexed(game)
      Files.createDirectory(path)
      val result = CoreMenuIconCache(path).refresh(Some(game), scan, index)
      assertEquals(result.icons.parentIcons.size, 18)
      assert(result.icons.diagnostics.exists(_.message.contains("Could not save core menu icon cache")))
    }
  }

  test("maintenance during extraction cannot repopulate the cleared cache") {
    withGame { (game, path) =>
      val (scan, index) = CoreMenuIconFixture.indexed(game)
      val started = CountDownLatch(1)
      val proceed = CountDownLatch(1)
      val cache = CoreMenuIconCache(path, packages =>
        started.countDown()
        if !proceed.await(10, TimeUnit.SECONDS) then throw IllegalStateException("timed out")
        CoreMenuIconResolver.resolve(packages)
      )
      val executor = java.util.concurrent.Executors.newSingleThreadExecutor()
      try
        val future = executor.submit(new java.util.concurrent.Callable[CoreMenuIconCacheResult]:
          def call(): CoreMenuIconCacheResult = cache.refresh(Some(game), scan, index)
        )
        assert(started.await(10, TimeUnit.SECONDS))
        cache.clear()
        proceed.countDown()
        val result = future.get(10, TimeUnit.SECONDS)
        assertEquals(result.icons.parentIcons.size, 18)
        assert(!Files.exists(path))
        assert(result.icons.diagnostics.exists(_.message.contains("invalidated by cache maintenance")))
      finally
        proceed.countDown()
        executor.shutdownNow()
    }
  }
