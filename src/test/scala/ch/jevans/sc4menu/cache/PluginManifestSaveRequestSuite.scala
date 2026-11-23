package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import java.nio.file.{Files, Path}
import java.util.concurrent.{CancellationException, CountDownLatch, Executors, TimeUnit}
import scala.jdk.CollectionConverters.*

class PluginManifestSaveRequestSuite extends munit.FunSuite:
  test("queued old producer cannot mint a newer save ticket after newer inventory commits") {
    withStores { f =>
      val old = f.prepare()
      try
        assertEquals(f.store.save(f.plugins, true, f.files(2)), Right(()))
        val bytes = Files.readAllBytes(f.path).toVector
        assertEquals(old.run(_.saveInventory(f.files(1)).toEither), Left("Cache write was superseded by a newer successful manifest save"))
        assertEquals(Files.readAllBytes(f.path).toVector, bytes)
      finally old.abandonQueued()
    }
  }

  test("authoritative unchanged acceptance blocks older queued inventory without serialization") {
    withStores { f =>
      assertEquals(f.store.save(f.plugins, true, f.files(2)), Right(()))
      val old = f.prepare()
      val newer = f.prepare()
      try
        val baseline = f.store.load(f.plugins, true).result.get
        var stages = 0
        assertEquals(newer.run(_.saveInventory(baseline.files, baseline.directories, true, _ => stages += 1)), PluginManifestSaveResult.Unchanged)
        assertEquals(stages, 0)
        assert(old.run(_.saveInventory(f.files(1)).toEither).isLeft)
        assertEquals(f.loadedSize, 2L)
      finally { old.abandonQueued(); newer.abandonQueued() }
    }
  }

  test("replacement during unchanged scan forces rewrite with original producer ticket") {
    withStores { f =>
      assertEquals(f.store.save(f.plugins, true, f.files(1)), Right(()))
      val old = f.prepare()
      val newer = f.prepare()
      try
        val baseline = f.store.load(f.plugins, true).result.get
        assertEquals(old.run(_.saveInventory(f.files(2))), PluginManifestSaveResult.Saved)
        assertEquals(f.loadedSize, 2L)
        var stages = 0
        assertEquals(newer.run(_.saveInventory(baseline.files, baseline.directories, true, _ => stages += 1)), PluginManifestSaveResult.Saved)
        assertEquals(stages, 1)
        assertEquals(f.loadedSize, 1L)
      finally { old.abandonQueued(); newer.abandonQueued() }
    }
  }

  test("newer failed producer leaves older physical publication eligible") {
    withStores { f =>
      val old = f.prepare()
      val newer = f.prepare()
      try
        intercept[IllegalStateException](newer.run(_ => throw IllegalStateException("producer failed")))
        assertEquals(old.run(_.saveInventory(f.files(1))), PluginManifestSaveResult.Saved)
        assertEquals(f.loadedSize, 1L)
      finally { old.abandonQueued(); newer.abandonQueued() }
    }
  }

  test("queued abandonment prevents any later calculation or write") {
    withStores { f =>
      val request = f.prepare()
      request.abandonQueued()
      var builds = 0
      intercept[CancellationException](request.run(writer => { builds += 1; writer.saveInventory(f.files(1)) }))
      assertEquals(builds, 0)
      assert(!Files.exists(f.cache))
      request.abandonQueued()
    }
  }

  test("running abandonment retains physical ordering until background completion") {
    withStores { f =>
      val request = f.prepare()
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val running = f.executor.submit(() => request.run(writer => {
        entered.countDown(); require(release.await(5, TimeUnit.SECONDS)); writer.saveInventory(f.files(1))
      }))
      try
        assert(entered.await(5, TimeUnit.SECONDS))
        request.abandonQueued()
        assertEquals(f.store.save(f.plugins, true, f.files(2)), Right(()))
        release.countDown()
        assert(running.get(5, TimeUnit.SECONDS).toEither.isLeft)
        assertEquals(f.loadedSize, 2L)
      finally release.countDown()
    }
  }

  test("settled writer cannot escape its physical run scope or commit twice") {
    withStores { f =>
      val request = f.prepare()
      var escaped: PluginManifestSaveWriter = null
      request.run(writer => { escaped = writer })
      assert(escaped.saveInventory(f.files(1)).toEither.isLeft)
      assert(!Files.exists(f.cache))
      intercept[CancellationException](request.run(_.saveInventory(f.files(1))))
      val next = f.prepare()
      next.run { writer =>
        assertEquals(writer.saveInventory(f.files(2)), PluginManifestSaveResult.Saved)
        assert(writer.saveInventory(f.files(1)).toEither.isLeft)
      }
      assertEquals(f.loadedSize, 2L)
    }
  }

  test("maintenance invalidation rejects unchanged acceptance without creating a profile") {
    withStores { f =>
      val request = f.prepare()
      f.store.clear()
      assertEquals(request.run(_.saveInventory(f.files(1), unchangedFromPreparedBaseline = true)).toEither,
        Left("Cache write was invalidated by cache maintenance"))
      assert(!Files.exists(f.path))
    }
  }

  test("different profiles retain independent original producer tickets") {
    withStores { f =>
      val enabled = f.store.prepareSave(f.plugins, false)
      val all = f.prepare()
      try
        assertEquals(all.run(_.saveInventory(f.files(2))), PluginManifestSaveResult.Saved)
        assertEquals(enabled.run(_.saveInventory(f.files(1))), PluginManifestSaveResult.Saved)
        assertEquals(f.store.load(f.plugins, false).result.get.files.head.sizeBytes, 1L)
        assertEquals(f.loadedSize, 2L)
      finally { enabled.abandonQueued(); all.abandonQueued() }
    }
  }

  test("abandoning a queued producer does not wait for a peer's physical commit") {
    withStores { f =>
      val peer = PluginManifestCache.saveOrdering.reserve(f.path)
      val queued = f.prepare()
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val closed = CountDownLatch(1)
      val committing = f.executor.submit(() => peer.commit(() => {
        entered.countDown(); require(release.await(5, TimeUnit.SECONDS))
      }))
      val abandoning = Thread(() => { queued.abandonQueued(); closed.countDown() })
      try
        assert(entered.await(5, TimeUnit.SECONDS))
        abandoning.start()
        assert(closed.await(1, TimeUnit.SECONDS), "Queued UI retirement must not wait on another writer's IO")
      finally
        release.countDown()
        abandoning.join(5000)
        committing.get(5, TimeUnit.SECONDS)
        queued.abandonQueued()
        peer.close()
    }
  }

  private class Fixture:
    val root = Files.createTempDirectory("sc4-manifest-prepared")
    val plugins = root.resolve("plugins")
    val cache = root.resolve("cache")
    val store = PluginManifestCache(cache)
    val path = store.pathFor(plugins, true)
    val executor = Executors.newSingleThreadExecutor()
    def files(size: Long): Vector[PluginFile] =
      Vector(PluginFile(plugins.resolve("out.dat"), Path.of("out.dat"), PluginFileKind.Dat, PluginFileState.Enabled, size, 1))
    def prepare(): PluginManifestSaveRequest = store.prepareSave(plugins, true)
    def loadedSize: Long =
      val loaded = store.load(plugins, true)
      assertEquals(loaded.status, PluginManifestCacheStatus.Hit)
      loaded.result.get.files.head.sizeBytes

  private def withStores(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally
      f.executor.shutdownNow()
      require(f.executor.awaitTermination(5, TimeUnit.SECONDS))
      val stream = Files.walk(f.root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
