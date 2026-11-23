package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import scala.jdk.CollectionConverters.*

class PluginManifestCacheWriteOwnershipSuite extends munit.FunSuite:
  test("failed writer cannot consume or clean another manifest stage") {
    withStores { f =>
      val bothStaged = CountDownLatch(2)
      val failFirst = CountDownLatch(1)
      val commitSecond = CountDownLatch(1)
      val firstPath = AtomicReference[Path]()
      val secondPath = AtomicReference[Path]()
      val first = f.executor.submit(() => f.save(1, path => {
        firstPath.set(path); bothStaged.countDown(); require(failFirst.await(5, TimeUnit.SECONDS))
        throw IllegalStateException("first stage failed")
      }))
      val second = f.executor.submit(() => f.otherSave(2, path => {
        secondPath.set(path); bothStaged.countDown(); require(commitSecond.await(5, TimeUnit.SECONDS))
      }))
      try
        await(bothStaged)
        failFirst.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Left("first stage failed"))
        commitSecond.countDown()
        assertEquals(second.get(5, TimeUnit.SECONDS), Right(()))
        assert(firstPath.get() != secondPath.get(), "Writers must own distinct stages")
        assertEquals(f.loadedSize, 2L)
        assertEquals(f.remainingFiles, Vector(f.path))
      finally { failFirst.countDown(); commitSecond.countDown() }
    }
  }

  test("older staged manifest cannot replace newer successful inventory") {
    withStores { f =>
      val staged = CountDownLatch(1)
      val release = CountDownLatch(1)
      val first = f.executor.submit(() => f.save(1, _ => { staged.countDown(); require(release.await(5, TimeUnit.SECONDS)) }))
      try
        await(staged)
        assertEquals(f.otherSave(2), Right(()))
        val newerBytes = Files.readAllBytes(f.path).toVector
        release.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Left("Cache write was superseded by a newer successful manifest save"))
        assertEquals(Files.readAllBytes(f.path).toVector, newerBytes)
        assertEquals(f.loadedSize, 2L)
        assertEquals(f.remainingFiles, Vector(f.path))
      finally release.countDown()
    }
  }

  test("newer failed manifest save does not revoke an older staged save") {
    withStores { f =>
      val staged = CountDownLatch(1)
      val release = CountDownLatch(1)
      val first = f.executor.submit(() => f.save(1, _ => { staged.countDown(); require(release.await(5, TimeUnit.SECONDS)) }))
      try
        await(staged)
        assertEquals(f.otherSave(2, _ => throw IllegalStateException("newer failed")), Left("newer failed"))
        release.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Right(()))
        assertEquals(f.loadedSize, 1L)
        assertEquals(f.remainingFiles, Vector(f.path))
      finally release.countDown()
    }
  }

  test("maintenance invalidation rejects held writers and cleans owned stages") {
    withStores { f =>
      val bothStaged = CountDownLatch(2)
      val release = CountDownLatch(1)
      def hold(path: Path): Unit = { bothStaged.countDown(); require(release.await(5, TimeUnit.SECONDS)) }
      val first = f.executor.submit(() => f.save(1, hold))
      val second = f.executor.submit(() => f.otherSave(2, hold))
      try
        await(bothStaged)
        f.store.clear()
        release.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Left("Cache write was invalidated by cache maintenance"))
        assertEquals(second.get(5, TimeUnit.SECONDS), Left("Cache write was invalidated by cache maintenance"))
        assertEquals(f.remainingFiles, Vector.empty)
        assertEquals(f.otherSave(3), Right(()))
        assertEquals(f.loadedSize, 3L)
      finally release.countDown()
    }
  }

  test("independent profiles do not supersede held inventory") {
    withStores { f =>
      val staged = CountDownLatch(1)
      val release = CountDownLatch(1)
      val first = f.executor.submit(() => f.save(1, _ => { staged.countDown(); require(release.await(5, TimeUnit.SECONDS)) }))
      try
        await(staged)
        assertEquals(f.other.save(f.plugins, false, f.files(2)), Right(()))
        release.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Right(()))
        assertEquals(f.loadedSize, 1L)
        assertEquals(f.other.load(f.plugins, false).result.get.files.head.sizeBytes, 2L)
      finally release.countDown()
    }
  }

  test("failed staging preserves committed bytes and removes only its stage") {
    withStores { f =>
      assertEquals(f.save(1), Right(()))
      val bytes = Files.readAllBytes(f.path).toVector
      assertEquals(f.otherSave(2, _ => throw IllegalStateException("stage failed")), Left("stage failed"))
      assertEquals(Files.readAllBytes(f.path).toVector, bytes)
      assertEquals(f.remainingFiles, Vector(f.path))
    }
  }

  private class Fixture:
    val root = Files.createTempDirectory("sc4-manifest-ownership")
    val plugins = root.resolve("plugins")
    val cache = root.resolve("cache")
    val store = PluginManifestCache(cache)
    val other = PluginManifestCache(cache)
    val path = store.pathFor(plugins, true)
    val executor = Executors.newFixedThreadPool(2)
    def files(size: Long): Vector[PluginFile] =
      Vector(PluginFile(plugins.resolve("out.dat"), Path.of("out.dat"), PluginFileKind.Dat, PluginFileState.Enabled, size, 1))
    def save(size: Long, checkpoint: Path => Unit = _ => ()): Either[String, Unit] =
      store.save(plugins, true, files(size), Vector.empty, checkpoint)
    def otherSave(size: Long, checkpoint: Path => Unit = _ => ()): Either[String, Unit] =
      other.save(plugins, true, files(size), Vector.empty, checkpoint)
    def loadedSize: Long =
      val loaded = store.load(plugins, true)
      assertEquals(loaded.status, PluginManifestCacheStatus.Hit)
      loaded.result.get.files.head.sizeBytes
    def remainingFiles: Vector[Path] =
      if !Files.exists(cache) then return Vector.empty
      val stream = Files.list(cache)
      try stream.iterator().asScala.toVector.sortBy(_.toString)
      finally stream.close()

  private def withStores(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally
      f.executor.shutdownNow()
      require(f.executor.awaitTermination(5, TimeUnit.SECONDS))
      val stream = Files.walk(f.root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()

  private def await(latch: CountDownLatch): Unit =
    assert(latch.await(5, TimeUnit.SECONDS), "manifest stage checkpoint timed out")
