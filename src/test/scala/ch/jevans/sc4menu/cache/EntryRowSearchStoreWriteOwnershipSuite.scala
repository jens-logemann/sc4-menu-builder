package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.menu.{EntryDisplayKey, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import scala.jdk.CollectionConverters.*

class EntryRowSearchStoreWriteOwnershipSuite extends munit.FunSuite:
  private val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))

  test("same-path writers stage independently and each successful commit publishes its own payload") {
    withStores { f =>
      val staged = CountDownLatch(1)
      val release = CountDownLatch(1)
      val stagedBytes = AtomicReference[Array[Byte]]()
      val first = f.executor.submit(() => f.store.save(index("first"), path => {
        stagedBytes.set(Files.readAllBytes(path))
        staged.countDown()
        require(release.await(5, TimeUnit.SECONDS))
      }))
      try
        await(staged)
        assertEquals(f.other.saveFull(Vector(EntryRowSearchFact(key, "second"))), Right(()))
        assertEquals(f.loadedText, "second")
        release.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Right(()))
        assertEquals(f.loadedText, "first")
        assertEquals(Files.readAllBytes(f.path).toVector, stagedBytes.get().toVector)
        assertEquals(f.remainingFiles, Vector(f.path))
      finally release.countDown()
    }
  }

  test("failed staged writer cannot delete another writer's staged payload") {
    withStores { f =>
      val bothStaged = CountDownLatch(2)
      val failFirst = CountDownLatch(1)
      val commitSecond = CountDownLatch(1)
      val stagedBytes = AtomicReference[Array[Byte]]()
      val first = f.executor.submit(() => f.store.save(index("first"), _ => {
        bothStaged.countDown()
        require(failFirst.await(5, TimeUnit.SECONDS))
        throw IllegalStateException("first staging failed")
      }))
      val second = f.executor.submit(() => f.other.save(index("second"), path => {
        stagedBytes.set(Files.readAllBytes(path))
        bothStaged.countDown()
        require(commitSecond.await(5, TimeUnit.SECONDS))
      }))
      try
        await(bothStaged)
        failFirst.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Left("first staging failed"))
        commitSecond.countDown()
        assertEquals(second.get(5, TimeUnit.SECONDS), Right(()))
        assertEquals(f.loadedText, "second")
        assertEquals(Files.readAllBytes(f.path).toVector, stagedBytes.get().toVector)
        assertEquals(f.remainingFiles, Vector(f.path))
      finally
        failFirst.countDown()
        commitSecond.countDown()
    }
  }

  test("clear rejects both staged writers and their private temporary files are cleaned") {
    withStores { f =>
      val bothStaged = CountDownLatch(2)
      val release = CountDownLatch(1)
      def checkpoint(path: Path): Unit =
        bothStaged.countDown()
        require(release.await(5, TimeUnit.SECONDS))
      val first = f.executor.submit(() => f.store.save(index("first"), checkpoint))
      val second = f.executor.submit(() => f.other.save(index("second"), checkpoint))
      try
        await(bothStaged)
        f.store.clear()
        release.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Left("Cache write was invalidated by cache maintenance"))
        assertEquals(second.get(5, TimeUnit.SECONDS), Left("Cache write was invalidated by cache maintenance"))
        assertEquals(f.store.loadFull().status, EntryRowSearchCacheStatus.Missing)
        assertEquals(f.remainingFiles, Vector.empty)
        assertEquals(f.other.saveFull(Vector(EntryRowSearchFact(key, "fresh"))), Right(()))
        assertEquals(f.loadedText, "fresh")
        assertEquals(f.remainingFiles, Vector(f.path))
      finally release.countDown()
    }
  }

  test("staging failure retains previous committed bytes and removes only its temporary file") {
    withStores { f =>
      assertEquals(f.store.saveFull(Vector(EntryRowSearchFact(key, "previous"))), Right(()))
      val before = Files.readAllBytes(f.path).toVector
      assertEquals(f.other.save(index("failed"), _ => throw IllegalStateException("staging failed")), Left("staging failed"))
      assertEquals(Files.readAllBytes(f.path).toVector, before)
      assertEquals(f.loadedText, "previous")
      assertEquals(f.remainingFiles, Vector(f.path))
    }
  }

  private def index(text: String): EntryRowSearchIndex =
    EntryRowSearchIndex(
      EntryRowSearchStore.stableFingerprint(Vector.empty), EntryRowSearchCoverage.Full,
      Map(key -> EntryRowSearchFact(key, text)),
      rowSnapshotFingerprint = EntryRowSearchStore.rowSnapshotFingerprint(Vector.empty, "")
    )

  private class Fixture:
    val root = Files.createTempDirectory("sc4-row-write-ownership")
    val path = root.resolve("rows.bin")
    val store = EntryRowSearchStore(Vector.empty, path)
    val other = EntryRowSearchStore(Vector.empty, path)
    val executor = Executors.newFixedThreadPool(2)
    def loadedText: String =
      val loaded = store.loadFull()
      assertEquals(loaded.status, EntryRowSearchCacheStatus.Hit)
      loaded.index.get.factsByKey(key).searchText
    def remainingFiles: Vector[Path] =
      val stream = Files.list(root)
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
    val reached = latch.await(5, TimeUnit.SECONDS)
    assert(reached, "Staging checkpoint timed out")
