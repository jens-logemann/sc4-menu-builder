package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.menu.{MenuTreeEntryCounts, MenuTreeEntrySummary}
import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicReference
import scala.jdk.CollectionConverters.*

class TreeEntrySummaryCacheWriteOwnershipSuite extends munit.FunSuite:
  private val fingerprint = "test fingerprint"

  test("same-path writers stage independently and each successful commit publishes its own payload") {
    withStores { f =>
      val staged = CountDownLatch(1)
      val release = CountDownLatch(1)
      val stagedBytes = AtomicReference[Array[Byte]]()
      val first = f.executor.submit(() => f.store.save(fingerprint, summary(1), path => {
        stagedBytes.set(Files.readAllBytes(path))
        staged.countDown()
        require(release.await(5, TimeUnit.SECONDS))
      }))
      try
        await(staged)
        assertEquals(f.other.save(fingerprint, summary(2)), Right(()))
        assertEquals(f.loadedSummary, summary(2))
        release.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Right(()))
        assertEquals(f.loadedSummary, summary(1))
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
      val first = f.executor.submit(() => f.store.save(fingerprint, summary(1), _ => {
        bothStaged.countDown()
        require(failFirst.await(5, TimeUnit.SECONDS))
        throw IllegalStateException("first staging failed")
      }))
      val second = f.executor.submit(() => f.other.save(fingerprint, summary(2), path => {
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
        assertEquals(f.loadedSummary, summary(2))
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
      val first = f.executor.submit(() => f.store.save(fingerprint, summary(1), checkpoint))
      val second = f.executor.submit(() => f.other.save(fingerprint, summary(2), checkpoint))
      try
        await(bothStaged)
        f.store.clear()
        release.countDown()
        assertEquals(first.get(5, TimeUnit.SECONDS), Left("Cache write was invalidated by cache maintenance"))
        assertEquals(second.get(5, TimeUnit.SECONDS), Left("Cache write was invalidated by cache maintenance"))
        assertEquals(f.store.load(fingerprint).status, TreeEntrySummaryCacheStatus.Missing)
        assertEquals(f.remainingFiles, Vector.empty)
        assertEquals(f.other.save(fingerprint, summary(3)), Right(()))
        assertEquals(f.loadedSummary, summary(3))
        assertEquals(f.remainingFiles, Vector(f.path))
      finally release.countDown()
    }
  }

  test("staging failure retains previous committed bytes and removes only its temporary file") {
    withStores { f =>
      assertEquals(f.store.save(fingerprint, summary(1)), Right(()))
      val before = Files.readAllBytes(f.path).toVector
      assertEquals(f.other.save(fingerprint, summary(3), _ => throw IllegalStateException("staging failed")), Left("staging failed"))
      assertEquals(Files.readAllBytes(f.path).toVector, before)
      assertEquals(f.loadedSummary, summary(1))
      assertEquals(f.remainingFiles, Vector(f.path))
    }
  }

  private def summary(count: Int): MenuTreeEntrySummary =
    MenuTreeEntrySummary(Map("0xFire" -> MenuTreeEntryCounts(count, count)))

  private class Fixture:
    val root = Files.createTempDirectory("sc4-summary-write-ownership")
    val path = root.resolve("summary.bin")
    val store = TreeEntrySummaryCache(path)
    val other = TreeEntrySummaryCache(path)
    val executor = Executors.newFixedThreadPool(2)
    def loadedSummary: MenuTreeEntrySummary =
      val loaded = store.load(fingerprint)
      assertEquals(loaded.status, TreeEntrySummaryCacheStatus.Hit)
      loaded.summary.get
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
