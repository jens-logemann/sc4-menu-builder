package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.menu.{MenuTreeEntryCounts, MenuTreeEntrySummary}
import java.io.{ByteArrayOutputStream, DataOutputStream}
import java.nio.file.Files
import scala.jdk.CollectionConverters.*

class TreeEntrySummaryCacheReadOwnershipSuite extends munit.FunSuite:
  private val fingerprint = "test fingerprint"
  private val summary = MenuTreeEntrySummary(Map("0xFire" -> MenuTreeEntryCounts(3, 2)))

  private def header(magic: String, version: Int): Array[Byte] =
    val bytes = ByteArrayOutputStream()
    val out = DataOutputStream(bytes)
    out.writeUTF(magic)
    out.writeInt(version)
    out.close()
    bytes.toByteArray

  for (label, bytes) <- Vector(
    "bad magic" -> header("invalid", TreeEntrySummaryCache.Version),
    "unsupported version" -> header(TreeEntrySummaryCache.Magic, -1),
    "truncated payload" -> header(TreeEntrySummaryCache.Magic, TreeEntrySummaryCache.Version)
  ) do
    test(s"$label read cannot delete a valid replacement published before corruption reporting") {
      withCaches { (cache, other) =>
        Files.write(cache.cachePath, bytes)
        var replacement = Vector.empty[Byte]
        var callbacks = 0
        val loaded = cache.load(fingerprint, () => {
          callbacks += 1
          assertEquals(other.save(fingerprint, summary), Right(()))
          replacement = Files.readAllBytes(cache.cachePath).toVector
        })
        assertEquals(callbacks, 1)
        assertEquals(loaded.status, TreeEntrySummaryCacheStatus.Corrupt)
        assertEquals(loaded.summary, None)
        assert(loaded.message.exists(_.nonEmpty))
        assertEquals(Files.readAllBytes(cache.cachePath).toVector, replacement)
        assertEquals(other.load(fingerprint).summary, Some(summary))
      }
    }

  test("corrupt resolver respects save veto, normal rebuild heals, and explicit clear removes rejected bytes") {
    withCaches { (cache, other) =>
      val bytes = header("invalid", TreeEntrySummaryCache.Version)
      Files.write(cache.cachePath, bytes)
      val rejected = cache.load(fingerprint)
      assertEquals(rejected.status, TreeEntrySummaryCacheStatus.Corrupt)
      assertEquals(cache.load(fingerprint), rejected)
      var builds = 0
      def build(): MenuTreeEntrySummary =
        builds += 1
        summary
      val skipped = cache.loadOrBuildAndSave(fingerprint, () => false)(build())
      assertEquals(skipped.load, rejected)
      assert(skipped.built)
      assert(skipped.saveSkipped)
      assertEquals(skipped.summary, summary)
      assertEquals(skipped.saveMessage, None)
      assertEquals(Files.readAllBytes(cache.cachePath).toVector, bytes.toVector)
      val saved = other.loadOrBuildAndSave(fingerprint)(build())
      assertEquals(builds, 2)
      assert(saved.built)
      assert(!saved.saveSkipped)
      assertEquals(saved.load, rejected)
      assertEquals(saved.saveMessage, None)
      assertEquals(cache.load(fingerprint).summary, Some(summary))
      Files.write(cache.cachePath, bytes)
      assertEquals(cache.load(fingerprint).status, TreeEntrySummaryCacheStatus.Corrupt)
      cache.clear()
      assertEquals(cache.load(fingerprint).status, TreeEntrySummaryCacheStatus.Missing)
    }
  }

  test("missing, valid and mismatched reads bypass corruption reporting") {
    withCaches { (cache, other) =>
      def unexpected(): Unit = fail("Non-corrupt read entered corruption reporting")
      assertEquals(cache.load(fingerprint, unexpected).status, TreeEntrySummaryCacheStatus.Missing)
      assertEquals(other.save(fingerprint, summary), Right(()))
      assertEquals(cache.load(fingerprint, unexpected).status, TreeEntrySummaryCacheStatus.Hit)
      val before = Files.readAllBytes(cache.cachePath).toVector
      assertEquals(cache.load("different", unexpected).status, TreeEntrySummaryCacheStatus.Mismatch)
      assertEquals(Files.readAllBytes(cache.cachePath).toVector, before)
    }
  }

  private def withCaches(body: (TreeEntrySummaryCache, TreeEntrySummaryCache) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-summary-read-ownership")
    val path = root.resolve("summary.bin")
    try body(TreeEntrySummaryCache(path), TreeEntrySummaryCache(path))
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
