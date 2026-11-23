package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.menu.{MenuTreeEntryCounts, MenuTreeEntrySummary}
import java.io.{ByteArrayOutputStream, DataOutputStream}
import java.lang.management.ManagementFactory
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import scala.jdk.CollectionConverters.*

class TreeEntrySummaryCacheDecodeSuite extends munit.FunSuite:
  private val fingerprint = "decode fixture"

  test("tiny truncated string does not allocate its declared 8 MiB payload") {
    withCache { cache =>
      // Warm the normal load path before measuring only this bounded malformed load.
      assertEquals(cache.save(fingerprint, MenuTreeEntrySummary.Empty), Right(()))
      assertEquals(cache.load(fingerprint).status, TreeEntrySummaryCacheStatus.Hit)
      Files.write(cache.cachePath, payload { output =>
        output.writeInt(1)
        output.writeInt(8 * 1024 * 1024)
        output.writeInt(2)
        output.writeInt(1)
      })
      val platformBean = ManagementFactory.getThreadMXBean
      assume(platformBean.isInstanceOf[com.sun.management.ThreadMXBean], "Thread allocation counters unavailable")
      val bean = platformBean.asInstanceOf[com.sun.management.ThreadMXBean]
      assume(bean.isThreadAllocatedMemorySupported, "Thread allocation counters unsupported")
      if !bean.isThreadAllocatedMemoryEnabled then bean.setThreadAllocatedMemoryEnabled(true)
      val threadId = Thread.currentThread().threadId()
      val before = bean.getThreadAllocatedBytes(threadId)
      val loaded = cache.load(fingerprint)
      val allocated = bean.getThreadAllocatedBytes(threadId) - before
      assertEquals(loaded.status, TreeEntrySummaryCacheStatus.Corrupt)
      assert(allocated < 1024 * 1024, s"Tiny malformed load allocated $allocated bytes")
    }
  }

  test("valid v10 bytes preserve empty, Unicode and strings larger than the read buffer") {
    withCache { cache =>
      val rows = Vector(
        "" -> MenuTreeEntryCounts(0, 0),
        "消防 🚒" -> MenuTreeEntryCounts(3, 2),
        ("Long parent " * 2000) -> MenuTreeEntryCounts(Int.MaxValue, Int.MaxValue)
      )
      val expected = MenuTreeEntrySummary(rows.toMap)
      val bytes = payload { output =>
        output.writeInt(rows.size)
        rows.sortBy(_._1).foreach { (parent, counts) =>
          val encoded = parent.getBytes(StandardCharsets.UTF_8)
          output.writeInt(encoded.length)
          output.write(encoded)
          output.writeInt(counts.totalEntries)
          output.writeInt(counts.installedEntries)
        }
      }
      Files.write(cache.cachePath, bytes)
      assertEquals(cache.load(fingerprint).summary, Some(expected))
      assertEquals(cache.save(fingerprint, expected), Right(()))
      assertEquals(Files.readAllBytes(cache.cachePath).toVector, bytes.toVector)
      assertEquals(cache.load(fingerprint).summary, Some(expected))
    }
  }

  for size <- Vector(-1, 5, Int.MaxValue) do
    test(s"invalid or truncated string length $size is rejected against actual file bytes") {
      withCache { cache =>
        val bytes = payload { output =>
          output.writeInt(1)
          output.writeInt(size)
          output.writeByte(1)
        }
        Files.write(cache.cachePath, bytes)
        val loaded = cache.load(fingerprint)
        assertEquals(loaded.status, TreeEntrySummaryCacheStatus.Corrupt)
        assertEquals(loaded.summary, None)
        assert(loaded.message.exists(_.nonEmpty))
        if size >= 0 then assert(loaded.message.exists(_.contains("only 1 remain")))
        assertEquals(Files.readAllBytes(cache.cachePath).toVector, bytes.toVector)
      }
    }

  test("a mismatched fingerprint bypasses an oversized payload and a matching empty map still loads") {
    withCache { cache =>
      val bytes = payload { output =>
        output.writeInt(1)
        output.writeInt(Int.MaxValue)
      }
      Files.write(cache.cachePath, bytes)
      assertEquals(cache.load("different fingerprint").status, TreeEntrySummaryCacheStatus.Mismatch)
      assertEquals(Files.readAllBytes(cache.cachePath).toVector, bytes.toVector)
      assertEquals(cache.save(fingerprint, MenuTreeEntrySummary.Empty), Right(()))
      assertEquals(cache.load(fingerprint).summary, Some(MenuTreeEntrySummary.Empty))
    }
  }

  private def payload(body: DataOutputStream => Unit): Array[Byte] =
    val bytes = ByteArrayOutputStream()
    val output = DataOutputStream(bytes)
    output.writeUTF(TreeEntrySummaryCache.Magic)
    output.writeInt(TreeEntrySummaryCache.Version)
    output.writeUTF(fingerprint)
    body(output)
    output.close()
    bytes.toByteArray

  private def withCache(body: TreeEntrySummaryCache => Unit): Unit =
    val root = Files.createTempDirectory("sc4-summary-decode")
    try body(TreeEntrySummaryCache(root.resolve("summary.bin")))
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
