package ch.jevans.sc4menu.cache

import java.io.{DataInputStream, DataOutputStream}
import java.nio.file.{Files, Path}
import java.util.concurrent.CancellationException

class CacheCheckpointReporterSuite extends munit.FunSuite:
  private object StringCodec extends ShardedCacheCodec[String]:
    def read(in: DataInputStream): String = in.readUTF()
    def write(out: DataOutputStream, value: String): Unit = out.writeUTF(value)

  private def session(root: Path, keys: Vector[String] = Vector.empty): ShardedCacheSession[String] =
    ShardedCacheStore.open(root, "REPORTER", 1, keys, StringCodec)

  private def fixture(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("sc4-checkpoint-reporter")
    try body(root)
    finally ShardedCacheStore.deleteTree(root)

  test("clean checkpoint skips message evaluation and callbacks") {
    fixture { root =>
      val reporter = CacheCheckpointReporter(session(root), _ => fail("progress"), () => fail("cancel"))
      reporter.flush(throw AssertionError("message"))
      assertEquals(reporter.snapshot, CacheCheckpointTotals(0L, 0, 0, 0))
      assert(!Files.exists(root.resolve("shards")))
    }
  }

  test("progress follows cancellation and dirty accounting observes callback changes") {
    fixture { root =>
      val cache = session(root)
      cache.put("aa-one", "one")
      val events = scala.collection.mutable.ArrayBuffer.empty[String]
      val reporter = CacheCheckpointReporter(cache, message => {
        events += message
        cache.put("bb-two", "two")
      }, () => events += "cancel")
      reporter.flush("progress")
      assertEquals(events.toVector, Vector("cancel", "progress"))
      val totals = reporter.snapshot
      assertEquals((totals.flushes, totals.dirtyShards, totals.failures), (1, 2, 0))
      assertEquals(totals.span("checkpoint").details,
        Vector("flushes" -> "1", "dirtyShards" -> "2", "status" -> "ok", "flushFailures" -> "0"))
      val reopened = session(root, Vector("aa-one", "bb-two"))
      assertEquals(reopened.get("aa-one"), Some("one"))
      assertEquals(reopened.get("bb-two"), Some("two"))
    }
  }

  test("callback exceptions propagate before persistence or telemetry and allow retry") {
    fixture { root =>
      val cache = session(root)
      cache.put("aa-one", "one")
      val cancelled = CancellationException("cancelled")
      var cancel = true
      var rejectProgress = false
      val rejected = IllegalStateException("observer")
      val reporter = CacheCheckpointReporter(cache, _ => {
        if rejectProgress then throw rejected
      }, () => if cancel then throw cancelled)
      assert(intercept[CancellationException](reporter.flush("checkpoint")) eq cancelled)
      cancel = false
      rejectProgress = true
      assert(intercept[IllegalStateException](reporter.flush("checkpoint")) eq rejected)
      assertEquals(reporter.snapshot, CacheCheckpointTotals(0L, 0, 0, 0))
      assertEquals(cache.dirtyShardCount, 1)
      assert(!Files.exists(root.resolve("shards")))
      rejectProgress = false
      reporter.flush("checkpoint")
      assertEquals(reporter.snapshot.flushes, 1)
      assertEquals(cache.dirtyShardCount, 0)
    }
  }

  test("failed attempts retain dirtiness and cumulative failure history after recovery") {
    fixture { root =>
      val blocker = root.resolve("shards")
      Files.writeString(blocker, "preserve")
      val cache = session(root)
      cache.put("aa-one", "one")
      val reporter = CacheCheckpointReporter(cache, _ => (), () => ())
      reporter.flush("first")
      val first = reporter.snapshot
      reporter.flush("second")
      assertEquals(cache.dirtyShardCount, 1)
      assertEquals(Files.readString(blocker), "preserve")
      Files.delete(blocker)
      reporter.flush("retry")
      val recovered = reporter.snapshot
      assertEquals((recovered.flushes, recovered.dirtyShards, recovered.failures), (3, 3, 2))
      assertEquals((first.flushes, first.dirtyShards, first.failures), (1, 1, 1))
      assertEquals(recovered.span("checkpoint").details(2), "status" -> "failed")
      assertEquals(session(root, Vector("aa-one")).get("aa-one"), Some("one"))
    }
  }

  test("removal-only dirty shards checkpoint even without new records") {
    fixture { root =>
      val cache = session(root)
      cache.put("aa-one", "one")
      assert(cache.flush())
      cache.remove("aa-one")
      val reporter = CacheCheckpointReporter(cache, _ => (), () => ())
      reporter.flush("remove")
      assertEquals(reporter.snapshot.flushes, 1)
      assertEquals(cache.dirtyShardCount, 0)
      assertEquals(session(root, Vector("aa-one")).get("aa-one"), None)
    }
  }
