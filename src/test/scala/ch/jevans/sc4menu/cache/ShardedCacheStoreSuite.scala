package ch.jevans.sc4menu.cache

import java.io.{DataInputStream, DataOutputStream}
import java.nio.file.Files
import java.util.concurrent.CancellationException

class ShardedCacheStoreSuite extends munit.FunSuite:
  test("flush clears successfully written dirty shards so checkpoint writes are incremental") {
    val root = Files.createTempDirectory("sc4-menu-sharded-cache")
    try
      val session =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector.empty,
          codec = StringCodec
        )

      session.put("aa-one", "first")
      assertEquals(session.dirtyShardCount, 1)
      assert(session.flush())
      assertEquals(session.dirtyShardCount, 0)

      session.put("bb-two", "second")
      assertEquals(session.dirtyShardCount, 1)
      assert(session.flush())
      assertEquals(session.dirtyShardCount, 0)

      val reopened =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector("aa-one", "bb-two"),
          codec = StringCodec
        )
      assertEquals(reopened.get("aa-one"), Some("first"))
      assertEquals(reopened.get("bb-two"), Some("second"))
    finally ShardedCacheStore.deleteTree(root)
  }

  test("lazy mode loads only the shard touched by the caller") {
    val root = Files.createTempDirectory("sc4-menu-sharded-cache")
    try
      val writer =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector.empty,
          codec = StringCodec
        )
      writer.put("aa-one", "first")
      writer.put("bb-two", "second")
      assert(writer.flush())

      val lazySession =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector("aa-one", "bb-two"),
          codec = StringCodec,
          loadMode = ShardedCacheLoadMode.Lazy
        )

      assertEquals(lazySession.loadedShardCount, 0)
      assertEquals(lazySession.get("aa-one"), Some("first"))
      assertEquals(lazySession.loadedShardCount, 1)
      assertEquals(lazySession.recordCount, 1)
      assertEquals(lazySession.get("bb-two"), Some("second"))
      assertEquals(lazySession.loadedShardCount, 2)
    finally ShardedCacheStore.deleteTree(root)
  }

  test("lazy mode can use a wider shard prefix for heavy sparse records") {
    val root = Files.createTempDirectory("sc4-menu-sharded-cache")
    try
      val writer =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector.empty,
          codec = StringCodec,
          shardPrefixLength = 3
        )
      writer.put("aaa-one", "first")
      writer.put("aab-two", "second")
      assert(writer.flush())

      val lazySession =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector("aaa-one", "aab-two"),
          codec = StringCodec,
          loadMode = ShardedCacheLoadMode.Lazy,
          shardPrefixLength = 3
        )

      assertEquals(lazySession.loadedShardCount, 0)
      assertEquals(lazySession.get("aaa-one"), Some("first"))
      assertEquals(lazySession.loadedShardCount, 1)
      assertEquals(lazySession.recordCount, 1)
      assertEquals(lazySession.get("aab-two"), Some("second"))
      assertEquals(lazySession.loadedShardCount, 2)
    finally ShardedCacheStore.deleteTree(root)
  }

  test("lazy mode preserves existing records when updating a shard") {
    val root = Files.createTempDirectory("sc4-menu-sharded-cache")
    try
      val writer =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector.empty,
          codec = StringCodec
        )
      writer.put("aa-one", "first")
      assert(writer.flush())

      val lazySession =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector("aa-one", "aa-two"),
          codec = StringCodec,
          loadMode = ShardedCacheLoadMode.Lazy
        )
      lazySession.put("aa-two", "second")
      assert(lazySession.flush())

      val reopened =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector("aa-one", "aa-two"),
          codec = StringCodec
        )
      assertEquals(reopened.get("aa-one"), Some("first"))
      assertEquals(reopened.get("aa-two"), Some("second"))
    finally ShardedCacheStore.deleteTree(root)
  }

  test("version changes discard incompatible shards") {
    val root = Files.createTempDirectory("sc4-menu-sharded-cache")
    try
      val writer =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector.empty,
          codec = StringCodec
        )
      writer.put("aa-one", "first")
      assert(writer.flush())
      val shardPath = ShardedCacheStore.shardPath(root, "aa")
      assert(Files.exists(shardPath))

      val bumped =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 2,
          keys = Vector("aa-one"),
          codec = StringCodec
        )

      assertEquals(bumped.get("aa-one"), None)
      assert(!Files.exists(shardPath))
    finally ShardedCacheStore.deleteTree(root)
  }

  test("eager mode checks cancellation while loading shard files") {
    val root = Files.createTempDirectory("sc4-menu-sharded-cache")
    try
      val writer =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector.empty,
          codec = StringCodec
        )
      writer.put("aa-one", "first")
      writer.put("bb-two", "second")
      assert(writer.flush())

      var checks = 0
      intercept[CancellationException] {
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector("aa-one", "bb-two"),
          codec = StringCodec,
          cancelIfRequested = () =>
            checks += 1
            if checks > 1 then throw CancellationException("cancelled")
        )
      }
      assertEquals(checks, 2)
    finally ShardedCacheStore.deleteTree(root)
  }

  test("clearing a root fences stale sessions from reading or repopulating rebuilt shards") {
    val root = Files.createTempDirectory("sc4-menu-sharded-cache")
    try
      val initial =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector.empty,
          codec = StringCodec
        )
      initial.put("aa-one", "initial")
      assert(initial.flush())

      val stale =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector("aa-one"),
          codec = StringCodec,
          loadMode = ShardedCacheLoadMode.Lazy
        )
      assertEquals(stale.get("aa-one"), Some("initial"))
      stale.put("aa-one", "stale")

      ShardedCacheStore.deleteTree(root)
      assertEquals(stale.get("aa-one"), None)
      assertEquals(stale.dirtyShardCount, 0)

      val rebuilt =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector.empty,
          codec = StringCodec
        )
      rebuilt.put("aa-one", "rebuilt")
      assert(rebuilt.flush())
      assert(!stale.flush())

      val reopened =
        ShardedCacheStore.open(
          root = root,
          layerMagic = "TESTPACK",
          version = 1,
          keys = Vector("aa-one"),
          codec = StringCodec
        )
      assertEquals(reopened.get("aa-one"), Some("rebuilt"))
    finally ShardedCacheStore.deleteTree(root)
  }

  test("checkpoint batches group by shard while preserving original order inside each batch") {
    val batches =
      CacheCheckpointBatches.byShard(
        Vector(3 -> "bb-three", 1 -> "aa-one", 2 -> "bb-two", 0 -> "aa-zero"),
        key = _._2,
        order = _._1,
        shardGroupCount = 1
      )

    assertEquals(batches, Vector(Vector(0 -> "aa-zero", 1 -> "aa-one"), Vector(2 -> "bb-two", 3 -> "bb-three")))
  }

  test("failed empty-shard deletion stays dirty and retries without losing peer records") {
    val root = Files.createTempDirectory("sc4-empty-shard-retry")
    try
      val session = ShardedCacheStore.open(root, "TESTPACK", 1, Vector.empty, StringCodec)
      session.put("aa-remove", "old record")
      session.put("bb-keep", "peer record")
      assert(session.flush())
      session.remove("aa-remove")
      val shard = ShardedCacheStore.shardPath(root, "aa")
      val preserved = root.resolve("preserved.bin")
      Files.move(shard, preserved)
      Files.createDirectory(shard)
      val blocker = shard.resolve("blocker")
      Files.writeString(blocker, "preserve this")
      assert(!session.flush(), "Failed shard deletion must not certify persistence")
      assertEquals(session.dirtyShardCount, 1)
      assertEquals(Files.readString(blocker), "preserve this")
      Files.delete(blocker)
      Files.delete(shard)
      Files.move(preserved, shard)
      assert(session.flush())
      assertEquals(session.dirtyShardCount, 0)
      assert(!Files.exists(shard))
      val reopened = ShardedCacheStore.open(root, "TESTPACK", 1, Vector("aa-remove", "bb-keep"), StringCodec)
      assertEquals(reopened.get("aa-remove"), None)
      assertEquals(reopened.get("bb-keep"), Some("peer record"))
    finally ShardedCacheStore.deleteTree(root)
  }

  private object StringCodec extends ShardedCacheCodec[String]:
    override def read(input: DataInputStream): String =
      input.readUTF()

    override def write(output: DataOutputStream, record: String): Unit =
      output.writeUTF(record)
end ShardedCacheStoreSuite
