package ch.jevans.sc4menu.cache

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class CacheWriteFenceSuite extends munit.FunSuite:
  test("invalidation prevents an older cache write from replacing current bytes") {
    val root = Files.createTempDirectory("sc4-menu-cache-write-fence")
    val destination = root.resolve("cache.bin")
    val temp = root.resolve("cache.bin.tmp")
    try
      Files.write(destination, "current".getBytes(StandardCharsets.UTF_8))
      Files.write(temp, "stale".getBytes(StandardCharsets.UTF_8))
      val staleToken = CacheWriteFence.capture(destination)

      CacheWriteFence.invalidate(destination)

      assert(!CacheWriteFence.replaceIfCurrent(staleToken, temp, destination))
      assertEquals(Files.readString(destination), "current")
      assert(Files.exists(temp))
    finally ShardedCacheStore.deleteTree(root)
  }

  test("current cache writes still replace their destination atomically") {
    val root = Files.createTempDirectory("sc4-menu-cache-write-fence")
    val destination = root.resolve("cache.bin")
    val temp = root.resolve("cache.bin.tmp")
    try
      Files.write(destination, "old".getBytes(StandardCharsets.UTF_8))
      Files.write(temp, "new".getBytes(StandardCharsets.UTF_8))
      val token = CacheWriteFence.capture(destination)

      assert(CacheWriteFence.replaceIfCurrent(token, temp, destination))
      assertEquals(Files.readString(destination), "new")
      assert(!Files.exists(temp))
    finally ShardedCacheStore.deleteTree(root)
  }
end CacheWriteFenceSuite
