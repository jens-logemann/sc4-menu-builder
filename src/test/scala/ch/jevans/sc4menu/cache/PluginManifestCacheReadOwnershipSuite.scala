package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import java.io.{ByteArrayOutputStream, DataOutputStream}
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class PluginManifestCacheReadOwnershipSuite extends munit.FunSuite:
  for kind <- Vector("magic", "version", "truncated", "digest") do
    test(s"old corrupt $kind reader preserves a newer valid profile") {
      withCaches { f =>
        Files.createDirectories(f.cache)
        Files.write(f.path, f.rejected(kind))
        var replacement = Vector.empty[Byte]
        var callbacks = 0
        var saveResult: Either[String, Unit] = Left("not called")
        val loaded = f.store.load(f.plugins, true, () => {
          callbacks += 1
          saveResult = f.other.save(f.plugins, true, f.files)
          replacement = Files.readAllBytes(f.path).toVector
        })
        assertEquals(saveResult, Right(()))
        assertEquals(callbacks, 1)
        assertEquals(loaded.status, PluginManifestCacheStatus.Corrupt)
        assertEquals(loaded.result, None)
        assert(loaded.message.exists(_.nonEmpty))
        assert(Files.exists(f.path), "Old corruption report deleted the valid replacement")
        assertEquals(Files.readAllBytes(f.path).toVector, replacement)
        assertEquals(f.other.load(f.plugins, true).result.map(_.files), Some(f.files))
      }
    }

  test("repeated corruption is observational; save heals and explicit clear removes") {
    withCaches { f =>
      Files.createDirectories(f.cache)
      val bytes = f.rejected("magic")
      Files.write(f.path, bytes)
      val rejected = f.store.load(f.plugins, true)
      assertEquals(rejected.status, PluginManifestCacheStatus.Corrupt)
      assertEquals(f.store.load(f.plugins, true), rejected)
      assertEquals(Files.readAllBytes(f.path).toVector, bytes.toVector)
      assertEquals(f.other.save(f.plugins, true, f.files), Right(()))
      assertEquals(f.store.load(f.plugins, true).status, PluginManifestCacheStatus.Hit)
      Files.write(f.path, bytes)
      assertEquals(f.store.load(f.plugins, true).status, PluginManifestCacheStatus.Corrupt)
      f.store.clear()
      assertEquals(f.store.load(f.plugins, true).status, PluginManifestCacheStatus.Missing)
    }
  }

  test("missing valid and mismatched profiles bypass corruption reporting") {
    withCaches { f =>
      var callbacks = 0
      def count(): Unit = callbacks += 1
      assertEquals(f.store.load(f.plugins, true, () => count()).status, PluginManifestCacheStatus.Missing)
      assertEquals(f.other.save(f.plugins, true, f.files), Right(()))
      assertEquals(f.store.load(f.plugins, true, () => count()).status, PluginManifestCacheStatus.Hit)
      Files.copy(f.path, f.store.pathFor(f.plugins, false))
      assertEquals(f.store.load(f.plugins, false, () => count()).status, PluginManifestCacheStatus.Mismatch)
      assertEquals(callbacks, 0)
      assertEquals(f.store.load(f.plugins, true).result.map(_.files), Some(f.files))
    }
  }

  private class Fixture:
    val root = Files.createTempDirectory("sc4-manifest-read-ownership")
    val plugins = root.resolve("plugins")
    val cache = root.resolve("cache")
    val store = PluginManifestCache(cache)
    val other = PluginManifestCache(cache)
    val path = store.pathFor(plugins, true)
    val files = Vector(PluginFile(plugins.resolve("out.dat"), Path.of("out.dat"), PluginFileKind.Dat, PluginFileState.Enabled, 2, 1))
    def rejected(kind: String): Array[Byte] =
      val bytes = ByteArrayOutputStream()
      val out = DataOutputStream(bytes)
      out.writeUTF(if kind == "magic" then "invalid" else PluginManifestCache.Magic)
      out.writeInt(if kind == "version" then -1 else PluginManifestCache.Version)
      if kind == "digest" then
        out.writeUTF(PluginManifestCache.rootKey(plugins))
        out.writeBoolean(true)
        out.writeUTF("invalid file digest")
        out.writeUTF("invalid directory digest")
        out.writeInt(0)
        out.writeInt(0)
      out.close()
      bytes.toByteArray

  private def withCaches(body: Fixture => Unit): Unit =
    val f = Fixture()
    try body(f)
    finally
      val stream = Files.walk(f.root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
