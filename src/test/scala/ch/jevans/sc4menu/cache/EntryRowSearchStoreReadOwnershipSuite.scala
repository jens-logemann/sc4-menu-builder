package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.menu.{EntryDisplayKey, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import java.io.{ByteArrayOutputStream, DataOutputStream}
import java.nio.file.Files
import scala.jdk.CollectionConverters.*

class EntryRowSearchStoreReadOwnershipSuite extends munit.FunSuite:
  private val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
  private val facts = Vector(EntryRowSearchFact(key, "valid replacement"))

  private def header(magic: String, version: Int): Array[Byte] =
    val bytes = ByteArrayOutputStream()
    val out = DataOutputStream(bytes)
    out.writeUTF(magic)
    out.writeInt(version)
    out.close()
    bytes.toByteArray

  for (label, bytes) <- Vector(
    "bad magic" -> header("invalid", EntryRowSearchStore.Version),
    "unsupported version" -> header(EntryRowSearchStore.Magic, -1),
    "truncated payload" -> header(EntryRowSearchStore.Magic, EntryRowSearchStore.Version)
  ) do
    test(s"$label read cannot delete a valid replacement published before corruption handling") {
      withStores { (store, other) =>
        Files.write(store.cachePath, bytes)
        var replacement = Vector.empty[Byte]
        var callbacks = 0
        val loaded = store.loadFull(() => {
          callbacks += 1
          assertEquals(other.saveFull(facts, Vector.empty), Right(()))
          replacement = Files.readAllBytes(store.cachePath).toVector
        })
        assertEquals(callbacks, 1)
        assertEquals(loaded.status, EntryRowSearchCacheStatus.Corrupt)
        assertEquals(loaded.index, None)
        assert(loaded.message.exists(_.nonEmpty))
        assertEquals(Files.readAllBytes(store.cachePath).toVector, replacement)
        assertEquals(other.loadFull().index.get.factsByKey(key).searchText, "valid replacement")
      }
    }

  test("rejected bytes remain diagnosable until ordinary save replaces them or explicit clear removes them") {
    withStores { (store, other) =>
      val bytes = header("invalid", EntryRowSearchStore.Version)
      Files.write(store.cachePath, bytes)
      val rejected = store.loadFull()
      assertEquals(rejected.status, EntryRowSearchCacheStatus.Corrupt)
      assertEquals(store.loadFull(), rejected)
      assertEquals(Files.readAllBytes(store.cachePath).toVector, bytes.toVector)
      assertEquals(other.saveFull(facts), Right(()))
      assertEquals(store.loadFull().status, EntryRowSearchCacheStatus.Hit)
      Files.write(store.cachePath, bytes)
      assertEquals(store.loadFull().status, EntryRowSearchCacheStatus.Corrupt)
      store.clear()
      assertEquals(store.loadFull().status, EntryRowSearchCacheStatus.Missing)
    }
  }

  test("missing and valid reads do not enter corruption handling") {
    withStores { (store, other) =>
      def unexpected(): Unit = fail("Non-corrupt read entered corruption handling")
      assertEquals(store.loadFull(unexpected).status, EntryRowSearchCacheStatus.Missing)
      assertEquals(other.saveFull(facts), Right(()))
      assertEquals(store.loadFull(unexpected).status, EntryRowSearchCacheStatus.Hit)
    }
  }

  private def withStores(body: (EntryRowSearchStore, EntryRowSearchStore) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-row-read-ownership")
    val path = root.resolve("rows.bin")
    try body(EntryRowSearchStore(Vector.empty, path), EntryRowSearchStore(Vector.empty, path))
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
