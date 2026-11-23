package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{
  EntryDisplayNameFact,
  EntryDisplayNameSearchCacheStatus,
  EntryDisplayNameSearchStore
}
import ch.jevans.sc4menu.menu.{EntryDisplayKey, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}

class EntryDisplayNameSearchStoreSuite extends munit.FunSuite:
  test("persists full display-name facts including known missing names") {
    val root = Files.createTempDirectory("sc4-entry-display-name-index")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))
    val cachePath = root.resolve("display-name-index.bin")
    val store = EntryDisplayNameSearchStore(Vector(file), cachePath)
    val named = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    val missing = EntryDisplayKey(PatchedItemKind.Flora, TgiKey(TgiKey.ExemplarType, 1, 3))

    store.saveFull(Vector(EntryDisplayNameFact(named, Some("Small Fire Station")), EntryDisplayNameFact(missing, None))).fold(fail(_), _ => ())

    val loaded = EntryDisplayNameSearchStore(Vector(file), cachePath).loadFull()

    assertEquals(loaded.status, EntryDisplayNameSearchCacheStatus.Hit)
    val index = loaded.index.getOrElse(fail("Expected loaded display-name index"))
    assertEquals(index.knownNames(Vector(named, missing)), Map(named -> Some("Small Fire Station"), missing -> None))
    assertEquals(index.displayNameSearchCandidates("fire station"), Set(named))
    assertEquals(index.displayNameSearchCandidates("missing"), Set.empty)
  }

  test("rejects a full display-name index when the file fingerprint changed") {
    val root = Files.createTempDirectory("sc4-entry-display-name-index-fingerprint")
    val path = root.resolve("resources.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val firstFile = pluginFile(root, path)
    val cachePath = root.resolve("display-name-index.bin")
    val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    EntryDisplayNameSearchStore(Vector(firstFile), cachePath)
      .saveFull(Vector(EntryDisplayNameFact(key, Some("Cached Name"))))
      .fold(fail(_), _ => ())

    Files.write(path, Array[Byte](1, 2, 3, 4))
    val changedFile = pluginFile(root, path)
    val loaded = EntryDisplayNameSearchStore(Vector(changedFile), cachePath).loadFull()

    assertEquals(loaded.status, EntryDisplayNameSearchCacheStatus.Mismatch)
    assertEquals(loaded.index, None)
  }

  private def createPluginFile(root: Path, relative: String, bytes: Array[Byte]): PluginFile =
    val path = root.resolve(relative)
    Files.write(path, bytes)
    pluginFile(root, path)

  private def pluginFile(root: Path, path: Path): PluginFile =
    PluginFile(
      path,
      root.relativize(path),
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      Files.size(path),
      Files.getLastModifiedTime(path).toMillis
    )
end EntryDisplayNameSearchStoreSuite
