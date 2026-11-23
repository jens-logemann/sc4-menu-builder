package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.cache.{
  EntryRowDisplayBindingFact,
  EntryRowIconRef,
  EntryRowPatchAssignmentFact,
  EntryRowSearchCacheStatus,
  EntryRowSearchCoverage,
  EntryRowSearchFact,
  EntryRowSearchIndex,
  EntryRowSnapshotFact,
  EntryRowSearchStore
}
import ch.jevans.sc4menu.menu.{
  CatalogLotSize,
  DraftAssignmentState,
  EntryBlockedReason,
  EntryDisplayKey,
  MenuEntrySourceOrder,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.io.{BufferedOutputStream, DataOutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class EntryRowSearchStoreSuite extends munit.FunSuite:
  test("persists full row search facts and matches multi-token queries") {
    val root = Files.createTempDirectory("sc4-entry-row-search-index")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))
    val cachePath = root.resolve("row-search-index.bin")
    val store = EntryRowSearchStore(Vector(file), cachePath)
    val fire = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    val park = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 3))

    store
      .saveFull(
        Vector(
          EntryRowSearchFact(fire, "small fire station civic safety"),
          EntryRowSearchFact(park, "city park recreation")
        )
      )
      .fold(fail(_), _ => ())

    val loaded = EntryRowSearchStore(Vector(file), cachePath).loadFull()

    assertEquals(loaded.status, EntryRowSearchCacheStatus.Hit)
    val index = loaded.index.getOrElse(fail("Expected loaded row-search index"))
    assertEquals(index.searchCandidates("fire civic"), Set(fire))
    assertEquals(index.searchCandidates("city station"), Set.empty)
    assertEquals(index.searchCandidates(""), Set(fire, park))
  }

  test("merges duplicate target rows so any menu row can match") {
    val root = Files.createTempDirectory("sc4-entry-row-search-duplicates")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))
    val cachePath = root.resolve("row-search-index.bin")
    val key = EntryDisplayKey(PatchedItemKind.Flora, TgiKey(TgiKey.ExemplarType, 1, 4))

    EntryRowSearchStore(Vector(file), cachePath)
      .saveFull(
        Vector(
          EntryRowSearchFact(key, "broadleaf trees"),
          EntryRowSearchFact(key, "mmp seasonal trees")
        )
      )
      .fold(fail(_), _ => ())

    val index = EntryRowSearchStore(Vector(file), cachePath).loadFull().index.getOrElse(fail("Expected loaded row-search index"))

    assertEquals(index.factsByKey.size, 1)
    assertEquals(index.searchCandidates("seasonal"), Set(key))
    assertEquals(index.searchCandidates("broadleaf"), Set(key))
  }

  test("rejects a full row search index when the file fingerprint changed") {
    val root = Files.createTempDirectory("sc4-entry-row-search-fingerprint")
    val path = root.resolve("resources.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val firstFile = pluginFile(root, path)
    val cachePath = root.resolve("row-search-index.bin")
    val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    EntryRowSearchStore(Vector(firstFile), cachePath)
      .saveFull(Vector(EntryRowSearchFact(key, "cached row")))
      .fold(fail(_), _ => ())

    Files.write(path, Array[Byte](1, 2, 3, 4))
    val changedFile = pluginFile(root, path)
    val loaded = EntryRowSearchStore(Vector(changedFile), cachePath).loadFull()

    assertEquals(loaded.status, EntryRowSearchCacheStatus.Mismatch)
    assertEquals(loaded.index, None)
  }

  test("persists row snapshot facts with icon references but no icon bytes") {
    val root = Files.createTempDirectory("sc4-entry-row-search-snapshot")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))
    val cachePath = root.resolve("row-search-index.bin")
    val target = TgiKey(TgiKey.ExemplarType, 0x1000, 0x2000)
    val key = EntryDisplayKey(PatchedItemKind.Flora, target)
    val iconTgi = TgiKey(0x856ddbac, 0x1000, 0x3000)
    val patchSourceOrder = MenuEntrySourceOrder(1, 2, 3, 4)
    val row =
      EntryRowSnapshotFact(
        key = key,
        parentId = "0xABCDEF01",
        buttonClass = Some(4),
        entryLabel = "Grey Stones",
        description = Some("Plops a grey stone."),
        iconRef = Some(EntryRowIconRef("resources.dat", iconTgi)),
        itemOrder = Some(-61184),
        installed = Some(true),
        menuLabel = "Rocks & paths",
        displayBinding = Some(EntryRowDisplayBindingFact(target, Some(TgiKey(0x2026960b, 0x1000, 0x4000)), None, Some(0x3000))),
        kindLabel = "Flora",
        sourceLabel = "submenu patch",
        sourcePath = Some("resources.dat"),
        exemplarSourcePath = Some("resources.dat"),
        overwritten = false,
        blocked = true,
        blockedReason = Some(EntryBlockedReason.UserHidden),
        sourceLoadOrder = Some(5 -> 6),
        patchSourceOrder = Some(patchSourceOrder),
        nativeTieOrder = Some(7L),
        plopCost = Some(8L),
        worth = Some(9L),
        catalogLotSize = Some(CatalogLotSize(2, 3)),
        patchAssignment = Some(
          EntryRowPatchAssignmentFact(
            parentId = "0xABCDEF01",
            itemKind = PatchedItemKind.Flora,
            buttonClass = Some(4),
            target = PatchTargetReference(target.gid, target.iid),
            patchTgi = TgiKey(TgiKey.ExemplarType, 0x1000, 0x5000),
            patchFile = "resources.dat",
            sourcePropertyId = 0x8a2602ca,
            sourceOrder = patchSourceOrder
          )
        ),
        draftAssignmentState = Some(DraftAssignmentState.Moved),
        draftSourcePlaceholder = true,
        manualDraftOrderHint = Some(-61100),
        manualDraftOrderChanged = true,
        relatedFloraTargets = Vector(TgiKey(TgiKey.ExemplarType, 0x1000, 0x2001)),
        relatedFloraHiddenRows = 2,
        menuEditable = false,
        menuEditBlockReason = Some("Cycle member"),
        searchText = "grey stones rocks paths"
      )

    EntryRowSearchStore(Vector(file), cachePath)
      .saveFull(Vector(EntryRowSearchFact(key, row.searchText)), Vector(row))
      .fold(fail(_), _ => ())

    val index = EntryRowSearchStore(Vector(file), cachePath).loadFull().index.getOrElse(fail("Expected loaded row-search index"))

    assertEquals(index.searchCandidates("grey paths"), Set(key))
    assertEquals(index.snapshotRows, Vector(row))
  }

  test("rejects row snapshots when the managed context fingerprint changed") {
    val root = Files.createTempDirectory("sc4-entry-row-search-context")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))
    val cachePath = root.resolve("row-search-index.bin")
    val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    val row = snapshotRow(key, "Cached Row")

    EntryRowSearchStore(Vector(file), cachePath, contextFingerprint = "managed:a")
      .saveFull(Vector(EntryRowSearchFact(key, "cached row")), Vector(row))
      .fold(fail(_), _ => ())

    val loaded = EntryRowSearchStore(Vector(file), cachePath, contextFingerprint = "managed:b").loadFull()

    assertEquals(loaded.status, EntryRowSearchCacheStatus.Hit)
    assert(loaded.message.exists(_.contains("different placement or managed context")))
    val index = loaded.index.getOrElse(fail("Expected stable facts to survive managed-context changes"))
    assertEquals(index.searchCandidates("cached"), Set(key))
    assertEquals(index.snapshotRows, Vector.empty)
  }

  test("stable facts fallback keeps searchable names but drops exact row snapshots") {
    val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    val index =
      EntryRowSearchIndex(
        fingerprint = "old-installed-data",
        coverage = EntryRowSearchCoverage.Full,
        factsByKey = Map(key -> EntryRowSearchFact(key, "small fire station")),
        snapshotRows = Vector(snapshotRow(key, "Small Fire Station")),
        rowSnapshotFingerprint = "old-managed-context"
      )

    val stable = index.stableFactsOnly

    assertEquals(stable.searchCandidates("fire station"), Set(key))
    assertEquals(stable.snapshotRows, Vector.empty)
  }

  test("preserves row snapshots when saving stable facts for the same managed context") {
    val root = Files.createTempDirectory("sc4-entry-row-search-context-preserve")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))
    val cachePath = root.resolve("row-search-index.bin")
    val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    val row = snapshotRow(key, "Cached Row")
    val store = EntryRowSearchStore(Vector(file), cachePath, contextFingerprint = "managed:a")

    store
      .saveFull(Vector(EntryRowSearchFact(key, "old cached row")), Vector(row))
      .fold(fail(_), _ => ())
    store
      .saveFull(Vector(EntryRowSearchFact(key, "new stable fact")))
      .fold(fail(_), _ => ())

    val index = EntryRowSearchStore(Vector(file), cachePath, contextFingerprint = "managed:a")
      .loadFull()
      .index
      .getOrElse(fail("Expected loaded row-search index"))

    assertEquals(index.searchCandidates("new stable"), Set(key))
    assertEquals(index.searchCandidates("old"), Set.empty)
    assertEquals(index.snapshotRows, Vector(row))
  }

  test("separates stable and row-snapshot fingerprints") {
    val root = Files.createTempDirectory("sc4-entry-row-search-split-fingerprints")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))

    val stable = EntryRowSearchStore.stableFingerprint(Vector(file))
    val legacyUnified = EntryRowSearchStore.fingerprint(Vector(file))
    val snapshotA = EntryRowSearchStore.rowSnapshotFingerprint(Vector(file), "managed:a")
    val snapshotB = EntryRowSearchStore.rowSnapshotFingerprint(Vector(file), "managed:b")

    assertNotEquals(stable, legacyUnified)
    assertNotEquals(stable, snapshotA)
    assertNotEquals(snapshotA, snapshotB)
  }

  test("loads legacy unified v5 stable facts without forcing a rebuild") {
    val root = Files.createTempDirectory("sc4-entry-row-search-legacy-unified")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))
    val cachePath = root.resolve("row-search-index.bin")
    val key = EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2))
    val legacyFingerprint = EntryRowSearchStore.fingerprint(Vector(file))
    val legacySnapshotFingerprint = EntryRowSearchStore.fingerprint(Vector(file), "managed:a")
    writeLegacyUnifiedIndex(
      cachePath,
      legacyFingerprint,
      legacySnapshotFingerprint,
      EntryRowSearchFact(key, "legacy cached row")
    )

    val loaded = EntryRowSearchStore(Vector(file), cachePath, contextFingerprint = "managed:a").loadFull()

    assertEquals(loaded.status, EntryRowSearchCacheStatus.Hit)
    val index = loaded.index.getOrElse(fail("Expected legacy stable facts to load"))
    assertEquals(index.searchCandidates("legacy"), Set(key))
    assertEquals(index.snapshotRows, Vector.empty)
    assertEquals(index.fingerprint, EntryRowSearchStore.stableFingerprint(Vector(file)))
    assertEquals(index.rowSnapshotFingerprint, EntryRowSearchStore.rowSnapshotFingerprint(Vector(file), "managed:a"))
  }

  test("preserves row snapshot order because it is a UI read model") {
    val root = Files.createTempDirectory("sc4-entry-row-search-snapshot-order")
    val file = createPluginFile(root, "resources.dat", Array[Byte](1, 2, 3))
    val cachePath = root.resolve("row-search-index.bin")
    val first = snapshotRow(EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 3)), "Second by TGI")
    val second = snapshotRow(EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 1, 2)), "First by TGI")

    EntryRowSearchStore(Vector(file), cachePath)
      .saveFull(Vector.empty, Vector(first, second))
      .fold(fail(_), _ => ())

    val index = EntryRowSearchStore(Vector(file), cachePath).loadFull().index.getOrElse(fail("Expected loaded row-search index"))

    assertEquals(index.snapshotRows.map(_.entryLabel), Vector("Second by TGI", "First by TGI"))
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

  private def snapshotRow(key: EntryDisplayKey, label: String): EntryRowSnapshotFact =
    EntryRowSnapshotFact(
      key = key,
      parentId = "0x10000000",
      buttonClass = None,
      entryLabel = label,
      description = None,
      iconRef = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "All Entries",
      displayBinding = None,
      kindLabel = key.itemKind.toString,
      sourceLabel = "submenu patch",
      sourcePath = None,
      exemplarSourcePath = None,
      overwritten = false,
      blocked = false,
      blockedReason = None,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = None,
      draftAssignmentState = None,
      draftSourcePlaceholder = false,
      manualDraftOrderHint = None,
      manualDraftOrderChanged = false,
      relatedFloraTargets = Vector.empty,
      relatedFloraHiddenRows = 0,
      menuEditable = true,
      menuEditBlockReason = None,
      searchText = label
    )

  private def writeLegacyUnifiedIndex(
      cachePath: Path,
      fingerprint: String,
      rowSnapshotFingerprint: String,
      fact: EntryRowSearchFact
  ): Unit =
    Option(cachePath.getParent).foreach(Files.createDirectories(_))
    val output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(cachePath)))
    try
      output.writeUTF(EntryRowSearchStore.Magic)
      output.writeInt(EntryRowSearchStore.Version)
      output.writeUTF(fingerprint)
      output.writeUTF(rowSnapshotFingerprint)
      output.writeUTF(EntryRowSearchCoverage.Full.toString)
      output.writeInt(1)
      writeKey(output, fact.key)
      writeString(output, fact.searchText)
      output.writeInt(0)
    finally output.close()

  private def writeKey(output: DataOutputStream, key: EntryDisplayKey): Unit =
    output.writeUTF(key.itemKind.toString)
    writeTgi(output, key.targetTgi)

  private def writeTgi(output: DataOutputStream, tgi: TgiKey): Unit =
    output.writeInt(tgi.tid)
    output.writeInt(tgi.gid)
    output.writeInt(tgi.iid)

  private def writeString(output: DataOutputStream, value: String): Unit =
    val bytes = value.getBytes(StandardCharsets.UTF_8)
    output.writeInt(bytes.length)
    output.write(bytes)
end EntryRowSearchStoreSuite
