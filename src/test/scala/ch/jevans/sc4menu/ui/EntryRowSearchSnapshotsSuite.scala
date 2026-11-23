package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{
  EntryDisplayResourceStore,
  EntryRowDisplayBindingFact,
  EntryRowIconRef,
  EntryRowSearchIndex,
  EntryRowSearchCoverage,
  EntryRowSnapshotFact
}
import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdit, ManagedEntryLocationReview, ManagedEntryLocationReviewIndex}
import ch.jevans.sc4menu.menu.{
  DraftAssignmentState,
  DraftMenuAssignment,
  EntryDisplayKey,
  EntryDisplayResourceCache,
  MenuEntryRef,
  PatchedItemKind,
  PatchTargetReference
}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.resource.{
  DisplayResourceBinding,
  DisplayResourceEdit,
  DisplayResourceOwnerKind,
  DisplayResourceTarget,
  DisplayTextField
}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.{
  EntryAliasMenuLocation,
  EntryFilterCounts,
  EntryLocationReviewState,
  EntryMenuRelationship,
  EntryRowSearchSnapshots,
  EntryTableRow,
  EntryTableRowsBuilder
}

import java.nio.file.{Files, Path}
import java.time.Instant

class EntryRowSearchSnapshotsSuite extends munit.FunSuite:
  test("rebuilds all-entry base rows from snapshot facts and existing display-resource icon cache") {
    val root = Files.createTempDirectory("sc4-entry-row-search-snapshot-rows")
    val dat = root.resolve("icons.dat")
    Files.write(dat, Array[Byte](1, 2, 3))
    val file = pluginFile(root, dat)
    val cacheRoot = root.resolve("display-resource-cache")
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x12345678)
    val icon = ImageResourceSnapshot(iconTgi, ResourceKind.PngImage, 3, Some(44), Some(44), Array[Byte](4, 5, 6))
    val displayStore = EntryDisplayResourceStore(Vector(file), cacheRoot)
    displayStore.putImages(dat, Set(iconTgi), Vector(icon))
    assert(displayStore.flush(), "Expected display-resource cache flush to succeed")

    val target = TgiKey(TgiKey.ExemplarType, 0x1000, 0x2000)
    val snapshot =
      EntryRowSnapshotFact(
        key = EntryDisplayKey(PatchedItemKind.Building, target),
        parentId = "all",
        buttonClass = None,
        entryLabel = "Cached Station",
        description = Some("A cached row"),
        iconRef = Some(EntryRowIconRef(file.relativePath.toString, iconTgi)),
        itemOrder = Some(-61184),
        installed = Some(true),
        menuLabel = "All Entries",
        displayBinding = None,
        kindLabel = "Building",
        sourceLabel = "submenu patch",
        sourcePath = Some(file.relativePath.toString),
        exemplarSourcePath = Some(file.relativePath.toString),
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
        searchText = "cached station"
      )
    val index =
      EntryRowSearchIndex(
        fingerprint = "fingerprint",
        coverage = EntryRowSearchCoverage.Full,
        factsByKey = Map.empty,
        snapshotRows = Vector(snapshot),
        rowSnapshotFingerprint = "fingerprint"
      )
    val cache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), cacheRoot)))

    val rows = EntryRowSearchSnapshots.baseRows(index, Vector(file), cache).getOrElse(fail("Expected snapshot rows"))

    assertEquals(rows.menuScopeRows.map(_.displayLabel), Vector("Cached Station"))
    assertEquals(rows.menuScopeRows.head.displayIcon.map(_.entryTgi), Some(iconTgi))
    assertEquals(rows.menuScopeRows.head.displayIcon.map(_.bytes.toVector), Some(Vector[Byte](4, 5, 6)))
    assertEquals(rows.menuScopeRows.head.sourceLabel, "submenu patch")
    assertEquals(rows.menuScopeRows.head.sourceLabelForDisplay, "submenu patch (needs review)")
    assertEquals(rows.relatedFloraHiddenRows, 0)
  }

  test("rebuilds cached snapshot icons from display bindings when older rows have no icon ref") {
    val root = Files.createTempDirectory("sc4-entry-row-search-snapshot-binding-icons")
    val dat = root.resolve("icons.dat")
    Files.write(dat, Array[Byte](1, 2, 3))
    val file = pluginFile(root, dat)
    val cacheRoot = root.resolve("display-resource-cache")
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x12345678)
    val icon = ImageResourceSnapshot(iconTgi, ResourceKind.PngImage, 3, Some(44), Some(44), Array[Byte](4, 5, 6))
    val displayStore = EntryDisplayResourceStore(Vector(file), cacheRoot)
    displayStore.putImages(dat, Set(iconTgi), Vector(icon))
    assert(displayStore.flush(), "Expected display-resource cache flush to succeed")

    val target = TgiKey(TgiKey.ExemplarType, 0x1000, 0x2000)
    val snapshot =
      EntryRowSnapshotFact(
        key = EntryDisplayKey(PatchedItemKind.Building, target),
        parentId = "all",
        buttonClass = None,
        entryLabel = "Cached Station",
        description = Some("A cached row"),
        iconRef = None,
        itemOrder = Some(-61184),
        installed = Some(true),
        menuLabel = "All Entries",
        displayBinding = Some(EntryRowDisplayBindingFact(target, None, None, Some(0x12345678))),
        kindLabel = "Building",
        sourceLabel = "submenu patch",
        sourcePath = Some(file.relativePath.toString),
        exemplarSourcePath = Some(file.relativePath.toString),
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
        searchText = "cached station"
      )
    val index =
      EntryRowSearchIndex(
        fingerprint = "fingerprint",
        coverage = EntryRowSearchCoverage.Full,
        factsByKey = Map.empty,
        snapshotRows = Vector(snapshot),
        rowSnapshotFingerprint = "fingerprint"
      )
    val cache = EntryDisplayResourceCache(Some(EntryDisplayResourceStore(Vector(file), cacheRoot)))

    val rows = EntryRowSearchSnapshots.baseRows(index, Vector(file), cache).getOrElse(fail("Expected snapshot rows"))

    assertEquals(rows.menuScopeRows.head.displayIcon.map(_.entryTgi), Some(iconTgi))
    assertEquals(rows.menuScopeRows.head.displayIcon.map(_.bytes.toVector), Some(Vector[Byte](4, 5, 6)))
  }

  test("snapshot facts keep cache-addressable icon refs from display bindings when icons were not loaded") {
    val target = TgiKey(TgiKey.ExemplarType, 0x1000, 0x2000)
    val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x12345678)
    val row =
      EntryTableRow(
        entryLabel = "Name-only Row",
        description = Some("Names were resolved without loading icon bytes"),
        icon = None,
        itemOrder = Some(-61184),
        installed = Some(true),
        menuLabel = "All Entries",
        parentId = "all",
        targetTgi = target,
        displayBinding = Some(DisplayResourceBinding(target, iconInstanceId = Some(0x12345678))),
        itemKind = PatchedItemKind.Building,
        kindLabel = "Building",
        sourceLabel = "submenu patch",
        sourcePath = Some(Path.of("icons.dat")),
        exemplarSourcePath = Some(Path.of("icons.dat")),
        overwritten = false,
        blocked = false,
        sourceLoadOrder = None,
        patchSourceOrder = None,
        nativeTieOrder = None,
        plopCost = None,
        worth = None,
        catalogLotSize = None,
        patchAssignment = None,
        vanillaEntry = None
      )

    val (_, snapshotRows) = EntryRowSearchSnapshots.factsFor(resultFor(row))

    assertEquals(snapshotRows.head.iconRef, Some(EntryRowIconRef("icons.dat", iconTgi)))
  }

  test("reprojects row-search snapshot rows with fresh location review markers") {
    val target = TgiKey(TgiKey.ExemplarType, 0x1000, 0x2000)
    val parentId = "0xBBBB0001"
    val snapshot =
      EntryRowSnapshotFact(
        key = EntryDisplayKey(PatchedItemKind.Building, target),
        parentId = parentId,
        buttonClass = None,
        entryLabel = "Cached Station",
        description = Some("A cached row"),
        iconRef = None,
        itemOrder = Some(-61184),
        installed = Some(true),
        menuLabel = "All Entries",
        displayBinding = None,
        kindLabel = "Building",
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
        searchText = "cached station"
      )
    val index =
      EntryRowSearchIndex(
        fingerprint = "fingerprint",
        coverage = EntryRowSearchCoverage.Full,
        factsByKey = Map.empty,
        snapshotRows = Vector(snapshot),
        rowSnapshotFingerprint = "fingerprint"
      )
    val baseRows =
      EntryRowSearchSnapshots
        .baseRows(index, Vector.empty, EntryDisplayResourceCache(None))
        .getOrElse(fail("Expected snapshot rows"))
    val entryRef =
      MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(target.gid, target.iid))
    val reviewed =
      ManagedEntryLocationReview(
        parentId,
        entryRef,
        Instant.parse("2026-06-27T08:00:00Z"),
        "session-test"
      )

    val before =
      EntryTableRowsBuilder.projectRows(
        baseRows,
        projectionInput(
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex.Empty
        )
      )
    val after =
      EntryTableRowsBuilder.projectRows(
        baseRows,
        projectionInput(
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex(Vector(reviewed))
        )
      )

    assertEquals(before.displayedRows.map(_.targetTgi), Vector(target))
    assertEquals(before.displayedRows.head.sourceLabelForDisplay, "submenu patch (needs review)")
    assertEquals(after.displayedRows, Vector.empty)
    assertEquals(after.menuScopeRows.head.locationReviewState, EntryLocationReviewState.Reviewed)
    assertEquals(after.menuScopeRows.head.sourceLabelForDisplay, "submenu patch (reviewed)")
  }

  test("row-search snapshots preserve draft target auto-review semantics") {
    val target = TgiKey(TgiKey.ExemplarType, 0x1000, 0x3000)
    val row = draftRow(target, DraftAssignmentState.Moved, draftSourcePlaceholder = false)
    val (_, snapshotRows) = EntryRowSearchSnapshots.factsFor(resultFor(row))
    val baseRows = snapshotBaseRows(snapshotRows)

    val projected =
      EntryTableRowsBuilder.projectRows(
        baseRows,
        projectionInput(
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex.Empty
        )
      )

    assertEquals(projected.displayedRows, Vector.empty)
    assertEquals(projected.menuScopeRows.head.autoReviewedDraftPlacement, true)
    assertEquals(projected.menuScopeRows.head.locationReviewState, EntryLocationReviewState.Reviewed)
  }

  test("row-search snapshots preserve draft source placeholder review exclusion") {
    val target = TgiKey(TgiKey.ExemplarType, 0x1000, 0x4000)
    val row = draftRow(target, DraftAssignmentState.Moved, draftSourcePlaceholder = true)
    val (_, snapshotRows) = EntryRowSearchSnapshots.factsFor(resultFor(row))
    val baseRows = snapshotBaseRows(snapshotRows)

    val projected =
      EntryTableRowsBuilder.projectRows(
        baseRows,
        projectionInput(
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex.Empty
        )
      )

    assertEquals(projected.displayedRows, Vector.empty)
    assertEquals(projected.menuScopeRows.head.isMovedOutPlaceholder, true)
    assertEquals(projected.menuScopeRows.head.locationReviewRelevant, false)
  }

  test("stable search text excludes managed-context projection fields") {
    val target = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0xABCDEF01)
    val row =
      EntryTableRow(
        entryLabel = "Original Station",
        description = Some("Stable description"),
        icon = None,
        itemOrder = Some(-61184),
        installed = Some(true),
        menuLabel = "Original Menu",
        parentId = "0xAAAA0001",
        targetTgi = target,
        displayBinding = Some(DisplayResourceBinding(target)),
        itemKind = PatchedItemKind.Building,
        kindLabel = "Building",
        sourceLabel = "submenu patch",
        sourcePath = Some(Path.of("stable/source.dat")),
        exemplarSourcePath = Some(Path.of("stable/exemplar.dat")),
        overwritten = false,
        blocked = false,
        sourceLoadOrder = None,
        patchSourceOrder = None,
        nativeTieOrder = None,
        plopCost = None,
        worth = None,
        catalogLotSize = None,
        patchAssignment = None,
        vanillaEntry = None,
        draftAssignment = Some(
          DraftMenuAssignment(
            parentId = "0xBBBB0002",
            entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(target.gid, target.iid)),
            state = DraftAssignmentState.Moved,
            sourcePatchFile = Some(Path.of("managed/draft.dat"))
          )
        ),
        displayResourceEdit = Some(
          ManagedDisplayResourceEdit(
            changeId = "edit-1",
            target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Edited Label")),
            binding = DisplayResourceBinding(target),
            edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Managed Name"))
          )
        ),
        locationReviewState = EntryLocationReviewState.Reviewed,
        menuRelationship = EntryMenuRelationship(
          menuPaths = Vector("Original Menu", "Managed Extra Menu"),
          aliases = Vector(EntryAliasMenuLocation("Generated Alias", "Alias Menu"))
        )
      )

    val stable = EntryRowSearchSnapshots.stableSearchText(row)

    assert(stable.contains("original station"))
    assert(stable.contains("stable description"))
    assert(stable.contains("building"))
    assert(stable.contains("submenu patch"))
    assert(stable.contains("stable/source.dat"))
    assert(stable.contains("stable/exemplar.dat"))
    assert(stable.contains(target.display.toLowerCase(java.util.Locale.ROOT)))
    assert(!stable.contains("0xaaaa0001"))
    assert(!stable.contains("edited managed name"))
    assert(!stable.contains("draft"))
    assert(!stable.contains("reviewed"))
    assert(!stable.contains("managed extra menu"))
    assert(!stable.contains("generated alias"))
    assert(!stable.contains("alias menu"))
  }

  private def pluginFile(root: Path, path: Path): PluginFile =
    PluginFile(
      path,
      root.relativize(path),
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      Files.size(path),
      Files.getLastModifiedTime(path).toMillis
    )

  private def draftRow(
      target: TgiKey,
      state: DraftAssignmentState,
      draftSourcePlaceholder: Boolean
  ): EntryTableRow =
    EntryTableRow(
      entryLabel = "Draft Station",
      description = Some("A draft row"),
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Draft Menu",
      parentId = "0xBBBB0001",
      targetTgi = target,
      displayBinding = Some(DisplayResourceBinding(target)),
      itemKind = PatchedItemKind.Building,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      sourcePath = None,
      exemplarSourcePath = None,
      overwritten = false,
      blocked = false,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = None,
      vanillaEntry = None,
      draftAssignment = Some(
        DraftMenuAssignment(
          parentId = "0xBBBB0001",
          entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(target.gid, target.iid)),
          state = state,
          sourcePatchFile = Some(Path.of("managed/draft.dat"))
        )
      ),
      draftSourcePlaceholder = draftSourcePlaceholder
    )

  private def resultFor(row: EntryTableRow): EntryTableRowsBuilder.Result =
    val baseRows = EntryTableRowsBuilder.BaseRows(Vector(row), relatedFloraHiddenRows = 0, scopeLabel = "All Entries")
    EntryTableRowsBuilder.Result(
      menuScopeRows = Vector(row),
      displayedRows = Vector(row),
      filterCounts = EntryFilterCounts.Empty,
      activeFilterCount = 0,
      scopeLabel = "All Entries",
      queryMatchedCount = 1,
      availableCount = 1,
      baseRows = baseRows
    )

  private def snapshotBaseRows(snapshotRows: Vector[ch.jevans.sc4menu.cache.EntryRowSnapshotFact]): EntryTableRowsBuilder.BaseRows =
    val index =
      EntryRowSearchIndex(
        fingerprint = "fingerprint",
        coverage = EntryRowSearchCoverage.Full,
        factsByKey = Map.empty,
        snapshotRows = snapshotRows,
        rowSnapshotFingerprint = "fingerprint"
      )
    EntryRowSearchSnapshots
      .baseRows(index, Vector.empty, EntryDisplayResourceCache(None))
      .getOrElse(fail("Expected snapshot rows"))

  private def projectionInput(
      showNeedsLocationReviewOnly: Boolean,
      locationReviewIndex: ManagedEntryLocationReviewIndex
  ): EntryTableRowsBuilder.Input =
    EntryTableRowsBuilder.Input(
      value = null,
      scope = None,
      draft = ch.jevans.sc4menu.menu.MenuEditDraft(ch.jevans.sc4menu.menu.MenuAssignmentIndex(Vector.empty, Vector.empty)),
      targetAnalysis = None,
      resourceEdits = Vector.empty,
      draftDisplayRows = Map.empty,
      searchText = "",
      filterEntriesBySelectedNode = false,
      showRelatedFloraEntries = false,
      showOverriddenEntries = false,
      showBlockedEntries = false,
      showNotInstalledEntries = false,
      showManagedOnly = false,
      showNeedsLocationReviewOnly = showNeedsLocationReviewOnly,
      locationReviewIndex = locationReviewIndex,
      parentLabel = identity,
      cachedDisplayNames = _ => Map.empty
    )
end EntryRowSearchSnapshotsSuite
