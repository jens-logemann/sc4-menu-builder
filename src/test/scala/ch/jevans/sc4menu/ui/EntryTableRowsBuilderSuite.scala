package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, ImageResourceSnapshot, TgiIndex}
import ch.jevans.sc4menu.managed.{ManagedEntryLocationReview, ManagedEntryLocationReviewIndex, ManagedOutputPath}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonResourceResolution,
  CoreMenuIconResolution,
  EntryDisplay,
  EntryDisplayKey,
  EntryDisplayResolution,
  EntryBlockedReason,
  DraftAssignmentState,
  DraftMenuAssignment,
  FloraCycle,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuExportGeneratedTargetKey,
  MenuExportTargetKey,
  MenuTopology,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchTargetReference,
  PatchTargetResolution,
  PatchedItemKind,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, PluginScanResult}
import ch.jevans.sc4menu.ui.{
  EntryLocationReviewState,
  EntryMenuLocation,
  EntryMenuRelationship,
  EntryMenuRelationshipIndex,
  EntryTableRow,
  EntryTableRowsBuilder,
  EntryDetailsText,
  ManagedOutputUiState,
  MenuEntryUiKeys,
  PatchSourceContentFilter,
  PluginFileAvailability,
  TargetAnalysisResult
}
import ch.jevans.sc4menu.resource.DisplayResourceBinding
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.Path
import java.time.Instant
import java.util.concurrent.CancellationException
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.Duration

class EntryTableRowsBuilderSuite extends munit.FunSuite:
  test("incomplete analysis does not mark unresolved patch rows as not installed") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(analysis(assignment.parentId, complete = false)),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.displayedRows.size, 1)
    assertEquals(result.displayedRows.head.installed, None)
  }

  test("complete analysis hides blocked explicit patch rows unless blocked rows are requested") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val key = EntryDisplayKey(assignment.itemKind, assignment.targetTgi)
    val blockedDisplay =
      display(assignment.itemKind, assignment.targetTgi, "Tennis Court")
        .copy(blocked = true, blockedReason = Some(EntryBlockedReason.UserHidden))

    def build(showBlocked: Boolean): EntryTableRowsBuilder.Result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(
            analysis(
              assignment.parentId,
              complete = true,
              displays = EntryDisplayResolution(Map(key -> blockedDisplay), Vector.empty)
            )
          ),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = showBlocked,
          parentLabel = id => s"Menu $id"
        )
      )

    val hidden = build(showBlocked = false)
    assertEquals(hidden.queryMatchedCount, 1)
    assertEquals(hidden.filterCounts.blocked, 1)
    assertEquals(hidden.displayedRows, Vector.empty)

    val shown = build(showBlocked = true)
    assertEquals(shown.displayedRows.size, 1)
    assert(shown.displayedRows.head.blocked)
    assertEquals(shown.displayedRows.head.blockedReason, Some(EntryBlockedReason.UserHidden))
    assertEquals(shown.displayedRows.head.entryLabel, "Tennis Court")
  }

  test("complete analysis treats deleted target source files as not installed") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val key = EntryDisplayKey(assignment.itemKind, assignment.targetTgi)
    val deletedSource = Path.of("deleted-target.dat")
    val availableSource = Path.of("other-target.dat")
    val resolvedDisplay =
      display(assignment.itemKind, assignment.targetTgi, "Deleted Target")
        .copy(sourcePath = Some(deletedSource))

    def build(showNotInstalled: Boolean): EntryTableRowsBuilder.Result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(
            analysis(
              assignment.parentId,
              complete = true,
              displays = EntryDisplayResolution(Map(key -> resolvedDisplay), Vector.empty)
            )
          ),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          showNotInstalledEntries = showNotInstalled,
          sourceAvailability = PluginFileAvailability.fromScan(
            PluginScanResult(Vector(pluginFile(assignment.patchFile), pluginFile(availableSource)), Vector.empty)
          ),
          parentLabel = id => s"Menu $id"
        )
      )

    val hidden = build(showNotInstalled = false)
    assertEquals(hidden.queryMatchedCount, 1)
    assertEquals(hidden.filterCounts.notInstalled, 1)
    assertEquals(hidden.displayedRows, Vector.empty)

    val shown = build(showNotInstalled = true)
    assertEquals(shown.displayedRows.size, 1)
    assertEquals(shown.displayedRows.head.installed, Some(false))
    assertEquals(shown.displayedRows.head.exemplarSourcePath, Some(deletedSource))
  }

  test("complete analysis keeps rows installed when the validated scan still contains their target source file") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val key = EntryDisplayKey(assignment.itemKind, assignment.targetTgi)
    val source = Path.of("kept-target.dat")
    val resolvedDisplay =
      display(assignment.itemKind, assignment.targetTgi, "Kept Target")
        .copy(sourcePath = Some(source))

    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(
            analysis(
              assignment.parentId,
              complete = true,
              displays = EntryDisplayResolution(Map(key -> resolvedDisplay), Vector.empty)
            )
          ),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          sourceAvailability = PluginFileAvailability.fromScan(
            PluginScanResult(Vector(pluginFile(assignment.patchFile), pluginFile(source)), Vector.empty)
          ),
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.displayedRows.size, 1)
    assertEquals(result.displayedRows.head.installed, Some(true))
  }

  test("complete analysis treats deleted submenu patch files as not installed") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val key = EntryDisplayKey(assignment.itemKind, assignment.targetTgi)
    val source = Path.of("kept-target.dat")
    val resolvedDisplay =
      display(assignment.itemKind, assignment.targetTgi, "Kept Target")
        .copy(sourcePath = Some(source))

    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(
            analysis(
              assignment.parentId,
              complete = true,
              displays = EntryDisplayResolution(Map(key -> resolvedDisplay), Vector.empty)
            )
          ),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          sourceAvailability = PluginFileAvailability.fromScan(
            PluginScanResult(Vector(pluginFile(source)), Vector.empty)
          ),
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.queryMatchedCount, 1)
    assertEquals(result.filterCounts.notInstalled, 1)
    assertEquals(result.displayedRows, Vector.empty)
  }

  test("selected-menu rows use cached display-name facts when analysis has installed metadata without a name") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val key = EntryDisplayKey(assignment.itemKind, assignment.targetTgi)
    val installedWithoutName =
      display(assignment.itemKind, assignment.targetTgi, "Ignored")
        .copy(name = None, icon = None)

    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(
            analysis(
              assignment.parentId,
              complete = true,
              displays = EntryDisplayResolution(Map(key -> installedWithoutName), Vector.empty)
            )
          ),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          parentLabel = id => s"Menu $id",
          cachedDisplayNames = keys =>
            keys.iterator.map(displayKey => displayKey -> Option.empty[String]).toMap.updated(key, Some("Cached Fire Station"))
        )
      )

    assertEquals(result.displayedRows.size, 1)
    assertEquals(result.displayedRows.head.displayLabel, "Cached Fire Station")
  }

  test("resolved display names win over cached display-name facts") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val key = EntryDisplayKey(assignment.itemKind, assignment.targetTgi)

    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(
            analysis(
              assignment.parentId,
              complete = true,
              displays = EntryDisplayResolution(
                Map(key -> display(assignment.itemKind, assignment.targetTgi, "Resolved Fire Station")),
                Vector.empty
              )
            )
          ),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          parentLabel = id => s"Menu $id",
          cachedDisplayNames = _ => Map(key -> Some("Stale Cached Name"))
        )
      )

    assertEquals(result.displayedRows.map(_.displayLabel), Vector("Resolved Fire Station"))
  }

  test("marks generated-output patch rows outside the managed plan as stale output") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val pluginsFolder = Path.of("/plugins")
    val outputFile = pluginsFolder.resolve(assignment.patchFile)
    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(analysis(assignment.parentId, complete = false)),
          resourceEdits = Vector.empty,
          managedOutputState = ManagedOutputUiState(
            Some(ManagedOutputPath.matcher(Vector(outputFile), pluginsFolder)),
            managedEntryKeys = Set.empty
          ),
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          locationReviewIndex = reviewIndex(rowFor(assignment)),
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.displayedRows.size, 1)
    assert(result.displayedRows.head.staleManagedOutput)
    assertEquals(result.displayedRows.head.sourceLabelForDisplay, "submenu patch (stale output, reviewed)")
  }

  test("does not materialize managed output keys for non-output patch rows") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val pluginsFolder = Path.of("/plugins")
    val unrelatedOutputFile = pluginsFolder.resolve("899-submenus/zz_sc4-menu-builder/other.dat")
    val materialized = AtomicInteger(0)
    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(analysis(assignment.parentId, complete = false)),
          resourceEdits = Vector.empty,
          managedOutputState = ManagedOutputUiState.deferred(
            ManagedOutputPath.matcher(Vector(unrelatedOutputFile), pluginsFolder),
            signature = 1
          ) {
            materialized.incrementAndGet()
            Set.empty
          },
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          locationReviewIndex = reviewIndex(rowFor(assignment)),
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.displayedRows.size, 1)
    assertEquals(result.displayedRows.head.managedOutputState, None)
    assertEquals(materialized.get(), 0)
  }

  test("projects entry menu relationships into displayed rows") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val entry = MenuEntryRef(assignment.itemKind, assignment.target, assignment.buttonClass)
    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = None,
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          menuRelationships = EntryMenuRelationshipIndex(
            Map(entry -> EntryMenuRelationship(Vector("Commercial > CS$$ Ploppables", "Commercial > SimGoober CS$$")))
          ),
          parentLabel = id => s"Menu $id"
        )
      )

    val row = result.displayedRows.head
    assertEquals(row.menuRelationship.menuPaths, Vector("Commercial > CS$$ Ploppables", "Commercial > SimGoober CS$$"))
    assert(row.tooltipHtml.contains("Commercial &gt; SimGoober CS$$"))
    assert(row.tooltipHtml.contains("""<div class="labeled-list"><div class="label">All Menu Locations</div><ul>"""))
    assert(row.tooltipHtml.contains("<li>Commercial &gt; CS$$ Ploppables</li>"))
    assert(row.tooltipHtml.contains("<li>Commercial &gt; SimGoober CS$$</li>"))
    assert(!row.tooltipHtml.contains("""<td class="label">All Menu Locations</td>"""))
    assert(EntryDetailsText.render(row, Vector.empty).contains("All Menu Locations"))
  }

  test("keeps generated-output patch rows in the managed plan unmarked") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val pluginsFolder = Path.of("/plugins")
    val outputFile = pluginsFolder.resolve(assignment.patchFile)
    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(assignment.parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(analysis(assignment.parentId, complete = false)),
          resourceEdits = Vector.empty,
          managedOutputState = ManagedOutputUiState(
            Some(ManagedOutputPath.matcher(Vector(outputFile), pluginsFolder)),
            managedEntryKeys = Set(MenuExportGeneratedTargetKey.forAssignment(assignment))
          ),
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          locationReviewIndex = reviewIndex(rowFor(assignment)),
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.displayedRows.size, 1)
    assert(!result.displayedRows.head.staleManagedOutput)
    assertEquals(result.displayedRows.head.sourceLabelForDisplay, "submenu patch (reviewed)")
  }

  test("keeps generated-output Flora cycle member rows unmarked when the representative is managed") {
    val parentId = "0xWINTER01"
    val primary = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448901)
    val memberAssignment = floraAssignment(parentId, member)
    val managedPrimaryRef = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(primary.gid, primary.iid), None)
    val index = MenuAssignmentIndex(Vector(memberAssignment), Vector.empty)
    val cycleIndex = FloraCycleIndex.fromCycles(Vector(FloraCycle(primary, Vector(primary, member))))
    val pluginsFolder = Path.of("/plugins")
    val outputFile = pluginsFolder.resolve(memberAssignment.patchFile)

    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(parentId),
          draft = MenuEditDraft(index),
          targetAnalysis = Some(analysis(parentId, complete = true, floraCycleIndex = cycleIndex)),
          resourceEdits = Vector.empty,
          managedOutputState = ManagedOutputUiState(
            Some(ManagedOutputPath.matcher(Vector(outputFile), pluginsFolder)),
            managedEntryKeys = Set(
              MenuExportGeneratedTargetKey.Relationship(
                MenuExportTargetKey.forEntry(managedPrimaryRef, Sc4SubmenuProperties.ItemSubmenuParentId)
              )
            )
          ),
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = true,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          showNotInstalledEntries = true,
          locationReviewIndex = reviewIndex(rowFor(memberAssignment)),
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.displayedRows.map(_.targetTgi), Vector(member))
    assert(!result.displayedRows.head.staleManagedOutput)
    assertEquals(result.displayedRows.head.sourceLabelForDisplay, "submenu patch (not installed, reviewed)")
  }

  test("base rows and search projection match the legacy one-shot build") {
    val assignment = menuAssignment()
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val pluginsFolder = Path.of("/plugins")
    val outputFile = pluginsFolder.resolve(assignment.patchFile)
    val input =
      EntryTableRowsBuilder.Input(
        value = snapshot(index),
        scope = Some(assignment.parentId),
        draft = MenuEditDraft(index),
        targetAnalysis = Some(analysis(assignment.parentId, complete = false)),
        resourceEdits = Vector.empty,
        managedOutputState = ManagedOutputUiState(
          Some(ManagedOutputPath.matcher(Vector(outputFile), pluginsFolder)),
          managedEntryKeys = Set.empty
        ),
        draftDisplayRows = Map.empty,
        searchText = "submenu patch",
        filterEntriesBySelectedNode = true,
        showRelatedFloraEntries = false,
        showOverriddenEntries = false,
        showBlockedEntries = false,
        parentLabel = id => s"Menu $id"
      )

    val oneShot = EntryTableRowsBuilder.build(input)
    val projected = EntryTableRowsBuilder.projectRows(EntryTableRowsBuilder.buildBaseRows(input), input)

    assertEquals(projected.menuScopeRows, oneShot.menuScopeRows)
    assertEquals(projected.displayedRows, oneShot.displayedRows)
    assertEquals(projected.filterCounts, oneShot.filterCounts)
    assertEquals(projected.activeFilterCount, oneShot.activeFilterCount)
    assertEquals(projected.scopeLabel, oneShot.scopeLabel)
    assertEquals(projected.queryMatchedCount, oneShot.queryMatchedCount)
    assertEquals(projected.availableCount, oneShot.availableCount)
  }

  test("projection counts hidden related flora without selecting the filter badge") {
    val assignment = menuAssignment()
    val row = EntryTableRow.patch(
      entryLabel = "SimFox Willow Trees",
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      sourceLoadOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      menuLabel = "SimFox Trees",
      assignment = assignment,
      relatedFloraHiddenRows = 12
    )
    val input =
      baseProjectionInput(showRelatedFloraEntries = false)
    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(row), relatedFloraHiddenRows = 12, scopeLabel = "SimFox Trees"),
        input
      )

    assertEquals(result.queryMatchedCount, 1)
    assertEquals(result.filterCounts.relatedFlora, 12)
    assertEquals(result.activeFilterCount, 0)
  }

  test("filter badge counts selected entry filter controls, not hidden row categories") {
    val parentId = "0x34E40B3D"
    val hiddenOverridden = rowFor(menuAssignment(parentId, 0x0fa34506)).copy(overwritten = true)
    val hiddenBlocked = rowFor(menuAssignment(parentId, 0x0fa34507)).copy(blocked = true)
    val hiddenNotInstalled = rowFor(menuAssignment(parentId, 0x0fa34508)).copy(installed = Some(false))
    val relatedFlora = rowFor(menuAssignment(parentId, 0x0fa34509)).copy(relatedFloraHiddenRows = 3)

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(hiddenOverridden, hiddenBlocked, hiddenNotInstalled, relatedFlora), relatedFloraHiddenRows = 3, scopeLabel = "All entries"),
        baseProjectionInput(filterEntriesBySelectedNode = false)
      )

    assertEquals(result.filterCounts.relatedFlora, 3)
    assertEquals(result.filterCounts.overridden, 1)
    assertEquals(result.filterCounts.blocked, 1)
    assertEquals(result.filterCounts.notInstalled, 1)
    assertEquals(result.activeFilterCount, 0)
  }

  test("related flora count reflects other active row filters") {
    val parentId = "0x34E40B3D"
    val unmanaged = rowFor(menuAssignment(parentId, 0x0fa34506)).copy(relatedFloraHiddenRows = 4)
    val managedAssignment = menuAssignment(parentId, 0x0fa34507)
    val managedEntry = ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(managedAssignment.itemKind, managedAssignment.targetTgi)
    val managed =
      rowFor(managedAssignment).copy(
        relatedFloraHiddenRows = 2,
        draftAssignment = Some(DraftMenuAssignment(parentId, managedEntry, DraftAssignmentState.Moved, None))
      )

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(unmanaged, managed), relatedFloraHiddenRows = 6, scopeLabel = "SimFox Trees"),
        baseProjectionInput(showManagedOnly = true)
      )

    assertEquals(result.filterCounts.relatedFlora, 2)
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(managedAssignment.targetTgi))
  }

  test("search narrows displayed rows without shrinking the available entry denominator") {
    val parentId = "0x34E40B3D"
    val seasonalA = rowFor(menuAssignment(parentId, 0x0fa34506)).copy(entryLabel = "Seasonal Alder")
    val evergreen = rowFor(menuAssignment(parentId, 0x0fa34507)).copy(entryLabel = "Evergreen Cedar")
    val seasonalB = rowFor(menuAssignment(parentId, 0x0fa34508)).copy(entryLabel = "Seasonal Birch")

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(seasonalA, evergreen, seasonalB), relatedFloraHiddenRows = 0, scopeLabel = "Trees"),
        baseProjectionInput(searchText = "seasonal")
      )

    assertEquals(result.queryMatchedCount, 2)
    assertEquals(result.availableCount, 3)
    assertEquals(result.displayedRows.map(_.displayLabel), Vector("Seasonal Alder", "Seasonal Birch"))
  }

  test("search matches entries when all words appear out of order") {
    val parentId = "0x34E40B3D"
    val alder = rowFor(menuAssignment(parentId, 0x0fa34506)).copy(entryLabel = "Seasonal Alder")
    val birch = rowFor(menuAssignment(parentId, 0x0fa34507)).copy(entryLabel = "Seasonal Birch")
    val cedar = rowFor(menuAssignment(parentId, 0x0fa34508)).copy(entryLabel = "Evergreen Cedar")

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(alder, birch, cedar), relatedFloraHiddenRows = 0, scopeLabel = "Trees"),
        baseProjectionInput(searchText = "alder seasonal")
      )

    assertEquals(result.queryMatchedCount, 1)
    assertEquals(result.displayedRows.map(_.displayLabel), Vector("Seasonal Alder"))
  }

  test("search denominator keeps hidden related flora from the active menu scope") {
    val parentId = "0x34E40B3D"
    val seasonal = rowFor(menuAssignment(parentId, 0x0fa34506)).copy(entryLabel = "Seasonal Alder", relatedFloraHiddenRows = 2)
    val evergreen = rowFor(menuAssignment(parentId, 0x0fa34507)).copy(entryLabel = "Evergreen Cedar", relatedFloraHiddenRows = 3)

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(seasonal, evergreen), relatedFloraHiddenRows = 5, scopeLabel = "Trees"),
        baseProjectionInput(searchText = "seasonal")
      )

    assertEquals(result.queryMatchedCount, 1)
    assertEquals(result.availableCount, 7)
    assertEquals(result.filterCounts.relatedFlora, 2)
    assertEquals(result.displayedRows.map(_.displayLabel), Vector("Seasonal Alder"))
  }

  test("restored flora removal suppresses hidden click-cycle members") {
    val parentId = "0xTREES001"
    val primary = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620271)
    val primaryAssignment = floraAssignment(parentId, primary)
    val memberAssignment = floraAssignment(parentId, member)
    val index = MenuAssignmentIndex(Vector(primaryAssignment, memberAssignment), Vector.empty)
    val primaryRef = MenuEntryUiKeys.entryRef(primaryAssignment.itemKind, primaryAssignment.targetTgi, primaryAssignment.buttonClass)
    val cycleIndex = FloraCycleIndex.fromCycles(Vector(FloraCycle(primary, Vector(primary, member))))
    val displays =
      EntryDisplayResolution(
        Map(
          EntryDisplayKey(PatchedItemKind.Flora, primary) ->
            display(PatchedItemKind.Flora, primary, "Poplars evergreen")
              .copy(icon = Some(ImageResourceSnapshot(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x00000051), ResourceKind.PngImage, 3, Some(44), Some(44), Array[Byte](1, 2, 3)))),
          EntryDisplayKey(PatchedItemKind.Flora, member) -> display(PatchedItemKind.Flora, member, "Grfe_populus_summer_B")
        ),
        Vector.empty
      )

    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(parentId),
          draft = MenuEditDraft(index).remove(parentId, primaryRef),
          targetAnalysis = Some(analysis(parentId, complete = true, floraCycleIndex = cycleIndex, displays = displays)),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.displayedRows.size, 1)
    val row = result.displayedRows.head
    assertEquals(row.targetTgi, primary)
    assertEquals(row.displayLabel, "Poplars evergreen")
    assert(row.displayIcon.nonEmpty)
    assertEquals(row.draftAssignment.map(_.state), Some(DraftAssignmentState.Removed))
    assert(row.isRemovedPlaceholder)
    assertEquals(row.relatedFloraTargets, Vector(member))
    assert(!result.menuScopeRows.exists(_.targetTgi == member))
  }

  test("managed-only entry filter keeps only managed rows") {
    val parentId = "0x34E40B3D"
    val normalAssignment = menuAssignment(parentId, 0x0fa34506)
    val managedAssignment = menuAssignment(parentId, 0x0fa34507)
    val normalRow = rowFor(normalAssignment)
    val managedEntry = ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(managedAssignment.itemKind, managedAssignment.targetTgi)
    val managedRow =
      rowFor(managedAssignment).copy(
        draftAssignment = Some(DraftMenuAssignment(parentId, managedEntry, DraftAssignmentState.Moved, None))
      )
    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(normalRow, managedRow), relatedFloraHiddenRows = 0, scopeLabel = "Managed Test"),
        baseProjectionInput(showManagedOnly = true)
      )

    assertEquals(result.filterCounts.managed, 1)
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(managedAssignment.targetTgi))
  }

  test("not-installed entry filter hides unresolved patch targets by default") {
    val installed = rowFor(menuAssignment("0x34E40B3D", 0x0fa34506)).copy(entryLabel = "Installed Building")
    val notInstalled = rowFor(menuAssignment("0x34E40B3D", 0x0fa34507)).copy(installed = Some(false))

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(installed, notInstalled), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(filterEntriesBySelectedNode = false)
      )

    assertEquals(result.filterCounts.notInstalled, 1)
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(installed.targetTgi))
    assertEquals(result.activeFilterCount, 0)
  }

  test("not-installed entry filter can reveal unresolved patch targets with a clear source tag") {
    val installed = rowFor(menuAssignment("0x34E40B3D", 0x0fa34506)).copy(entryLabel = "Installed Building")
    val notInstalled = rowFor(menuAssignment("0x34E40B3D", 0x0fa34507)).copy(installed = Some(false))

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(installed, notInstalled), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(filterEntriesBySelectedNode = false, showNotInstalledEntries = true)
      )

    assertEquals(result.filterCounts.notInstalled, 1)
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(installed.targetTgi, notInstalled.targetTgi))
    assertEquals(notInstalled.sourceLabelForDisplay, "submenu patch (not installed, needs review)")
  }

  test("copied draft targets materialize without leaking a synthetic source file") {
    val sourceParent = "0xTREES001"
    val targetParent = "0xSEASON01"
    val sourceAssignment = menuAssignment(sourceParent, 0x0fa34506).copy(patchFile = Path.of("flora/source-menu.dat"))
    val entry = MenuEntryUiKeys.entryRef(sourceAssignment.itemKind, sourceAssignment.targetTgi, sourceAssignment.buttonClass)
    val fallbackRow =
      rowFor(sourceAssignment).copy(
        entryLabel = "SimFox Willow Trees",
        sourcePath = Some(Path.of("flora/source-menu.dat")),
        exemplarSourcePath = Some(Path.of("flora/source-menu.dat"))
      )
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource(sourceParent, targetParent, entry)
    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(MenuAssignmentIndex.Empty),
          scope = Some(targetParent),
          draft = draft,
          targetAnalysis = Some(analysis(targetParent, complete = false)),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map(entry -> fallbackRow),
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          parentLabel = id => s"Menu $id"
        )
      )

    assertEquals(result.displayedRows.map(_.displayLabel), Vector("SimFox Willow Trees"))
    val copiedRow = result.displayedRows.head
    assertEquals(copiedRow.draftAssignment.map(_.state), Some(DraftAssignmentState.CopiedTarget))
    assertEquals(copiedRow.sourceGroupingPath, Some(Path.of("flora/source-menu.dat")))
    assertEquals(copiedRow.patchAssignment.flatMap(MenuEntryUiKeys.realPatchFile), None)
    assert(!copiedRow.searchText.contains("<draft>"))
    assert(!copiedRow.searchText.contains(MenuEntryUiKeys.DraftPatchFile.toString))
    assert(!EntryDetailsText.render(copiedRow, Vector.empty).contains(MenuEntryUiKeys.DraftPatchFile.toString))
  }

  test("draft patch placeholder is an internal valid path marker, not the old angle-bracket label") {
    assert(!MenuEntryUiKeys.DraftPatchFile.toString.contains("<"))
    assert(!MenuEntryUiKeys.DraftPatchFile.toString.contains(">"))
    assertEquals(MenuEntryUiKeys.realPatchFile(menuAssignment().copy(patchFile = MenuEntryUiKeys.DraftPatchFile)), None)
  }

  test("needs-review filter is location-specific and depends only on review markers") {
    val canonicalParent = "0xAAAA0001"
    val workingParent = "0xBBBB0001"
    val sharedTarget = 0x0fa34506
    val needsTarget = 0x0fa34507
    val nonCanonicalShared = rowFor(menuAssignment(workingParent, sharedTarget))
    val canonicalOccurrence = rowFor(menuAssignment(canonicalParent, sharedTarget))
    val needsReview = rowFor(menuAssignment(workingParent, needsTarget))
    val canonicalReview =
      ManagedEntryLocationReview(
        canonicalOccurrence.parentId,
        ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(canonicalOccurrence),
        Instant.parse("2026-06-01T07:00:00Z"),
        "session-test"
      )

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(
          Vector(nonCanonicalShared, canonicalOccurrence, needsReview),
          relatedFloraHiddenRows = 0,
          scopeLabel = "All entries"
        ),
        baseProjectionInput(
          filterEntriesBySelectedNode = false,
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex(Vector(canonicalReview))
        )
      )

    assertEquals(result.filterCounts.needsLocationReview, 2)
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(nonCanonicalShared.targetTgi, needsReview.targetTgi))
    assertEquals(result.activeFilterCount, 1)
  }

  test("needs-review filter honors manual location review state") {
    val workingParent = "0xBBBB0001"
    val reviewed = rowFor(menuAssignment(workingParent, 0x0fa34506))
    val needsReview = rowFor(menuAssignment(workingParent, 0x0fa34507))
    val review =
      ManagedEntryLocationReview(
        workingParent,
        ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(reviewed),
        Instant.parse("2026-06-01T07:00:00Z"),
        "session-test"
      )

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(reviewed, needsReview), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(
          filterEntriesBySelectedNode = false,
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex(Vector(review))
        )
      )

    assertEquals(result.filterCounts.needsLocationReview, 1)
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(needsReview.targetTgi))
    assertEquals(result.menuScopeRows.find(_.targetTgi == reviewed.targetTgi).map(_.locationReviewState), Some(EntryLocationReviewState.Reviewed))
  }

  test("needs-review state uses selectable relationship parent when row parent is unresolved") {
    val unresolvedParent = "0x4A38D8D4"
    val visibleParent = "0xED807F32"
    val row = rowFor(menuAssignment(unresolvedParent, 0x32f18322))
    val entry = ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(row)
    val relationship =
      EntryMenuRelationship(
        menuPaths = Vector("Civic Tools > Park > Reviewed Menu"),
        menuLocations = Vector(
          EntryMenuLocation(unresolvedParent, unresolvedParent, selectable = false),
          EntryMenuLocation(visibleParent, "Civic Tools > Park > Reviewed Menu", selectable = true)
        )
      )
    val review =
      ManagedEntryLocationReview(visibleParent, entry, Instant.parse("2026-06-01T07:00:00Z"), "session-test")

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(row), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(
          filterEntriesBySelectedNode = false,
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex(Vector(review)),
          menuRelationships = EntryMenuRelationshipIndex(Map(entry -> relationship))
        )
      )

    assertEquals(result.filterCounts.needsLocationReview, 0)
    assertEquals(result.displayedRows, Vector.empty)
    assertEquals(result.menuScopeRows.head.locationReviewState, EntryLocationReviewState.Reviewed)
  }

  test("needs-review state stays per visible menu when row parent is selectable") {
    val currentParent = "0xCURRENT1"
    val otherParent = "0xREVIEWED"
    val row = rowFor(menuAssignment(currentParent, 0x32f18322))
    val entry = ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(row)
    val relationship =
      EntryMenuRelationship(
        menuPaths = Vector("Current Menu", "Reviewed Menu"),
        menuLocations = Vector(
          EntryMenuLocation(currentParent, "Current Menu", selectable = true),
          EntryMenuLocation(otherParent, "Reviewed Menu", selectable = true)
        )
      )
    val review =
      ManagedEntryLocationReview(otherParent, entry, Instant.parse("2026-06-01T07:00:00Z"), "session-test")

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(row), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(
          filterEntriesBySelectedNode = false,
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex(Vector(review)),
          menuRelationships = EntryMenuRelationshipIndex(Map(entry -> relationship))
        )
      )

    assertEquals(result.filterCounts.needsLocationReview, 1)
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(row.targetTgi))
    assertEquals(result.menuScopeRows.head.locationReviewState, EntryLocationReviewState.NeedsReview)
  }

  test("needs-review filter can narrow the selected menu instead of replacing it") {
    val workingParent = "0xBBBB0001"
    val reviewed = rowFor(menuAssignment(workingParent, 0x0fa34506))
    val needsReview = rowFor(menuAssignment(workingParent, 0x0fa34507))
    val review =
      ManagedEntryLocationReview(
        workingParent,
        ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(reviewed),
        Instant.parse("2026-06-01T07:00:00Z"),
        "session-test"
      )

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(reviewed, needsReview), relatedFloraHiddenRows = 0, scopeLabel = "Selected menu"),
        baseProjectionInput(
          filterEntriesBySelectedNode = true,
          showNeedsLocationReviewOnly = true,
          locationReviewIndex = ManagedEntryLocationReviewIndex(Vector(review))
        )
      )

    assertEquals(result.displayedRows.map(_.targetTgi), Vector(needsReview.targetTgi))
    assertEquals(result.availableCount, 1)
    assertEquals(result.activeFilterCount, 1)
  }

  test("staged placement targets are treated as reviewed before autosave persists markers") {
    val parentId = "0xBBBB0001"
    val assignment = menuAssignment(parentId, 0x0fa34506)
    val entry = ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(assignment.itemKind, assignment.targetTgi)
    val movedTarget =
      rowFor(assignment).copy(
        sourceLabel = "draft move",
        draftAssignment = Some(DraftMenuAssignment(parentId, entry, DraftAssignmentState.Moved, None))
      )

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(movedTarget), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(
          filterEntriesBySelectedNode = false,
          showNeedsLocationReviewOnly = true
        )
      )

    assertEquals(result.filterCounts.needsLocationReview, 0)
    assertEquals(result.displayedRows, Vector.empty)
    assertEquals(result.menuScopeRows.head.locationReviewState, EntryLocationReviewState.Reviewed)
    assertEquals(result.menuScopeRows.head.sourceLabelForDisplay, "draft move (reviewed)")
  }

  test("staged source placeholders do not show location review markers") {
    val parentId = "0xAAAA0001"
    val assignment = menuAssignment(parentId, 0x0fa34506)
    val entry = ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(assignment.itemKind, assignment.targetTgi)
    val movedSourcePlaceholder =
      rowFor(assignment).copy(
        sourceLabel = "submenu patch (draft move)",
        draftSourcePlaceholder = true,
        draftAssignment = Some(DraftMenuAssignment(parentId, entry, DraftAssignmentState.Moved, None))
      )

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(movedSourcePlaceholder), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(
          filterEntriesBySelectedNode = false,
          showNeedsLocationReviewOnly = true
        )
      )

    assertEquals(result.filterCounts.needsLocationReview, 0)
    assertEquals(result.displayedRows, Vector.empty)
    assertEquals(result.menuScopeRows.head.sourceLabelForDisplay, "submenu patch (draft move)")
  }

  test("staged source placeholders resolve display data from selected-menu analysis") {
    val sourceParent = "0xAAAA0001"
    val targetParent = "0xBBBB0002"
    val assignment = menuAssignment(sourceParent, 0x0fa34506)
    val index = MenuAssignmentIndex(Vector(assignment), Vector.empty)
    val entry = MenuEntryUiKeys.entryRef(assignment.itemKind, assignment.targetTgi)
    val icon =
      ImageResourceSnapshot(
        TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x00000052),
        ResourceKind.PngImage,
        3,
        Some(44),
        Some(44),
        Array[Byte](4, 5, 6)
      )
    val displays =
      EntryDisplayResolution(
        Map(
          EntryDisplayKey(assignment.itemKind, assignment.targetTgi) ->
            display(assignment.itemKind, assignment.targetTgi, "Resolved Draft Source").copy(icon = Some(icon))
        ),
        Vector.empty
      )

    val result =
      EntryTableRowsBuilder.build(
        EntryTableRowsBuilder.Input(
          value = snapshot(index),
          scope = Some(sourceParent),
          draft = MenuEditDraft(index).move(sourceParent, targetParent, entry),
          targetAnalysis = Some(analysis(sourceParent, complete = true, displays = displays)),
          resourceEdits = Vector.empty,
          draftDisplayRows = Map.empty,
          searchText = "",
          filterEntriesBySelectedNode = true,
          showRelatedFloraEntries = false,
          showOverriddenEntries = false,
          showBlockedEntries = false,
          parentLabel = id => s"Menu $id"
        )
      )

    val row = result.displayedRows.head
    assertEquals(row.displayLabel, "Resolved Draft Source")
    assertEquals(row.icon, Some(icon))
    assert(row.draftSourcePlaceholder)
    assertEquals(row.sourceLabelForDisplay, "submenu patch (draft move)")
  }

  test("needs-review count composes with managed-only entry filter") {
    val canonicalParent = "0xAAAA0001"
    val normal = rowFor(menuAssignment("0xBBBB0001", 0x0fa34506))
    val managedAssignment = menuAssignment("0xBBBB0001", 0x0fa34507)
    val managedEntry = ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(managedAssignment.itemKind, managedAssignment.targetTgi)
    val managed =
      rowFor(managedAssignment).copy(
        draftAssignment = Some(DraftMenuAssignment(managedAssignment.parentId, managedEntry, DraftAssignmentState.CopiedSource, None))
      )
    val canonicalManaged = rowFor(menuAssignment(canonicalParent, 0x0fa34507))

    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(normal, managed, canonicalManaged), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(
          filterEntriesBySelectedNode = false,
          showManagedOnly = true,
          showNeedsLocationReviewOnly = true
        )
      )

    assertEquals(result.filterCounts.needsLocationReview, 1)
    assertEquals(result.filterCounts.managed, 1)
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(managed.targetTgi))
  }

  test("source package filter narrows projection without changing base rows") {
    val selected = rowFor(menuAssignment("0x34E40B3D", 0x0fa34506).copy(patchFile = Path.of("899-submenus/source-a.dat")))
    val other = rowFor(menuAssignment("0x34E40B3D", 0x0fa34507).copy(patchFile = Path.of("899-submenus/source-b.dat")))
    val result =
      EntryTableRowsBuilder.projectRows(
        EntryTableRowsBuilder.BaseRows(Vector(selected, other), relatedFloraHiddenRows = 0, scopeLabel = "All entries"),
        baseProjectionInput(
          filterEntriesBySelectedNode = false
        ).copy(sourcePackageFilter = Some(PatchSourceContentFilter(Path.of("899-submenus/source-a.dat"), Set(selected.parentId), "source-a.dat")))
      )

    assertEquals(result.menuScopeRows.map(_.targetTgi), Vector(selected.targetTgi, other.targetTgi))
    assertEquals(result.displayedRows.map(_.targetTgi), Vector(selected.targetTgi))
    assertEquals(result.scopeLabel, "Patch Source: source-a.dat")
    assertEquals(result.activeFilterCount, 1)
  }

  test("large base-row materialization keeps deterministic row order") {
    val parentId = "0x34E40B3D"
    val assignments = manyAssignments(parentId, count = 2200)
    val index = MenuAssignmentIndex(assignments, Vector.empty)
    val input =
      EntryTableRowsBuilder.Input(
        value = snapshot(index),
        scope = Some(parentId),
        draft = MenuEditDraft(index),
        targetAnalysis = Some(analysis(parentId, complete = false)),
        resourceEdits = Vector.empty,
        draftDisplayRows = Map.empty,
        searchText = "0x000100",
        filterEntriesBySelectedNode = true,
        showRelatedFloraEntries = false,
        showOverriddenEntries = false,
        showBlockedEntries = false,
        parentLabel = id => s"Menu $id"
      )

    val result = EntryTableRowsBuilder.build(input)

    assertEquals(result.menuScopeRows.size, assignments.size)
    assertEquals(result.menuScopeRows.take(5).map(_.targetTgi), assignments.take(5).map(_.targetTgi))
    assertEquals(result.menuScopeRows.last.targetTgi, assignments.last.targetTgi)
    assert(result.queryMatchedCount > 0)
    assert(result.displayedRows.forall(_.searchText.contains("0x000100")))
  }

  test("large base-row materialization remains cancellable") {
    val parentId = "0x34E40B3D"
    val index = MenuAssignmentIndex(manyAssignments(parentId, count = 2200), Vector.empty)
    val checks = AtomicInteger(0)
    val input =
      EntryTableRowsBuilder.Input(
        value = snapshot(index),
        scope = Some(parentId),
        draft = MenuEditDraft(index),
        targetAnalysis = Some(analysis(parentId, complete = false)),
        resourceEdits = Vector.empty,
        draftDisplayRows = Map.empty,
        searchText = "",
        filterEntriesBySelectedNode = true,
        showRelatedFloraEntries = false,
        showOverriddenEntries = false,
        showBlockedEntries = false,
        parentLabel = id => s"Menu $id",
        isCancelled = () => checks.incrementAndGet() > 20
      )

    intercept[CancellationException] {
      EntryTableRowsBuilder.buildBaseRows(input)
    }
  }

  private def analysis(
      parentId: String,
      complete: Boolean,
      floraCycleIndex: FloraCycleIndex = FloraCycleIndex.Empty,
      displays: EntryDisplayResolution = EntryDisplayResolution(Map.empty, Vector.empty)
  ): TargetAnalysisResult =
    TargetAnalysisResult(
      parentId = Some(parentId),
      resolution = PatchTargetResolution(Vector.empty, Vector.empty),
      entryDisplays = displays,
      vanillaEntries = VanillaMenuEntryIndex.Empty,
      suppressedVanillaEntries = VanillaMenuEntryIndex.Empty,
      floraCycleIndex = floraCycleIndex,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      message = "partial",
      complete = complete
    )

  private def rowFor(assignment: MenuEntryAssignment): EntryTableRow =
    EntryTableRow.patch(
      entryLabel = assignment.targetTgi.display,
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      sourceLoadOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      menuLabel = "Menu",
      assignment = assignment
    )

  private def baseProjectionInput(
      showRelatedFloraEntries: Boolean = false,
      showManagedOnly: Boolean = false,
      filterEntriesBySelectedNode: Boolean = true,
      showNotInstalledEntries: Boolean = false,
      showNeedsLocationReviewOnly: Boolean = false,
      locationReviewIndex: ManagedEntryLocationReviewIndex = ManagedEntryLocationReviewIndex.Empty,
      menuRelationships: EntryMenuRelationshipIndex = EntryMenuRelationshipIndex.Empty,
      searchText: String = ""
  ): EntryTableRowsBuilder.Input =
    EntryTableRowsBuilder.Input(
      value = snapshot(MenuAssignmentIndex.Empty),
      scope = Some("0x34E40B3D"),
      draft = MenuEditDraft(MenuAssignmentIndex.Empty),
      targetAnalysis = None,
      resourceEdits = Vector.empty,
      draftDisplayRows = Map.empty,
      searchText = searchText,
      filterEntriesBySelectedNode = filterEntriesBySelectedNode,
      showRelatedFloraEntries = showRelatedFloraEntries,
      showOverriddenEntries = false,
      showBlockedEntries = false,
      showNotInstalledEntries = showNotInstalledEntries,
      showManagedOnly = showManagedOnly,
      showNeedsLocationReviewOnly = showNeedsLocationReviewOnly,
      locationReviewIndex = locationReviewIndex,
      menuRelationships = menuRelationships,
      parentLabel = id => s"Menu $id"
    )

  private def reviewIndex(rows: EntryTableRow*): ManagedEntryLocationReviewIndex =
    ManagedEntryLocationReviewIndex(
      rows.toVector.map(row =>
        ManagedEntryLocationReview(
          row.parentId,
          ch.jevans.sc4menu.ui.MenuEntryUiKeys.entryRef(row),
          Instant.parse("2026-06-01T07:00:00Z"),
          "session-test"
        )
      )
    )

  private def menuAssignment(): MenuEntryAssignment =
    menuAssignment("0x34E40B3D", 0x0fa34506)

  private def menuAssignment(parentId: String, instanceId: Int): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = PatchedItemKind.Building,
      buttonClass = None,
      target = PatchTargetReference(0xcf94dbb8, instanceId),
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )

  private def floraAssignment(parentId: String, tgi: TgiKey): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = PatchedItemKind.Flora,
      buttonClass = Some(4),
      target = PatchTargetReference(tgi.gid, tgi.iid),
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, tgi.iid),
      patchFile = Path.of("899-submenus/flora-cycle.dat"),
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )

  private def display(itemKind: PatchedItemKind, targetTgi: TgiKey, name: String): EntryDisplay =
    EntryDisplay(
      key = EntryDisplayKey(itemKind, targetTgi),
      name = Some(name),
      description = None,
      icon = None,
      itemOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      sourcePath = Some(Path.of("flora/source.dat")),
      sourceLoadOrder = Some(1 -> 1),
      binding = DisplayResourceBinding(targetTgi),
      blocked = false,
      installed = true
    )

  private def pluginFile(relativePath: Path): PluginFile =
    PluginFile(
      path = Path.of("/plugins").resolve(relativePath),
      relativePath = relativePath,
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = 1L,
      modifiedMillis = 1L
    )

  private def manyAssignments(parentId: String, count: Int): Vector[MenuEntryAssignment] =
    (0 until count).toVector.map { index =>
      menuAssignment().copy(
        parentId = parentId,
        target = PatchTargetReference(0xcf94dbb8, 0x00010000 + index),
        patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, index + 1),
        sourceOrder = ch.jevans.sc4menu.menu.MenuEntrySourceOrder(0, 0, index, 0)
      )
    }

  private def snapshot(index: MenuAssignmentIndex): MenuBuilderSnapshot =
    val emptyIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val emptyScan = PluginScanResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(
      pluginIndex = emptyIndex,
      pluginTgiIndex = TgiIndex.Empty,
      packageSnapshots = Vector.empty,
      menuPackageIndex = emptyIndex,
      menuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
    MenuBuilderSnapshot(
      config = AppConfig.Default,
      coreGameScan = emptyScan,
      localeScan = emptyScan,
      coreMenuIconIndex = emptyIndex,
      coreMenuIcons = CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
      pluginsScan = emptyScan,
      menuMetadataSource = PluginMenuMetadataSource.eager(metadata),
      submenuIndex = emptyIndex,
      submenuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty,
      buttonTexts = ButtonResourceResolution(Vector.empty, Vector.empty),
      buttonIcons = ButtonIconResolution(Vector.empty, Vector.empty),
      assignmentIndex = index,
      canonicalTree = None,
      topology = MenuTopology(Vector.empty, Map.empty, Map.empty, Vector.empty, Vector.empty),
      elapsed = Duration.Zero
    )
end EntryTableRowsBuilderSuite
