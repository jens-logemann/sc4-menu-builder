package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchedItemKind, PatchTargetReference}
import ch.jevans.sc4menu.managed.{ManagedEntryLocationReview, ManagedEntryLocationReviewIndex, ManagedOutputPath}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.{
  EntryFilterCounts,
  EntryRowsBaseCache,
  EntryRowsProjectionCache,
  EntryTableRowsBuilder,
  ManagedOutputUiState,
  PluginFileAvailability
}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Path
import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger

class EntryRowsBaseCacheSuite extends munit.FunSuite:
  test("reuses base rows for equivalent non-projection inputs") {
    val cache = EntryRowsBaseCache()
    val input = baseInput(showRelatedFloraEntries = false)
    val rows = EntryTableRowsBuilder.BaseRows(Vector.empty, relatedFloraHiddenRows = 0, scopeLabel = "All entries")

    cache.store(input, rows)

    assertEquals(cache.cached(input), Some(rows))
  }

  test("does not reuse base rows when base-affecting inputs change") {
    val cache = EntryRowsBaseCache()
    val rows = EntryTableRowsBuilder.BaseRows(Vector.empty, relatedFloraHiddenRows = 0, scopeLabel = "All entries")

    cache.store(baseInput(showRelatedFloraEntries = false), rows)

    assertEquals(cache.cached(baseInput(showRelatedFloraEntries = true)), None)
  }

  test("reuses base rows by managed-output signature without forcing deferred keys") {
    val cache = EntryRowsBaseCache()
    val rows = EntryTableRowsBuilder.BaseRows(Vector.empty, relatedFloraHiddenRows = 0, scopeLabel = "All entries")
    val materialized = AtomicInteger(0)
    val matcher = ManagedOutputPath.matcher(Vector(Path.of("/plugins/out.dat")), Path.of("/plugins"))
    val stored =
      baseInput(showRelatedFloraEntries = false).copy(
        managedOutputState = ManagedOutputUiState.deferred(matcher, signature = 42) {
          materialized.incrementAndGet()
          Set.empty
        }
      )
    val equivalent =
      baseInput(showRelatedFloraEntries = false).copy(
        managedOutputState = ManagedOutputUiState.deferred(matcher, signature = 42) {
          materialized.incrementAndGet()
          Set.empty
        }
      )

    cache.store(stored, rows)

    assertEquals(cache.cached(equivalent), Some(rows))
    assertEquals(materialized.get(), 0)
  }

  test("keeps multiple scopes in the shared base row cache") {
    val cache = EntryRowsBaseCache(maxEntries = 2)
    val allRows = EntryTableRowsBuilder.BaseRows(Vector.empty, relatedFloraHiddenRows = 0, scopeLabel = "All entries")
    val selectedRows = EntryTableRowsBuilder.BaseRows(Vector.empty, relatedFloraHiddenRows = 0, scopeLabel = "Fire")
    val allInput = baseInput(showRelatedFloraEntries = false, scope = None)
    val selectedInput = baseInput(showRelatedFloraEntries = false, scope = Some("fire"))

    cache.store(allInput, allRows)
    cache.store(selectedInput, selectedRows)

    assertEquals(cache.cached(allInput), Some(allRows))
    assertEquals(cache.cached(selectedInput), Some(selectedRows))
  }

  test("evicts the oldest base rows when capacity is exceeded") {
    val cache = EntryRowsBaseCache(maxEntries = 1)
    val allInput = baseInput(showRelatedFloraEntries = false, scope = None)
    val selectedInput = baseInput(showRelatedFloraEntries = false, scope = Some("fire"))

    cache.store(allInput, EntryTableRowsBuilder.BaseRows(Vector.empty, relatedFloraHiddenRows = 0, scopeLabel = "All entries"))
    cache.store(selectedInput, EntryTableRowsBuilder.BaseRows(Vector.empty, relatedFloraHiddenRows = 0, scopeLabel = "Fire"))

    assertEquals(cache.cached(allInput), None)
    assert(cache.cached(selectedInput).nonEmpty)
  }

  test("reuses projected rows for equivalent projection inputs") {
    val cache = EntryRowsProjectionCache()
    val base = baseInput(showRelatedFloraEntries = false)
    val result = resultFor("All entries")
    val input = projectionInput(base, searchText = "pond")

    cache.store(input, result)

    assertEquals(cache.cached(input), Some(result))
  }

  test("does not reuse projected rows when search text changes") {
    val cache = EntryRowsProjectionCache()
    val base = baseInput(showRelatedFloraEntries = false)
    val result = resultFor("All entries")

    cache.store(projectionInput(base, searchText = "pond"), result)

    assertEquals(cache.cached(projectionInput(base, searchText = "PEG pond")), None)
  }

  test("does not reuse projected rows when location review markers change") {
    val cache = EntryRowsProjectionCache()
    val base = baseInput(showRelatedFloraEntries = false)
    val result = resultFor("All entries")
    val target = TgiKey(TgiKey.ExemplarType, 0x1000, 0x2000)
    val review =
      ManagedEntryLocationReview(
        "0xBBBB0001",
        MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(target.gid, target.iid)),
        Instant.parse("2026-06-27T08:00:00Z"),
        "session-test"
      )

    cache.store(projectionInput(base, searchText = "pond"), result)

    assertEquals(
      cache.cached(
        projectionInput(
          base,
          searchText = "pond",
          locationReviewIndex = ManagedEntryLocationReviewIndex(Vector(review))
        )
      ),
      None
    )
  }

  test("does not reuse projected rows when plugin file availability changes") {
    val cache = EntryRowsProjectionCache()
    val base = baseInput(showRelatedFloraEntries = false)
    val result = resultFor("All entries")

    cache.store(projectionInput(base, searchText = "pond"), result)

    assertEquals(
      cache.cached(
        projectionInput(
          base,
          searchText = "pond",
          sourceAvailability = PluginFileAvailability(Some(Set("available.dat")))
        )
      ),
      None
    )
  }

  private def baseInput(
      showRelatedFloraEntries: Boolean,
      scope: Option[String] = None
  ): EntryRowsBaseCache.Input =
    EntryRowsBaseCache.Input(
      snapshotValue = null.asInstanceOf[MenuBuilderSnapshot],
      scope = scope,
      draft = MenuEditDraft(MenuAssignmentIndex(Vector.empty, Vector.empty)),
      targetAnalysis = None,
      resourceEdits = Vector.empty,
      managedOutputState = ManagedOutputUiState.Empty,
      draftDisplayRows = Map.empty,
      showRelatedFloraEntries = showRelatedFloraEntries
    )

  private def projectionInput(
      base: EntryRowsBaseCache.Input,
      searchText: String,
      locationReviewIndex: ManagedEntryLocationReviewIndex = ManagedEntryLocationReviewIndex.Empty,
      sourceAvailability: PluginFileAvailability = PluginFileAvailability.Empty
  ): EntryRowsProjectionCache.Input =
    EntryRowsProjectionCache.Input(
      base = base,
      searchText = searchText,
      filterEntriesBySelectedNode = false,
      showOverriddenEntries = false,
      showBlockedEntries = false,
      showNotInstalledEntries = false,
      showManagedOnly = false,
      showNeedsLocationReviewOnly = false,
      sourcePackageFilter = None,
      locationReviewIndex = locationReviewIndex,
      sourceAvailability = sourceAvailability
    )

  private def resultFor(scopeLabel: String): EntryTableRowsBuilder.Result =
    val base = EntryTableRowsBuilder.BaseRows(Vector.empty, relatedFloraHiddenRows = 0, scopeLabel = scopeLabel)
    EntryTableRowsBuilder.Result(
      menuScopeRows = Vector.empty,
      displayedRows = Vector.empty,
      filterCounts = EntryFilterCounts.Empty,
      activeFilterCount = 0,
      scopeLabel = scopeLabel,
      queryMatchedCount = 0,
      availableCount = 0,
      baseRows = base
    )
end EntryRowsBaseCacheSuite
