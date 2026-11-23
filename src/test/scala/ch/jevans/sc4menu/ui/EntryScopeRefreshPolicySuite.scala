package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.EntryScopeRefreshPolicy

class EntryScopeRefreshPolicySuite extends munit.FunSuite:
  test("clears stale visible rows when the entry scope changes before async refresh completes") {
    assert(
      EntryScopeRefreshPolicy.shouldClearRowsBeforeScopeRefresh(
        displayedScope = Some(Some("0x12345678")),
        nextScope = None,
        displayedRowCount = 12
      )
    )
    assert(
      EntryScopeRefreshPolicy.shouldClearRowsBeforeScopeRefresh(
        displayedScope = Some(None),
        nextScope = Some("0x12345678"),
        displayedRowCount = 12
      )
    )
  }

  test("keeps same-scope rows visible while a replacement projection is pending") {
    assert(
      !EntryScopeRefreshPolicy.shouldClearRowsBeforeScopeRefresh(
        displayedScope = Some(None),
        nextScope = None,
        displayedRowCount = 12
      )
    )
    assert(
      !EntryScopeRefreshPolicy.shouldClearRowsBeforeScopeRefresh(
        displayedScope = None,
        nextScope = None,
        displayedRowCount = 12
      )
    )
    assert(
      !EntryScopeRefreshPolicy.shouldClearRowsBeforeScopeRefresh(
        displayedScope = Some(Some("0x12345678")),
        nextScope = None,
        displayedRowCount = 0
      )
    )
  }

  test("defers all-entry rows while startup prewarm owns name hydration") {
    assert(
      EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
        scope = None,
        filterBySelectedMenu = false,
        patchSourceFilterActive = false,
        allEntryNamesReady = false,
        allEntrySnapshotReady = false,
        allEntryRowSearchFactsReady = true,
        candidateScopePresent = false,
        startupBackgroundComplete = false,
        backgroundPrewarmActive = true
      )
    )
  }

  test("does not defer all-entry rows behind cold startup prewarm when row-search facts are unavailable") {
    assert(
      !EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
        scope = None,
        filterBySelectedMenu = false,
        patchSourceFilterActive = false,
        allEntryNamesReady = false,
        allEntrySnapshotReady = false,
        allEntryRowSearchFactsReady = false,
        candidateScopePresent = false,
        startupBackgroundComplete = false,
        backgroundPrewarmActive = true
      )
    )
  }

  test("does not defer selected-menu rows") {
    assert(
      !EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
        scope = Some("0x12345678"),
        filterBySelectedMenu = true,
        patchSourceFilterActive = false,
        allEntryNamesReady = false,
        allEntrySnapshotReady = false,
        allEntryRowSearchFactsReady = true,
        candidateScopePresent = false,
        startupBackgroundComplete = false,
        backgroundPrewarmActive = true
      )
    )
  }

  test("does not defer once all-entry names are ready") {
    assert(
      !EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
        scope = None,
        filterBySelectedMenu = false,
        patchSourceFilterActive = false,
        allEntryNamesReady = true,
        allEntrySnapshotReady = false,
        allEntryRowSearchFactsReady = true,
        candidateScopePresent = false,
        startupBackgroundComplete = false,
        backgroundPrewarmActive = true
      )
    )
  }

  test("does not defer when persisted all-entry row snapshot can paint rows") {
    assert(
      !EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
        scope = None,
        filterBySelectedMenu = false,
        patchSourceFilterActive = false,
        allEntryNamesReady = false,
        allEntrySnapshotReady = true,
        allEntryRowSearchFactsReady = false,
        candidateScopePresent = false,
        startupBackgroundComplete = false,
        backgroundPrewarmActive = true
      )
    )
  }

  test("does not defer after startup background work completed") {
    assert(
      !EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
        scope = None,
        filterBySelectedMenu = false,
        patchSourceFilterActive = false,
        allEntryNamesReady = false,
        allEntrySnapshotReady = false,
        allEntryRowSearchFactsReady = true,
        candidateScopePresent = false,
        startupBackgroundComplete = true,
        backgroundPrewarmActive = true
      )
    )
  }

  test("does not defer when no background prewarm is active") {
    assert(
      !EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
        scope = None,
        filterBySelectedMenu = false,
        patchSourceFilterActive = false,
        allEntryNamesReady = false,
        allEntrySnapshotReady = false,
        allEntryRowSearchFactsReady = true,
        candidateScopePresent = false,
        startupBackgroundComplete = false,
        backgroundPrewarmActive = false
      )
    )
  }

  test("does not defer bounded all-entry candidate scopes behind broad startup prewarm") {
    assert(
      !EntryScopeRefreshPolicy.shouldDeferAllEntryRowsUntilStartupPrewarm(
        scope = None,
        filterBySelectedMenu = false,
        patchSourceFilterActive = false,
        allEntryNamesReady = false,
        allEntrySnapshotReady = false,
        allEntryRowSearchFactsReady = true,
        candidateScopePresent = true,
        startupBackgroundComplete = false,
        backgroundPrewarmActive = true
      )
    )
  }
end EntryScopeRefreshPolicySuite
