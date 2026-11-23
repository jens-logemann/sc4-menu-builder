package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{EntryFilterPreferences, EntryScopeContextPreferences, EntryScopePreferences}
import ch.jevans.sc4menu.ui.{EntryScope, EntryScopeRuntimeState, EntryScopeStateStore}

class EntryScopeStateStoreSuite extends munit.FunSuite:
  test("defaults all-entry scope to location review workflow") {
    val store = EntryScopeStateStore.fromPreferences(EntryScopePreferences())

    assertEquals(store.state(EntryScope.ThisMenu).filters.filterBySelectedMenu, true)
    assertEquals(store.state(EntryScope.ThisMenu).filters.showNeedsLocationReviewOnly, false)
    assertEquals(store.state(EntryScope.AllEntries).filters.filterBySelectedMenu, false)
    assertEquals(store.state(EntryScope.AllEntries).filters.showNeedsLocationReviewOnly, true)
  }

  test("normalizes stored filters to the owning scope") {
    val store =
      EntryScopeStateStore.fromPreferences(
        EntryScopePreferences(
          thisMenu = EntryScopeContextPreferences(
            searchText = "parks",
            filters = EntryFilterPreferences.Default.copy(filterBySelectedMenu = false, showRelatedFlora = true)
          ),
          allEntries = EntryScopeContextPreferences(
            searchText = "all parks",
            filters = EntryFilterPreferences.Default.copy(filterBySelectedMenu = true, showManagedOnly = true)
          )
        )
      )

    assertEquals(store.state(EntryScope.ThisMenu).filters.filterBySelectedMenu, true)
    assertEquals(store.state(EntryScope.ThisMenu).filters.showRelatedFlora, true)
    assertEquals(store.state(EntryScope.AllEntries).filters.filterBySelectedMenu, false)
    assertEquals(store.state(EntryScope.AllEntries).filters.showManagedOnly, true)
  }

  test("exports preferences for both scopes") {
    val store =
      EntryScopeStateStore.fromPreferences(EntryScopePreferences())
        .updated(
          EntryScope.ThisMenu,
          EntryScopeRuntimeState(
            searchText = "seasonal",
            filters = EntryFilterPreferences.Default.copy(filterBySelectedMenu = true, showBlocked = true)
          )
        )
        .updated(
          EntryScope.AllEntries,
          EntryScopeRuntimeState(
            searchText = "all",
            filters = EntryFilterPreferences.Default.copy(filterBySelectedMenu = false, showNotInstalled = true)
          )
        )

    val preferences = store.preferences

    assertEquals(preferences.thisMenu.searchText, "seasonal")
    assertEquals(preferences.thisMenu.filters.filterBySelectedMenu, true)
    assertEquals(preferences.thisMenu.filters.showBlocked, true)
    assertEquals(preferences.allEntries.searchText, "all")
    assertEquals(preferences.allEntries.filters.filterBySelectedMenu, false)
    assertEquals(preferences.allEntries.filters.showNotInstalled, true)
  }
end EntryScopeStateStoreSuite
