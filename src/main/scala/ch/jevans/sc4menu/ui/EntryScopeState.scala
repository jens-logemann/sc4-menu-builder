package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{EntryFilterPreferences, EntryScopeContextPreferences, EntryScopePreferences}
import ch.jevans.sc4menu.menu.MenuEntryRef

final case class EntryScopeRuntimeState(
    searchText: String,
    filters: EntryFilterPreferences,
    viewport: Option[TableViewportState[(String, MenuEntryRef)]] = None,
    selection: Option[TableSelectionState[(String, MenuEntryRef)]] = None
):
  def normalizedFor(scope: EntryScope): EntryScopeRuntimeState =
    copy(filters = filters.copy(filterBySelectedMenu = scope.filterBySelectedMenu))

  def toPreferences(scope: EntryScope): EntryScopeContextPreferences =
    EntryScopeContextPreferences(searchText, filters.copy(filterBySelectedMenu = scope.filterBySelectedMenu))

object EntryScopeRuntimeState:
  def fromPreferences(scope: EntryScope, context: EntryScopeContextPreferences): EntryScopeRuntimeState =
    EntryScopeRuntimeState(
      searchText = context.searchText,
      filters = context.filters.copy(filterBySelectedMenu = scope.filterBySelectedMenu)
    )

final case class EntryScopeStateStore private (states: Map[EntryScope, EntryScopeRuntimeState]):
  def state(scope: EntryScope): EntryScopeRuntimeState =
    states.getOrElse(scope, EntryScopeStateStore.defaultState(scope))

  def updated(scope: EntryScope, state: EntryScopeRuntimeState): EntryScopeStateStore =
    copy(states = states.updated(scope, state.normalizedFor(scope)))

  def preferences: EntryScopePreferences =
    EntryScopePreferences(
      thisMenu = state(EntryScope.ThisMenu).toPreferences(EntryScope.ThisMenu),
      allEntries = state(EntryScope.AllEntries).toPreferences(EntryScope.AllEntries)
    )

object EntryScopeStateStore:
  def fromPreferences(preferences: EntryScopePreferences): EntryScopeStateStore =
    EntryScopeStateStore(
      Map(
        EntryScope.ThisMenu -> EntryScopeRuntimeState.fromPreferences(EntryScope.ThisMenu, preferences.thisMenu),
        EntryScope.AllEntries -> EntryScopeRuntimeState.fromPreferences(EntryScope.AllEntries, preferences.allEntries)
      )
    )

  def defaultState(scope: EntryScope): EntryScopeRuntimeState =
    val filters =
      scope match
        case EntryScope.ThisMenu   => EntryFilterPreferences.defaultForEntryScope(filterBySelectedMenu = true)
        case EntryScope.AllEntries => EntryFilterPreferences.defaultForEntryScope(filterBySelectedMenu = false)
    EntryScopeRuntimeState(searchText = "", filters = filters)
