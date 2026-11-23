package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{EntryFilterPreferences, EntryScopePreferences}
import ch.jevans.sc4menu.menu.MenuEntryRef
import java.util.logging.Logger

final case class EntryScopeTableState(
    viewport: Option[TableViewportState[(String, MenuEntryRef)]],
    selection: Option[TableSelectionState[(String, MenuEntryRef)]]
)

trait EntryScopeHost:
  def searchText: String
  def setSearchText(text: String): Unit
  def captureTable(): EntryScopeTableState
  def stageRestoration(state: EntryScopeRuntimeState): Unit
  def updateScopeSwitch(): Unit
  def persist(filters: EntryFilterPreferences, search: String, scopes: EntryScopePreferences): Unit
  def refreshRows(selectFirst: Boolean): Unit
  def patchSourceActive: Boolean
  def entriesTabSelected: Boolean
  def showPatchSourceDisabled(): Unit

/** UI-confined scope state and ordered browsing transitions; row publication owns pending table restores. */
final class EntryScopeController(
    initialScope: EntryScope,
    preferences: EntryScopePreferences,
    host: EntryScopeHost,
    logger: Logger
):
  private var states = EntryScopeStateStore.fromPreferences(preferences)
  private var currentFilters = states.state(initialScope).filters
  private var previousOrdinaryScope: Option[EntryScope] = None
  private var restorationActive = false
  def restoring: Boolean = restorationActive

  def filters: EntryFilterPreferences = currentFilters
  def currentScope: EntryScope = EntryScope.fromFilterBySelectedMenu(currentFilters.filterBySelectedMenu)
  def state(scope: EntryScope): EntryScopeRuntimeState = states.state(scope)

  def resetPreferences(): Unit = states = EntryScopeStateStore.fromPreferences(EntryScopePreferences())

  def remember(captureTable: Boolean): Unit =
    val existing = states.state(currentScope)
    val search = host.searchText
    val table = if captureTable then host.captureTable() else EntryScopeTableState(existing.viewport, existing.selection)
    val captured = EntryScopeRuntimeState(search, filters, table.viewport, table.selection).normalizedFor(currentScope)
    states = states.updated(currentScope, captured)

  def persist(): Unit =
    if !restoring then host.persist(filters, host.searchText, states.preferences)

  def applyFilters(next: EntryFilterPreferences, persist: Boolean): Unit =
    if next == filters then
      host.updateScopeSwitch()
      return
    currentFilters = next
    if persist then
      remember(captureTable = false)
      this.persist()
      logger.info(
        s"Queued entry filter preference save; selectedMenu=${next.filterBySelectedMenu}; " +
          s"relatedFlora=${next.showRelatedFlora}; overridden=${next.showOverridden}; " +
          s"blocked=${next.showBlocked}; notInstalled=${next.showNotInstalled}; managedOnly=${next.showManagedOnly}; " +
          s"needsReview=${next.showNeedsLocationReviewOnly}"
      )
    host.updateScopeSwitch()

  def requestSwitch(scope: EntryScope): Unit =
    if host.patchSourceActive then
      host.updateScopeSwitch()
      host.showPatchSourceDisabled()
    else switchTo(scope)

  def toggle(): Unit =
    if !host.entriesTabSelected then return
    if host.patchSourceActive then
      host.showPatchSourceDisabled()
      return
    switchTo(if currentScope == EntryScope.ThisMenu then EntryScope.AllEntries else EntryScope.ThisMenu)

  def switchTo(scope: EntryScope): Unit =
    if currentScope == scope then
      host.updateScopeSwitch()
      return
    remember(captureTable = true)
    val nextState = restore(scope)
    remember(captureTable = false)
    persist()
    host.refreshRows(selectFirst = nextState.selection.isEmpty && nextState.viewport.isEmpty)

  def switchForTreeSelection(userInitiated: Boolean): Unit =
    if host.patchSourceActive || !host.entriesTabSelected || currentScope == EntryScope.ThisMenu || !userInitiated then return
    remember(captureTable = true)
    restore(EntryScope.ThisMenu)
    remember(captureTable = false)
    persist()

  def restore(scope: EntryScope): EntryScopeRuntimeState =
    val nextState = states.state(scope).normalizedFor(scope)
    withRestoration {
      applyFilters(nextState.filters, persist = false)
      host.setSearchText(nextState.searchText)
      host.stageRestoration(nextState)
    }
    nextState

  def withRestoration[A](body: => A): A =
    val previous = restoring
    restorationActive = true
    try body
    finally restorationActive = previous

  def rememberBeforePatchSource(): Unit =
    remember(captureTable = true)
    previousOrdinaryScope = Some(currentScope)

  def consumeScopeBeforePatchSource(fallback: => EntryScope): EntryScope =
    val scope = previousOrdinaryScope.getOrElse(fallback)
    previousOrdinaryScope = None
    scope
