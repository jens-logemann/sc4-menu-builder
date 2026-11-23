package ch.jevans.sc4menu.ui

object EntryScopeRefreshPolicy:
  def shouldClearRowsBeforeScopeRefresh(
      displayedScope: Option[Option[String]],
      nextScope: Option[String],
      displayedRowCount: Int
  ): Boolean =
    displayedRowCount > 0 && displayedScope.exists(_ != nextScope)

  def shouldDeferAllEntryRowsUntilStartupPrewarm(
      scope: Option[String],
      filterBySelectedMenu: Boolean,
      patchSourceFilterActive: Boolean,
      allEntryNamesReady: Boolean,
      allEntrySnapshotReady: Boolean,
      allEntryRowSearchFactsReady: Boolean,
      candidateScopePresent: Boolean,
      startupBackgroundComplete: Boolean,
      backgroundPrewarmActive: Boolean
  ): Boolean =
    scope.isEmpty &&
      !filterBySelectedMenu &&
      !patchSourceFilterActive &&
      !candidateScopePresent &&
      !allEntryNamesReady &&
      !allEntrySnapshotReady &&
      allEntryRowSearchFactsReady &&
      !startupBackgroundComplete &&
      backgroundPrewarmActive
