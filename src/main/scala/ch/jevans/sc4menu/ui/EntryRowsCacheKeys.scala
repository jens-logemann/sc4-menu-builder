package ch.jevans.sc4menu.ui

final case class EntryRowsCacheKeys(base: EntryRowsBaseCache.Input, projection: EntryRowsProjectionCache.Input)

object EntryRowsCacheKeys:
  /** Reuse captured values and identity-bearing references; do not evaluate display/managed-output providers. */
  def fromInput(input: EntryTableRowsBuilder.Input): EntryRowsCacheKeys =
    val base = EntryRowsBaseCache.Input(
      snapshotValue = input.value,
      scope = input.scope,
      draft = input.draft,
      targetAnalysis = input.targetAnalysis,
      resourceEdits = input.resourceEdits,
      managedOutputState = input.managedOutputState,
      draftDisplayRows = input.draftDisplayRows,
      showRelatedFloraEntries = input.showRelatedFloraEntries
    )
    val projection = EntryRowsProjectionCache.Input(
      base = base,
      searchText = input.searchText,
      filterEntriesBySelectedNode = input.filterEntriesBySelectedNode,
      showOverriddenEntries = input.showOverriddenEntries,
      showBlockedEntries = input.showBlockedEntries,
      showNotInstalledEntries = input.showNotInstalledEntries,
      showManagedOnly = input.showManagedOnly,
      showNeedsLocationReviewOnly = input.showNeedsLocationReviewOnly,
      sourcePackageFilter = input.sourcePackageFilter,
      locationReviewIndex = input.locationReviewIndex,
      menuRelationshipSignature = input.menuRelationships.signature,
      sourceAvailability = input.sourceAvailability
    )
    EntryRowsCacheKeys(base, projection)
