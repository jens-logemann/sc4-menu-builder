package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedEntryLocationReviewIndex

final class EntryRowsProjectionCache(maxEntries: Int = 4):
  private var states: Vector[EntryRowsProjectionCache.State] = Vector.empty

  def cached(input: EntryRowsProjectionCache.Input): Option[EntryTableRowsBuilder.Result] =
    states.find(_.matches(input)).map(_.result)

  def store(input: EntryRowsProjectionCache.Input, result: EntryTableRowsBuilder.Result): Unit =
    val state = EntryRowsProjectionCache.State(input, result)
    states = (state +: states.filterNot(_.matches(input))).take(maxEntries.max(1))

  def invalidate(): Unit =
    states = Vector.empty

object EntryRowsProjectionCache:
  final case class Input(
      base: EntryRowsBaseCache.Input,
      searchText: String,
      filterEntriesBySelectedNode: Boolean,
      showOverriddenEntries: Boolean,
      showBlockedEntries: Boolean,
      showNotInstalledEntries: Boolean,
      showManagedOnly: Boolean,
      showNeedsLocationReviewOnly: Boolean,
      sourcePackageFilter: Option[PatchSourceContentFilter],
      locationReviewIndex: ManagedEntryLocationReviewIndex,
      menuRelationshipSignature: Int = EntryMenuRelationshipIndex.Empty.signature,
      sourceAvailability: PluginFileAvailability = PluginFileAvailability.Empty
  )

  private final case class State(input: Input, result: EntryTableRowsBuilder.Result):
    def matches(next: Input): Boolean =
      EntryRowsBaseCache.matches(input.base, next.base) &&
        input.searchText == next.searchText &&
        input.filterEntriesBySelectedNode == next.filterEntriesBySelectedNode &&
        input.showOverriddenEntries == next.showOverriddenEntries &&
        input.showBlockedEntries == next.showBlockedEntries &&
        input.showNotInstalledEntries == next.showNotInstalledEntries &&
        input.showManagedOnly == next.showManagedOnly &&
        input.showNeedsLocationReviewOnly == next.showNeedsLocationReviewOnly &&
        input.sourcePackageFilter == next.sourcePackageFilter &&
        input.locationReviewIndex == next.locationReviewIndex &&
        input.menuRelationshipSignature == next.menuRelationshipSignature &&
        input.sourceAvailability == next.sourceAvailability
