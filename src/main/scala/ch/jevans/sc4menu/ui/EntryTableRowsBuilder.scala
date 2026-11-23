package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdit, ManagedEntryLocationReviewIndex}
import ch.jevans.sc4menu.menu.{
  DraftAssignmentState,
  DraftMenuAssignment,
  EntryDisplay,
  EntryDisplayKey,
  FloraEntryGrouper,
  FloraCycleIndex,
  FloraVanillaEntryState,
  MenuDisplayOrdering,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.util.{ParallelTasks, Parallelism}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.util.concurrent.CancellationException

object EntryTableRowsBuilder:
  private[ui] val ParallelRowThreshold = 2048

  final case class Input(
      value: MenuBuilderSnapshot,
      scope: Option[String],
      draft: MenuEditDraft,
      targetAnalysis: Option[TargetAnalysisResult],
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      managedOutputState: ManagedOutputUiState = ManagedOutputUiState.Empty,
      draftDisplayRows: Map[MenuEntryRef, EntryTableRow],
      searchText: String,
      filterEntriesBySelectedNode: Boolean,
      showRelatedFloraEntries: Boolean,
      showOverriddenEntries: Boolean,
      showBlockedEntries: Boolean,
      showNotInstalledEntries: Boolean = false,
      showManagedOnly: Boolean = false,
      showNeedsLocationReviewOnly: Boolean = false,
      sourcePackageFilter: Option[PatchSourceContentFilter] = None,
      locationReviewIndex: ManagedEntryLocationReviewIndex = ManagedEntryLocationReviewIndex.Empty,
      menuRelationships: EntryMenuRelationshipIndex = EntryMenuRelationshipIndex.Empty,
      sourceAvailability: PluginFileAvailability = PluginFileAvailability.Empty,
      parentLabel: String => String,
      cachedDisplayNames: Iterable[EntryDisplayKey] => Map[EntryDisplayKey, Option[String]] = _ => Map.empty,
      isCancelled: () => Boolean = () => false
  )

  final case class Result(
      menuScopeRows: Vector[EntryTableRow],
      displayedRows: Vector[EntryTableRow],
      filterCounts: EntryFilterCounts,
      activeFilterCount: Int,
      scopeLabel: String,
      queryMatchedCount: Int,
      availableCount: Int,
      baseRows: BaseRows
  )

  final case class BaseRows(
      menuScopeRows: Vector[EntryTableRow],
      relatedFloraHiddenRows: Int,
      scopeLabel: String
  )

  def build(input: Input): Result =
    projectRows(buildBaseRows(input), input)

  def buildBaseRows(input: Input): BaseRows =
    cancelIfRequested(input)
    val value = input.value
    val scope = input.scope
    val draft = input.draft
    val activeAnalysis = input.targetAnalysis.filter(_.parentId == scope)
    val nativeBuildingOrdering = activeAnalysis.map(_.nativeBuildingOrdering)
    val nativeFloraOrdering = activeAnalysis.map(_.nativeFloraOrdering)

    def nativeTieOrder(itemKind: PatchedItemKind, targetTgi: TgiKey): Option[Long] =
      nativeBuildingOrdering
        .flatMap(_.orderKey(itemKind, targetTgi))
        .orElse(nativeFloraOrdering.flatMap(_.orderKey(itemKind, targetTgi)))

    val floraCycles =
      EntryFloraCycleIndexSelector.forEntryRows(
        activeAnalysis.map(analysis => EntryFloraCycleAnalysis(analysis.floraCycleIndex, analysis.complete)),
        value.loadedMenuMetadata.map(_.floraCycleIndex).getOrElse(FloraCycleIndex.Empty)
      )
    val hiddenDraftAssignments =
      collapseHiddenFloraAssignments(draft.hiddenAssignmentsForScope(scope), floraCycles)
    val hiddenFloraCycles =
      hiddenFloraCycleLookup(hiddenDraftAssignments, floraCycles)
    def isHiddenByFloraCycle(
        parentId: String,
        itemKind: PatchedItemKind,
        targetTgi: TgiKey,
        buttonClass: Option[Int]
    ): Boolean =
      hiddenFloraCycles
        .get(parentId -> floraCycles.primaryFor(targetTgi).getOrElse(targetTgi))
        .exists(classes =>
          itemKind == PatchedItemKind.Flora &&
            floraCycles.primaryFor(targetTgi).nonEmpty &&
            classes.exists(hiddenClass => hiddenClass == buttonClass || hiddenClass.isEmpty || buttonClass.isEmpty)
        )

    val draftAssignments =
      draft.visibleAssignmentsForScope(scope)
        .filterNot(assignment =>
          isHiddenByFloraCycle(
            assignment.parentId,
            assignment.entry.itemKind,
            assignment.entry.targetTgi,
            assignment.entry.buttonClass
          )
        )
    val patchAssignments = draftAssignments.map(MenuEntryUiKeys.draftAssignmentToMenuAssignment)
    val draftAssignmentByKey =
      draftAssignments.map(assignment => (assignment.parentId, assignment.entry) -> assignment).toMap

    def effectiveItemOrder(targetTgi: TgiKey, sourceItemOrder: Option[Int]): Option[Int] =
      EntryEffectiveItemOrder(targetTgi, sourceItemOrder, value.assignmentIndex)

    val vanillaEntries = activeAnalysis.map(_.vanillaEntries) match
      case Some(index) =>
        val active =
          scope match
            case Some(id) => index.entriesForParent(id)
            case None     => index.entries
        val overwritten =
          scope match
            case Some(id) => index.overwrittenEntriesForParent(id)
            case None     => index.overwrittenEntries
        val blocked =
          scope match
            case Some(id) => index.blockedEntriesForParent(id)
            case None     => index.blockedEntries
        active.map(entry => (entry, false, false)) ++
          overwritten.map(entry => (entry, true, false)) ++
          blocked.map(entry => (entry, false, true))
      case None =>
        Vector.empty
    val visibleVanillaEntries =
      vanillaEntries.filterNot { case (entry, _, _) =>
        draft.hides(entry.parentId, MenuEntryUiKeys.entryRef(entry.itemKind, entry.targetTgi)) ||
          isHiddenByFloraCycle(entry.parentId, entry.itemKind, entry.targetTgi, None)
      }
    val cachedDisplayNameFacts =
      input.cachedDisplayNames(
        (
          patchAssignments.iterator.map(assignment => EntryDisplayKey(assignment.itemKind, assignment.targetTgi)) ++
            visibleVanillaEntries.iterator.map { case (entry, _, _) => EntryDisplayKey(entry.itemKind, entry.targetTgi) } ++
            hiddenDraftAssignments.iterator.map(hidden => EntryDisplayKey(hidden.entry.itemKind, hidden.entry.targetTgi))
        ).toVector.distinct
      )

    def cachedDisplayName(itemKind: PatchedItemKind, targetTgi: TgiKey): Option[String] =
      cachedDisplayNameFacts.get(EntryDisplayKey(itemKind, targetTgi)).flatten

    def fallbackRowLabel(fallbackRow: Option[EntryTableRow], targetTgi: TgiKey): Option[String] =
      fallbackRow
        .map(_.entryLabel)
        .filter(label => label.nonEmpty && label != targetTgi.display)

    def displayLabel(
        itemKind: PatchedItemKind,
        targetTgi: TgiKey,
        display: Option[EntryDisplay],
        fallbackRow: Option[EntryTableRow] = None
    ): String =
      display.flatMap(_.name)
        .orElse(fallbackRowLabel(fallbackRow, targetTgi))
        .orElse(cachedDisplayName(itemKind, targetTgi))
        .getOrElse(targetTgi.display)

    val vanillaGrouping =
      FloraEntryGrouper.vanillaEntries(
        visibleVanillaEntries.map { case (entry, overwritten, blocked) =>
          FloraVanillaEntryState(entry, overwritten, blocked)
        },
        floraCycles,
        expandRelated = input.showRelatedFloraEntries
      )
    cancelIfRequested(input)

    def isExpandedRelatedFloraMember(itemKind: PatchedItemKind, targetTgi: TgiKey): Boolean =
      input.showRelatedFloraEntries &&
        itemKind == PatchedItemKind.Flora &&
        floraCycles.primaryFor(targetTgi).exists(_ != targetTgi)

    val resourceEditLookup = EntryResourceEditLookup.from(input.resourceEdits)

    val vanillaRows =
      materializeRows(vanillaGrouping.rows, input) { grouped =>
        val FloraVanillaEntryState(entry, overwritten, blocked) = grouped.state
        val display = activeAnalysis.map(_.entryDisplays.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi)))
        val exemplarSourcePath = display.flatMap(_.sourcePath).orElse(Some(entry.sourceFile))
        val editability = EntryEditability.forDisplayedEntry(
          overwritten,
          blocked,
          isExpandedRelatedFloraMember(entry.itemKind, entry.targetTgi)
        )
        EntryTableRow.vanilla(
          entryLabel = displayLabel(entry.itemKind, entry.targetTgi, display),
          description = display.flatMap(_.description),
          icon = display.flatMap(_.icon),
          itemOrder = effectiveItemOrder(
            entry.targetTgi,
            display.flatMap(_.itemOrder).orElse(MenuDisplayOrdering.itemOrder(entry.displayProperties))
          ),
          installed = display.map(_.installed),
          sourceLoadOrder = display.flatMap(_.sourceLoadOrder),
          nativeTieOrder = nativeTieOrder(entry.itemKind, entry.targetTgi),
          plopCost = display.flatMap(_.plopCost).orElse(MenuDisplayOrdering.plopCost(entry.displayProperties)),
          worth = display.flatMap(_.worth).orElse(MenuDisplayOrdering.worth(entry.displayProperties)),
          catalogLotSize = display.flatMap(_.catalogLotSize),
          displayBinding = display.map(_.binding),
          menuLabel = input.parentLabel(entry.parentId),
          entry = entry,
          overwritten = overwritten,
          blocked = blocked,
          blockedReason = display.flatMap(_.blockedReason),
          manualDraftOrderHint = draft.orderHint(entry.parentId, MenuEntryUiKeys.entryRef(entry.itemKind, entry.targetTgi)),
          manualDraftOrderChanged = draft.orderChanged(entry.parentId, MenuEntryUiKeys.entryRef(entry.itemKind, entry.targetTgi)),
          relatedFloraTargets = grouped.relatedTargets,
          relatedFloraHiddenRows = grouped.hiddenRows,
          menuEditable = editability.editable,
          menuEditBlockReason = editability.reason,
          sourcePath = exemplarSourcePath,
          exemplarSourcePath = exemplarSourcePath,
          displayResourceEdit = resourceEditLookup.currentEditForTarget(entry.targetTgi),
          menuRelationship = input.menuRelationships.relationshipFor(MenuEntryUiKeys.entryRef(entry.itemKind, entry.targetTgi))
        )
      }
    cancelIfRequested(input)

    val patchGrouping =
      FloraEntryGrouper.patchAssignments(
        patchAssignments,
        floraCycles,
        expandRelated = input.showRelatedFloraEntries
      )
    val patchRows =
      materializeRows(patchGrouping.rows, input) { grouped =>
        val assignment = grouped.assignment
        val display = activeAnalysis.flatMap(analysis => displayForAssignment(analysis, assignment))
        val blocked = activeAnalysis.exists(_.complete) && display.exists(_.blocked)
        val exemplarSourcePath = display.flatMap(_.sourcePath)
        val editability = EntryEditability.forDisplayedEntry(
          overwritten = false,
          blocked = blocked,
          expandedRelatedFloraMember = isExpandedRelatedFloraMember(assignment.itemKind, assignment.targetTgi)
        )
        val ref = MenuEntryUiKeys.entryRef(assignment.itemKind, assignment.targetTgi, assignment.buttonClass)
        val draftAssignment =
          draftAssignmentByKey.getOrElse(
            (assignment.parentId, ref),
            DraftMenuAssignment(
              assignment.parentId,
              ref,
              DraftAssignmentState.Existing,
              Some(assignment.patchFile)
            )
          )
        val fallbackRow = input.draftDisplayRows.get(ref)
        EntryTableRow.draft(
          entryLabel = displayLabel(assignment.itemKind, assignment.targetTgi, display, fallbackRow),
          description = display.flatMap(_.description).orElse(fallbackRow.flatMap(_.description)),
          icon = display.flatMap(_.icon).orElse(fallbackRow.flatMap(_.icon)),
          itemOrder = effectiveItemOrder(
            assignment.targetTgi,
            display.flatMap(_.itemOrder).orElse(fallbackRow.flatMap(_.itemOrder))
          ),
          installed = display.map(_.installed).orElse(fallbackRow.flatMap(_.installed)),
          sourceLoadOrder = display.flatMap(_.sourceLoadOrder).orElse(fallbackRow.flatMap(_.sourceLoadOrder)),
          nativeTieOrder = nativeTieOrder(assignment.itemKind, assignment.targetTgi)
            .orElse(fallbackRow.flatMap(_.nativeTieOrder)),
          plopCost = display.flatMap(_.plopCost).orElse(fallbackRow.flatMap(_.plopCost)),
          worth = display.flatMap(_.worth).orElse(fallbackRow.flatMap(_.worth)),
          catalogLotSize = display.flatMap(_.catalogLotSize).orElse(fallbackRow.flatMap(_.catalogLotSize)),
          displayBinding = display.map(_.binding).orElse(fallbackRow.flatMap(_.displayBinding)),
          menuLabel = input.parentLabel(assignment.parentId),
          assignment = assignment,
          draftAssignment = draftAssignment,
          blocked = blocked,
          blockedReason = display.flatMap(_.blockedReason).orElse(fallbackRow.flatMap(_.blockedReason)),
          relatedFloraTargets = grouped.relatedTargets,
          relatedFloraHiddenRows = grouped.hiddenRows,
          menuEditable = editability.editable,
          menuEditBlockReason = editability.reason,
          sourcePath = exemplarSourcePath
            .orElse(fallbackRow.flatMap(_.sourcePath))
            .orElse(draftAssignment.sourcePatchFile)
            .orElse(MenuEntryUiKeys.realPatchFile(assignment)),
          exemplarSourcePath = exemplarSourcePath.orElse(fallbackRow.flatMap(_.exemplarSourcePath)),
          managedOutputState = input.managedOutputState.entryState(assignment, floraCycles),
          displayResourceEdit = resourceEditLookup.currentEditForTarget(assignment.targetTgi),
          menuRelationship = input.menuRelationships.relationshipFor(ref)
        )
      }
    cancelIfRequested(input)

    val visibleDraftKeys =
      (patchRows ++ vanillaRows).map(row => row.parentId -> MenuEntryUiKeys.entryRef(row)).toSet

    def fallbackHiddenRow(hidden: DraftMenuAssignment): Option[EntryTableRow] =
      input.draftDisplayRows.get(hidden.entry).orElse {
        val assignment = MenuEntryUiKeys.draftAssignmentToMenuAssignment(hidden)
        val display = activeAnalysis.flatMap(analysis => displayForAssignment(analysis, assignment))
        val cycle = Option.when(hidden.entry.itemKind == PatchedItemKind.Flora)(floraCycles.cycleFor(hidden.entry.targetTgi)).flatten
        Some(
          EntryTableRow.patch(
            entryLabel = displayLabel(hidden.entry.itemKind, hidden.entry.targetTgi, display),
            description = display.flatMap(_.description),
            icon = display.flatMap(_.icon),
            itemOrder = effectiveItemOrder(hidden.entry.targetTgi, display.flatMap(_.itemOrder)),
            installed = display.map(_.installed),
            sourceLoadOrder = display.flatMap(_.sourceLoadOrder),
            nativeTieOrder = nativeTieOrder(hidden.entry.itemKind, hidden.entry.targetTgi),
            plopCost = display.flatMap(_.plopCost),
            worth = display.flatMap(_.worth),
            catalogLotSize = display.flatMap(_.catalogLotSize),
            displayBinding = display.map(_.binding),
            menuLabel = input.parentLabel(hidden.parentId),
            assignment = assignment,
            blocked = activeAnalysis.exists(_.complete) && display.exists(_.blocked),
            blockedReason = display.flatMap(_.blockedReason),
            relatedFloraTargets = cycle.map(_.relatedTo(hidden.entry.targetTgi)).getOrElse(Vector.empty),
            relatedFloraHiddenRows = cycle.map(cycle => (cycle.members.size - 1).max(0)).getOrElse(0),
            menuEditable = EntryEditability.draftSourcePlaceholder.editable,
            menuEditBlockReason = EntryEditability.draftSourcePlaceholder.reason,
            sourcePath = display.flatMap(_.sourcePath).orElse(hidden.sourcePatchFile),
            exemplarSourcePath = display.flatMap(_.sourcePath),
            managedOutputState = input.managedOutputState.entryState(assignment, floraCycles),
            displayResourceEdit = resourceEditLookup.currentEditForTarget(hidden.entry.targetTgi),
            menuRelationship = input.menuRelationships.relationshipFor(hidden.entry)
          )
        )
      }

    val hiddenDraftRows =
      hiddenDraftAssignments
        .filterNot(hidden => visibleDraftKeys.contains(hidden.parentId -> hidden.entry))
        .flatMap { hidden =>
          fallbackHiddenRow(hidden).map { fallback =>
            fallback.copy(
              parentId = hidden.parentId,
              menuLabel = input.parentLabel(hidden.parentId),
              sourceLabel = draftSourceLabel(fallback, hidden.state),
              draftAssignment = Some(hidden),
              manualDraftOrderHint = None,
              manualDraftOrderChanged = false,
              draftSourcePlaceholder = true,
              menuEditable = EntryEditability.draftSourcePlaceholder.editable,
              menuEditBlockReason = EntryEditability.draftSourcePlaceholder.reason,
              menuRelationship = input.menuRelationships.relationshipFor(hidden.entry),
              displayResourceEdit = resourceEditLookup.currentEditForTarget(hidden.entry.targetTgi)
            )
          }
        }

    val allRows = patchRows ++ vanillaRows ++ hiddenDraftRows
    cancelIfRequested(input)
    BaseRows(
      menuScopeRows = allRows,
      relatedFloraHiddenRows = patchGrouping.hiddenRows + vanillaGrouping.hiddenRows + hiddenDraftRows.map(_.relatedFloraHiddenRows).sum,
      scopeLabel = input.scope.map(input.parentLabel).getOrElse(I18n.text("entries.scope.allEntries"))
    )

  def projectRows(baseRows: BaseRows, input: Input): Result =
    cancelIfRequested(input)
    val query = SearchTextQuery.fromUserInput(input.searchText)
    val relationshipRows =
      baseRows.menuScopeRows.map(row =>
        row.copy(menuRelationship = input.menuRelationships.relationshipFor(MenuEntryUiKeys.entryRef(row)))
      )
    val availableRows =
      relationshipRows.map(input.sourceAvailability.applyToRow)
    val reviewedRows =
      availableRows.map { row =>
        val state =
          if !row.locationReviewRelevant ||
            row.autoReviewedDraftPlacement ||
            EntryLocationReviewTargets.isReviewed(row, input.locationReviewIndex)
          then EntryLocationReviewState.Reviewed
          else EntryLocationReviewState.NeedsReview
        row.copy(locationReviewState = state)
      }
    val sourceScopedRows =
      reviewedRows
        .filter(row =>
          input.sourcePackageFilter.forall(filter =>
            row.patchAssignment.flatMap(MenuEntryUiKeys.realPatchFile).exists(filter.matchesPatchFile)
          )
        )
    val queryMatchedRows =
      sourceScopedRows
        .filter(row => query.matchesNormalized(row.searchText))
        .sortBy(row => (row.draftOrderHint.getOrElse(Int.MaxValue), row.menuSortKey))
    def locationReviewed(row: EntryTableRow): Boolean =
      !row.locationReviewRelevant || row.locationReviewState != EntryLocationReviewState.NeedsReview
    def needsLocationReview(row: EntryTableRow): Boolean =
      !locationReviewed(row)
    def passesOverriddenFilter(row: EntryTableRow): Boolean =
      !row.overwritten || input.showOverriddenEntries
    def passesBlockedFilter(row: EntryTableRow): Boolean =
      !row.blocked || input.showBlockedEntries
    def isNotInstalled(row: EntryTableRow): Boolean =
      row.installed.contains(false)
    def passesNotInstalledFilter(row: EntryTableRow): Boolean =
      !isNotInstalled(row) || input.showNotInstalledEntries
    def passesManagedFilter(row: EntryTableRow): Boolean =
      !input.showManagedOnly || row.hasManagedState
    def passesNeedsLocationReviewFilter(row: EntryTableRow): Boolean =
      !input.showNeedsLocationReviewOnly || needsLocationReview(row)
    def passesFiltersExcept(row: EntryTableRow, kind: EntryFilterKind): Boolean =
      (kind == EntryFilterKind.Overridden || passesOverriddenFilter(row)) &&
        (kind == EntryFilterKind.Blocked || passesBlockedFilter(row)) &&
        (kind == EntryFilterKind.NotInstalled || passesNotInstalledFilter(row)) &&
        (kind == EntryFilterKind.Managed || passesManagedFilter(row)) &&
        (kind == EntryFilterKind.NeedsLocationReview || passesNeedsLocationReviewFilter(row))
    val filterCounts = EntryFilterCounts(
      relatedFlora =
        if input.showRelatedFloraEntries then 0
        else queryMatchedRows.filter(row => passesFiltersExcept(row, EntryFilterKind.RelatedFlora)).map(_.relatedFloraHiddenRows).sum,
      overridden = queryMatchedRows.count(row => row.overwritten && passesFiltersExcept(row, EntryFilterKind.Overridden)),
      blocked = queryMatchedRows.count(row => row.blocked && passesFiltersExcept(row, EntryFilterKind.Blocked)),
      notInstalled = queryMatchedRows.count(row => isNotInstalled(row) && passesFiltersExcept(row, EntryFilterKind.NotInstalled)),
      managed = queryMatchedRows.count(row => row.hasManagedState && passesFiltersExcept(row, EntryFilterKind.Managed)),
      needsLocationReview = queryMatchedRows.count(row => needsLocationReview(row) && passesFiltersExcept(row, EntryFilterKind.NeedsLocationReview))
    )
    val filteredRows =
      queryMatchedRows.filter(row =>
        passesOverriddenFilter(row) &&
          passesBlockedFilter(row) &&
          passesNotInstalledFilter(row) &&
          passesManagedFilter(row) &&
          passesNeedsLocationReviewFilter(row)
      )
    val activeRowsBeforeSearch =
      sourceScopedRows.filter(row =>
        passesOverriddenFilter(row) &&
          passesBlockedFilter(row) &&
          passesNotInstalledFilter(row) &&
          passesManagedFilter(row) &&
          passesNeedsLocationReviewFilter(row)
      )
    val hiddenRelatedFloraBeforeSearch =
      if input.showRelatedFloraEntries then 0
      else activeRowsBeforeSearch.map(_.relatedFloraHiddenRows).sum

    Result(
      menuScopeRows = reviewedRows,
      displayedRows = filteredRows.take(1000),
      filterCounts = filterCounts,
      activeFilterCount =
        FilterBadgeSupport.selected(
          input.showRelatedFloraEntries,
          input.showOverriddenEntries,
          input.showBlockedEntries,
          input.showNotInstalledEntries,
          input.showManagedOnly,
          input.showNeedsLocationReviewOnly,
          input.sourcePackageFilter.nonEmpty
        ),
      scopeLabel = input.sourcePackageFilter.map(filter => I18n.text("entries.scope.patchSource", filter.label)).getOrElse(baseRows.scopeLabel),
      queryMatchedCount = queryMatchedRows.size,
      availableCount = activeRowsBeforeSearch.size + hiddenRelatedFloraBeforeSearch,
      baseRows = baseRows
    )

  private def cancelIfRequested(input: Input): Unit =
    if input.isCancelled() then throw new CancellationException("Entry table row build cancelled")

  private def materializeRows[A](items: Vector[A], input: Input)(build: A => EntryTableRow): Vector[EntryTableRow] =
    if items.size < ParallelRowThreshold then
      items.map { item =>
        cancelIfRequested(input)
        build(item)
      }
    else
      ParallelTasks.mapOrdered(items, Parallelism.defaultCpuParallelism) { item =>
        cancelIfRequested(input)
        build(item)
      }

  private def displayForAssignment(analysis: TargetAnalysisResult, assignment: MenuEntryAssignment): Option[EntryDisplay] =
    val key = EntryDisplayKey(assignment.itemKind, assignment.targetTgi)
    analysis.entryDisplays.displaysByKey.get(key).orElse {
      Option.when(analysis.complete)(analysis.entryDisplays.displayForKey(key))
    }

  private def draftSourceLabel(row: EntryTableRow, state: DraftAssignmentState): String =
    val stateLabel = state match
      case DraftAssignmentState.Moved   => "draft move"
      case DraftAssignmentState.Removed => "draft remove"
      case other                        => other.toString
    s"${EntryTableRow.stripDraftOrderTag(row.sourceLabel)} ($stateLabel)"

  private def collapseHiddenFloraAssignments(
      assignments: Vector[DraftMenuAssignment],
      floraCycles: FloraCycleIndex
  ): Vector[DraftMenuAssignment] =
    if floraCycles.cyclesByPrimary.isEmpty then assignments
    else
      val collapsed = scala.collection.mutable.LinkedHashMap.empty[(String, MenuEntryRef), DraftMenuAssignment]
      assignments.foreach { assignment =>
        val normalized =
          normalizedHiddenFloraAssignment(assignment, floraCycles).getOrElse(assignment)
        collapsed.getOrElseUpdate(normalized.parentId -> normalized.entry, normalized)
      }
      collapsed.valuesIterator.toVector

  private def normalizedHiddenFloraAssignment(
      assignment: DraftMenuAssignment,
      floraCycles: FloraCycleIndex
  ): Option[DraftMenuAssignment] =
    Option.when(assignment.entry.itemKind == PatchedItemKind.Flora) {
      floraCycles.primaryFor(assignment.entry.targetTgi).map { primary =>
        assignment.copy(entry = assignment.entry.copy(target = PatchTargetReference(primary.gid, primary.iid)))
      }
    }.flatten

  private def hiddenFloraCycleLookup(
      assignments: Vector[DraftMenuAssignment],
      floraCycles: FloraCycleIndex
  ): Map[(String, TgiKey), Set[Option[Int]]] =
    assignments
      .filter(_.entry.itemKind == PatchedItemKind.Flora)
      .flatMap(assignment =>
        floraCycles.primaryFor(assignment.entry.targetTgi).map(primary =>
          (assignment.parentId -> primary) -> assignment.entry.buttonClass
        )
      )
      .groupMap(_._1)(_._2)
      .view
      .mapValues(_.toSet)
      .toMap

  private enum EntryFilterKind:
    case RelatedFlora, Overridden, Blocked, NotInstalled, Managed, NeedsLocationReview
