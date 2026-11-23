package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdits, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{EntryDisplayResolveOptions, MenuExportGeneratedTargetKey, MenuExportTargetKey}
import ch.jevans.sc4menu.model.Hex

private[ui] object PerformanceSelectedMenuScenario:
  def run(context: PerformanceScenarioContext, managedLoad: ManagedProjectLoad, parentId: Option[String]): Unit =
    import context.*
    val draft = scenarioDraft(managedLoad)
    val core = coreAnalysis()
    val resolvedParentId = parentId.flatMap(resolveParentId)
    val label = resolvedParentId.map(id => s"selected menu $id").getOrElse("all entries")
    val displayOptions =
      if resolvedParentId.isEmpty then options.allEntryDisplay.options
      else EntryDisplayResolveOptions.Full
    val progress = PerformanceScenarioProgress(label, options.printProgress)
    val displayStatsBefore = entryDisplayResourceCache.stats
    val analysis =
      recorder.time(s"$label target analysis", progress.details ++ displayStatsSince(displayStatsBefore)) {
        TargetAnalysisBuilder.buildTargetAnalysis(
          snapshot,
          resolvedParentId,
          draft,
          core,
          (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
          result => progress.accept(result.message),
          entryDisplayResourceCache = entryDisplayResourceCache,
          collectTgiLookupStats = true,
          entryDisplayOptions = displayOptions
        )
      }
    storeTargetAnalysis(PerformanceScenarioContext.TargetAnalysisCacheKey(resolvedParentId, draft, displayOptions), analysis)
    recorder.addSpans(analysis.phaseTimings)
    val managedOutputState = managedOutputUiState(managedLoad, draft)
    val rowInput =
      EntryTableRowsBuilder.Input(
        value = snapshot,
        scope = resolvedParentId,
        draft = draft,
        targetAnalysis = Some(analysis),
        resourceEdits = ManagedDisplayResourceEdits.fromProject(managedLoad.project),
        managedOutputState = managedOutputState,
        draftDisplayRows = Map.empty,
        searchText = options.entrySearch,
        filterEntriesBySelectedNode = resolvedParentId.nonEmpty,
        showRelatedFloraEntries = false,
        showOverriddenEntries = false,
        showBlockedEntries = false,
        parentLabel = parentLabel
      )
    val baseRows =
      recorder.time(s"$label base entry rows") {
        val cacheInput = baseRowCacheInput(rowInput)
        entryRowsBaseCache.cached(cacheInput).getOrElse {
          val built = EntryTableRowsBuilder.buildBaseRows(rowInput)
          entryRowsBaseCache.store(cacheInput, built)
          built
        }
      }
    val rows =
      recorder.time(s"$label search/filter rows") {
        EntryTableRowsBuilder.projectRows(baseRows, rowInput)
      }
    recorder.event(
      s"$label row result",
      "scopeRows" -> rows.menuScopeRows.size,
      "queryMatched" -> rows.queryMatchedCount,
      "displayed" -> rows.displayedRows.size,
      "managedSavedRows" -> rows.displayedRows.count(_.managedOutputState.contains(ManagedOutputResidueState.ManagedSaved)),
      "staleOutputRows" -> rows.displayedRows.count(_.staleManagedOutput),
      "diagnostics" -> analysis.diagnostics.size
    )
    if options.inspectRows then
      def rowDetails(row: EntryTableRow): Vector[(String, Any)] =
        Vector(
          "target" -> row.targetTgi.display,
          "label" -> row.displayLabel,
          "kind" -> row.itemKind.toString,
          "installed" -> row.installed.map(_.toString).getOrElse("unknown"),
          "overwritten" -> row.overwritten,
          "blocked" -> row.blocked,
          "blockedReason" -> row.blockedReason.map(_.toString).getOrElse(""),
          "sourcePath" -> row.sourcePath.map(_.toString).getOrElse(""),
          "exemplarSourcePath" -> row.exemplarSourcePath.map(_.toString).getOrElse(""),
          "patchFile" -> row.patchAssignment.flatMap(MenuEntryUiKeys.realPatchFile).map(_.toString).getOrElse("")
        )
      rows.displayedRows.take(20).zipWithIndex.foreach { case (row, index) =>
        recorder.event(
          s"$label inspected row ${index + 1}",
          rowDetails(row)*
        )
      }
      val hiddenRows = rows.menuScopeRows.filterNot(row => rows.displayedRows.exists(_ eq row))
      hiddenRows.take(30).zipWithIndex.foreach { case (row, index) =>
        recorder.event(
          s"$label hidden inspected row ${index + 1}",
          rowDetails(row)*
        )
      }
    val staleAssignments =
      rows.displayedRows
        .filter(_.staleManagedOutput)
        .flatMap(_.patchAssignment)
        .take(5)
    if staleAssignments.nonEmpty then
      staleAssignments.zipWithIndex.foreach { case (assignment, index) =>
        val sameTargetManaged =
          managedOutputState.managedEntryKeysForDiagnostics
            .collect {
              case key @ MenuExportGeneratedTargetKey.Relationship(targetKey)
                  if targetKey.target.exemplarTgi == assignment.targetTgi =>
                formatGeneratedTargetKey(key)
              case key @ MenuExportGeneratedTargetKey.ItemOrder(targetTgi) if targetTgi == assignment.targetTgi =>
                formatGeneratedTargetKey(key)
            }
            .take(6)
            .toVector
        recorder.event(
          s"$label stale row key ${index + 1}",
          "row" -> formatAssignmentKey(assignment),
          "rowKey" -> formatGeneratedTargetKey(MenuExportGeneratedTargetKey.forAssignment(assignment)),
          "managedSameTarget" -> sameTargetManaged.mkString(" | ")
        )
      }
    val cachedDisplayStatsBefore = entryDisplayResourceCache.stats
    val cachedAnalysis =
      recorder.time(s"$label cached target analysis rebuild", displayStatsSince(cachedDisplayStatsBefore)) {
        TargetAnalysisBuilder.buildTargetAnalysis(
          snapshot,
          resolvedParentId,
          draft,
          core,
          (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
          publishPartial = _ => (),
          entryDisplayResourceCache = entryDisplayResourceCache,
          collectTgiLookupStats = true,
          entryDisplayOptions = displayOptions
        )
      }
    recorder.addSpans(cachedAnalysis.phaseTimings)
    recorder.event(
      s"$label cached analysis result",
      "entries" -> cachedAnalysis.vanillaEntries.size,
      "diagnostics" -> cachedAnalysis.diagnostics.size
    )
    val cachedRows =
      recorder.time(s"$label cached search/filter rows") {
        EntryTableRowsBuilder.projectRows(baseRows, rowInput)
      }
    recorder.event(
      s"$label cached row result",
      "displayed" -> cachedRows.displayedRows.size,
      "queryMatched" -> cachedRows.queryMatchedCount
    )

  private def formatAssignmentKey(assignment: ch.jevans.sc4menu.menu.MenuEntryAssignment): String =
    s"parent=${assignment.parentId}; target=${assignment.targetTgi.display}; kind=${assignment.itemKind}; " +
      s"class=${assignment.buttonClass.map(Hex.u32).getOrElse("-")}; property=${Hex.u32(assignment.sourcePropertyId)}; " +
      s"patch=${assignment.patchTgi.display}; file=${assignment.patchFile}"

  private def formatGeneratedTargetKey(key: MenuExportGeneratedTargetKey): String =
    key match
      case MenuExportGeneratedTargetKey.Relationship(MenuExportTargetKey(entry, sourcePropertyId)) =>
        s"relationship target=${entry.target.exemplarTgi.display}; kind=${entry.itemKind}; " +
          s"class=${entry.buttonClass.map(Hex.u32).getOrElse("-")}; property=${Hex.u32(sourcePropertyId)}"
      case MenuExportGeneratedTargetKey.ItemOrder(targetTgi) =>
        s"order target=${targetTgi.display}"
