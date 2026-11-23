package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.DisplaySnapshotRequest
import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdits, ManagedGeneratedMenuButtons, ManagedMenuProject, ManagedProjectHealth, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{CatalogLotBindingIndex, DraftChangeImpact, EntryDisplayResolveOptions, MenuButtonDraftIndex, MenuButtonExportPlan, MenuExportPlan, MenuTreeEntrySummaryDelta}
import ch.jevans.sc4menu.perf.PerformanceSpan
import java.time.Instant
import PerformanceScenarioReporting.filterLabel

private[ui] object PerformanceDraftMoveScenario:
  def run(context: PerformanceScenarioContext, managedLoad: ManagedProjectLoad): Unit =
    import context.*
    val baseDraft = previewDraft(managedLoad)
    val resourceEdits = ManagedDisplayResourceEdits.fromProject(managedLoad.project)
    val core = coreAnalysis()
    val sourceProgress = PerformanceScenarioProgress("draft move source", options.printProgress)
    val sourceDisplayStatsBefore = entryDisplayResourceCache.stats
    val sourceCacheKey = PerformanceScenarioContext.TargetAnalysisCacheKey(None, baseDraft, EntryDisplayResolveOptions.TextOnly)
    val (sourceAnalysis, sourceAnalysisFromCache) =
      cachedTargetAnalysis(sourceCacheKey) match
        case Some(cached) =>
          val analysis = recorder.time("draft move source target analysis", Vector("cache" -> "Hit")) {
            cached
          }
          analysis -> true
        case None =>
          val analysis = recorder.time("draft move source target analysis", sourceProgress.details ++ displayStatsSince(sourceDisplayStatsBefore)) {
            val built =
              TargetAnalysisBuilder.buildTargetAnalysis(
                snapshot,
                None,
                baseDraft,
                core,
                (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
                result => sourceProgress.accept(result.message),
                entryDisplayResourceCache = entryDisplayResourceCache,
                collectTgiLookupStats = true,
                entryDisplayOptions = EntryDisplayResolveOptions.TextOnly
              )
            storeTargetAnalysis(sourceCacheKey, built)
            built
          }
          analysis -> false
    if !sourceAnalysisFromCache then recorder.addSpans(sourceAnalysis.phaseTimings)
    val sourceRowInput =
      EntryTableRowsBuilder.Input(
        value = snapshot,
        scope = None,
        draft = baseDraft,
        targetAnalysis = Some(sourceAnalysis),
        resourceEdits = resourceEdits,
        draftDisplayRows = Map.empty,
        searchText = options.draftMoveSearch,
        filterEntriesBySelectedNode = false,
        showRelatedFloraEntries = false,
        showOverriddenEntries = false,
        showBlockedEntries = false,
        parentLabel = parentLabel
      )
    val sourceBaseRows =
      recorder.time("draft move source base rows") {
        val cacheInput = baseRowCacheInput(sourceRowInput)
        entryRowsBaseCache.cached(cacheInput).getOrElse {
          val built = EntryTableRowsBuilder.buildBaseRows(sourceRowInput)
          entryRowsBaseCache.store(cacheInput, built)
          built
        }
      }
    val sourceRows =
      recorder.time("draft move source search/filter rows") {
        EntryTableRowsBuilder.projectRows(sourceBaseRows, sourceRowInput)
      }
    val targetParentId = resolveParentId(options.draftMoveTargetParentId).getOrElse(options.draftMoveTargetParentId)
    val candidate =
      sourceRows.displayedRows.find(row => row.menuEditable && row.parentId != targetParentId)
    candidate match
      case None =>
        recorder.event(
          "draft move skipped",
          "search" -> options.draftMoveSearch,
          "targetParent" -> targetParentId,
          "displayedRows" -> sourceRows.displayedRows.size
        )
      case Some(row) =>
        val entry = MenuEntryUiKeys.entryRef(row)
        val movedDraft =
          recorder.time("draft move apply") {
            baseDraft.move(row.parentId, targetParentId, entry)
          }
        val appendedOperations = movedDraft.operations.drop(baseDraft.operations.size)
        val impact = DraftChangeImpact.combine(appendedOperations)
        val invalidation =
          recorder.time("draft move analysis invalidation") {
            DraftAnalysisInvalidation.forDraftChange(baseDraft, movedDraft, impact)
          }
        recorder.event(
          "draft move candidate",
          "entry" -> row.displayLabel,
          "sourceParent" -> parentLabel(row.parentId),
          "targetParent" -> parentLabel(targetParentId),
          "impactParents" -> impact.parentIds.size,
          "invalidation" -> invalidation.toString
        )

        val currentProgress = PerformanceScenarioProgress("draft move current parent", options.printProgress)
        val currentDisplayStatsBefore = entryDisplayResourceCache.stats
        val currentAnalysis =
          recorder.time(
            "draft move current parent target analysis",
            currentProgress.details ++ displayStatsSince(currentDisplayStatsBefore)
          ) {
            TargetAnalysisBuilder.buildTargetAnalysis(
              snapshot,
              Some(row.parentId),
              movedDraft,
              core,
              (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
              result => currentProgress.accept(result.message),
              entryDisplayResourceCache = entryDisplayResourceCache,
              collectTgiLookupStats = true
            )
          }
        recorder.addSpans(currentAnalysis.phaseTimings)
        val currentRows =
          recorder.time("draft move current parent entry rows") {
            EntryTableRowsBuilder.build(
              EntryTableRowsBuilder.Input(
                value = snapshot,
                scope = Some(row.parentId),
                draft = movedDraft,
                targetAnalysis = Some(currentAnalysis),
                resourceEdits = resourceEdits,
                draftDisplayRows = Map(entry -> row),
                searchText = options.entrySearch,
                filterEntriesBySelectedNode = true,
                showRelatedFloraEntries = false,
                showOverriddenEntries = false,
                showBlockedEntries = false,
                parentLabel = parentLabel
              )
            )
          }
        recorder.event(
          "draft move current row result",
          "displayed" -> currentRows.displayedRows.size,
          "queryMatched" -> currentRows.queryMatchedCount
        )

        val treeProgress = PerformanceScenarioProgress("draft move tree filters", options.printProgress)
        var baseTreeSummarySpans = Vector.empty[PerformanceSpan]
        val baseSummary =
          recorder.time("draft move base tree summary", treeProgress.details) {
            val pluginForBaseSummary =
              pluginAnalysis(displaySnapshotRequest = TargetAnalysisBuilder.treeSummaryDisplaySnapshotRequest(baseDraft))
            val built =
              TargetAnalysisBuilder.buildTreeEntrySummaryWithTimings(snapshot, baseDraft, core, pluginForBaseSummary, treeProgress.accept)
            baseTreeSummarySpans = built.phaseTimings
            built.summary
          }
        recorder.addSpans(baseTreeSummarySpans)
        val deltaRequest = DisplaySnapshotRequest.targeted(MenuTreeEntrySummaryDelta.entryTgisForInstalledLookup(appendedOperations))
        val pluginForTreeDelta = pluginAnalysis(displaySnapshotRequest = deltaRequest)
        val deltaSummary =
          recorder.time("draft move tree summary delta") {
            MenuTreeEntrySummaryDelta
              .applyOperations(
                baseSummary,
                appendedOperations,
                entry =>
                  pluginForTreeDelta.tgiIndex.occurrences(entry.targetTgi).nonEmpty &&
                    !pluginForTreeDelta.displaySnapshotsByTgi.get(entry.targetTgi).exists(snapshot =>
                      pluginForTreeDelta.lotBindingIndex.blocks(
                        entry.itemKind,
                        entry.targetTgi,
                        CatalogLotBindingIndex.lotResourceKeys(snapshot)
                      )
                    )
              )
              .getOrElse(baseSummary)
          }
        val buttonDraftIndex =
          recorder.time("draft move button draft index for tree") {
            MenuButtonDraftIndex.fromDraft(snapshot.topology, movedDraft, generatedLocatedButtons(managedLoad))
          }
        val treeResult =
          recorder.time(
            "draft move tree model with delta summary",
            Vector("filters" -> filterLabel(snapshot.config.treeFilters))
          ) {
            MenuTreeModelBuilder.build(
              MenuTreeModelBuilder.Input(
                value = snapshot,
                filters = snapshot.config.treeFilters,
                entrySummary = Some(deltaSummary),
                query = SearchTextQuery.fromUserInput(options.treeSearch),
                buttonLabels = buttonLabels(),
                buttonChildrenByParentId = buttonDraftIndex.childrenByParentId
              )
            )
          }
        recorder.event(
          "draft move tree result",
          "visibleMenus" -> treeResult.visibleCount,
          "totalMenus" -> treeResult.totalCount,
          "deltaParents" -> deltaSummary.countsByParentId.size
        )

        val plan =
          recorder.time("draft move entry export plan") {
            MenuExportPlan.fromDraft(movedDraft, snapshot.menuExportBaseState)
          }
        val buttonPlan =
          recorder.time("draft move button export plan") {
            MenuButtonExportPlan.fromDraft(snapshot.topology, movedDraft, generatedLocatedButtons(managedLoad))
          }
        val unmanagedBase =
          recorder.time("draft move unmanaged baseline") {
            ch.jevans.sc4menu.managed.ManagedOutputBaseline.unmanagedAssignmentIndex(
              snapshot.submenuFacts,
              Some(managedLoad.project),
              snapshot.config.outputFolder,
              snapshot.config.pluginsFolder
            )
          }
        val health =
          if options.draftMoveDeepHealth then
            val pluginForHealth = pluginAnalysis()
            recorder.time("draft move managed output health") {
              ManagedProjectHealth.evaluate(
                Some(managedLoad),
                snapshot.assignmentIndex,
                plan,
                snapshot.config.outputFolder,
                snapshot.config.pluginsFolder,
                floraCycleIndex = Some(pluginForHealth.floraCycleIndex),
                resourceIndex = Some(pluginForHealth.tgiIndex),
                buttonPlan = buttonPlan,
                aliasSourceIndex = snapshot.loadedCombinedTgiLookup.orElse(Some(pluginForHealth.tgiIndex))
              )
            }
          else
            recorder.time("draft move preview health") {
              ManagedProjectHealth.evaluatePreviewOnly(
                Some(managedLoad),
                plan,
                snapshot.config.outputFolder,
                buttonPlan
              )
            }
        recorder.addSpans(health.timings)
        val previewCache = new ExportPreviewRefreshCache
        val (previewDraftForExport, previewChangeCount) =
          recorder.time("draft move managed preview draft merge") {
            previewCache.previewDraft(snapshot, movedDraft, Some(managedLoad), replaceCurrentSession = true) {
              val project =
                ManagedMenuProject.replaceSessionDraft(
                  managedLoad.project.projectId,
                  Some(managedLoad.project),
                  movedDraft,
                  sessionId = "performance-preview",
                  timestamp = Instant.EPOCH
                )
              project.toDraft(snapshot.assignmentIndex) -> project.changes.count(_.enabled)
            }
          }
        recorder.time("draft move managed preview draft cache hit") {
          previewCache.previewDraft(snapshot, movedDraft, Some(managedLoad), replaceCurrentSession = true) {
            throw IllegalStateException("preview draft cache missed identical draft-move input")
          }
        }
        val labelRows = (sourceRows.menuScopeRows ++ currentRows.menuScopeRows).map(row => MenuEntryUiKeys.entryRef(row) -> row.displayLabel).toMap
        val intentResolver =
          recorder.time("draft move export intent resolver") {
            ExportPreviewIntentResolver.fromDraft(previewDraftForExport)
          }
        val previewModel =
          recorder.time("draft move export preview model") {
            ExportPreviewModel.fromPlan(
              plan,
              entryLabel = entry => labelRows.getOrElse(entry, entry.targetTgi.display),
              parentLabel = parentLabel,
              intentLabels = intentResolver.labelsFor,
              unmanagedBase = unmanagedBase,
              resourceEdits = resourceEdits,
              generatedButtons = ManagedGeneratedMenuButtons.fromProject(managedLoad.project),
              managedHealth = health,
              buttonPlan = buttonPlan
            )
          }
        recorder.event(
          "draft move export result",
          "entryTargets" -> plan.targets.size,
          "entryChanged" -> plan.changedTargets.size,
          "buttonTargets" -> buttonPlan.targets.size,
          "buttonChanged" -> buttonPlan.changedTargets.size,
          "unmanagedBase" -> unmanagedBase.nonEmpty,
          "deepHealth" -> options.draftMoveDeepHealth,
          "health" -> health.summaryLabel,
          "healthIssues" -> health.issueCount,
          "previewChangeCount" -> previewChangeCount,
          "previewRows" -> (previewModel.rows.size + previewModel.buttonRows.size + previewModel.generatedButtonRows.size + previewModel.resourceRows.size)
        )
