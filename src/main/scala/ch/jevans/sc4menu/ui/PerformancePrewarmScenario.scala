package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdits, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.EntryDisplayResolveOptions

private[ui] object PerformancePrewarmScenario:
  def run(context: PerformanceScenarioContext, managedLoad: ManagedProjectLoad): Unit =
    import context.*
    val draft = previewDraft(managedLoad)
    val core = coreAnalysis()
    val metadataPlugin =
      recorder.time("prewarm metadata plugin analysis") {
        pluginAnalysis()
      }
    recorder.event(
      "prewarm metadata result",
      "entries" -> metadataPlugin.vanillaEntries.size,
      "displaySnapshots" -> metadataPlugin.displaySnapshotsByTgi.size,
      "displaySnapshotCoverage" -> metadataPlugin.displaySnapshotCoverage.label
    )

    val namesProgress = PerformanceScenarioProgress("prewarm all entries names", options.printProgress)
    val namesDisplayStatsBefore = entryDisplayResourceCache.stats
    val namesAnalysis =
      recorder.time("prewarm all entries names target analysis", namesProgress.details ++ displayStatsSince(namesDisplayStatsBefore)) {
        TargetAnalysisBuilder.buildTargetAnalysis(
          snapshot,
          None,
          draft,
          core,
          (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
          result => namesProgress.accept(result.message),
          entryDisplayResourceCache = entryDisplayResourceCache,
          collectTgiLookupStats = true,
          entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly
        )
      }
    recorder.addSpans(namesAnalysis.phaseTimings)
    val namesKey = PerformanceScenarioContext.TargetAnalysisCacheKey(None, draft, EntryDisplayResolveOptions.NamesOnly)
    storeTargetAnalysis(namesKey, namesAnalysis)

    val iconProgress = PerformanceScenarioProgress("prewarm all entries icons", options.printProgress)
    val iconDisplayStatsBefore = entryDisplayResourceCache.stats
    val iconAnalysis =
      recorder.time("prewarm all entries icon target analysis", iconProgress.details ++ displayStatsSince(iconDisplayStatsBefore)) {
        TargetAnalysisBuilder.buildTargetAnalysis(
          snapshot,
          None,
          draft,
          core,
          (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
          result => iconProgress.accept(result.message),
          entryDisplayResourceCache = entryDisplayResourceCache,
          collectTgiLookupStats = true,
          entryDisplayOptions = EntryDisplayResolveOptions.IconImagesOnly
        )
      }
    recorder.addSpans(iconAnalysis.phaseTimings)
    val iconKey = PerformanceScenarioContext.TargetAnalysisCacheKey(None, draft, EntryDisplayResolveOptions.IconImagesOnly)
    val mergedIconAnalysis =
      TargetAnalysisSessionCache.Empty
        .updated(namesAnalysis)
        .updated(iconAnalysis)
        .best(None, TargetAnalysisDisplayMode.IconsOnly)
        .getOrElse(iconAnalysis)
    storeTargetAnalysis(iconKey, mergedIconAnalysis)

    val foregroundOptions =
      EntryAnalysisDisplayPolicy.optionsFor(EntryAnalysisDisplayPolicy.modeForEntryRows(None, options.entrySearch))
    val foregroundKey = PerformanceScenarioContext.TargetAnalysisCacheKey(None, draft, foregroundOptions)
    val foregroundHit =
      if foregroundOptions == EntryDisplayResolveOptions.NamesOnly then
        cachedTargetAnalysis(iconKey).orElse(cachedTargetAnalysis(namesKey))
      else cachedTargetAnalysis(foregroundKey)
    val foregroundSource =
      if foregroundOptions == EntryDisplayResolveOptions.NamesOnly && hasTargetAnalysis(iconKey) then "IconImagesOnly"
      else if foregroundOptions == EntryDisplayResolveOptions.NamesOnly && hasTargetAnalysis(namesKey) then "NamesOnly"
      else if foregroundHit.nonEmpty then foregroundOptions.toString
      else "Miss"
    val foregroundAnalysis =
      recorder.time("prewarm foreground all entries target analysis", Vector("cache" -> foregroundSource)) {
        foregroundHit.getOrElse {
          TargetAnalysisBuilder.buildTargetAnalysis(
            snapshot,
            None,
            draft,
            core,
            (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
            publishPartial = _ => (),
            entryDisplayResourceCache = entryDisplayResourceCache,
            collectTgiLookupStats = true,
            entryDisplayOptions = foregroundOptions
          )
        }
      }
    val rowInput =
      EntryTableRowsBuilder.Input(
        value = snapshot,
        scope = None,
        draft = draft,
        targetAnalysis = Some(foregroundAnalysis),
        resourceEdits = ManagedDisplayResourceEdits.fromProject(managedLoad.project),
        draftDisplayRows = Map.empty,
        searchText = options.entrySearch,
        filterEntriesBySelectedNode = false,
        showRelatedFloraEntries = false,
        showOverriddenEntries = false,
        showBlockedEntries = false,
        parentLabel = parentLabel
      )
    val baseRows =
      recorder.time("prewarm foreground all entries base rows") {
        val cacheInput = baseRowCacheInput(rowInput)
        entryRowsBaseCache.cached(cacheInput).getOrElse {
          val built = EntryTableRowsBuilder.buildBaseRows(rowInput)
          entryRowsBaseCache.store(cacheInput, built)
          built
        }
      }
    val rows =
      recorder.time("prewarm foreground all entries search/filter rows") {
        EntryTableRowsBuilder.projectRows(baseRows, rowInput)
      }
    recorder.event(
      "prewarm sequence result",
      "namesComplete" -> namesAnalysis.complete,
      "descriptionsComplete" -> foregroundAnalysis.entryDisplaysIncludeDescriptions,
      "iconComplete" -> iconAnalysis.entryDisplaysIncludeIcons,
      "foregroundCache" -> foregroundSource,
      "displayed" -> rows.displayedRows.size,
      "queryMatched" -> rows.queryMatchedCount
    )
