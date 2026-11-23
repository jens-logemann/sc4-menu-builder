package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{EntryRowSearchCacheStatus, EntryRowSearchIndex, EntryRowSearchStore}
import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdits, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{EntryDisplayResolveOptions, MenuEditDraft}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.DisplayResourceOwnerKind

private[ui] object PerformanceRestoredStartupScenario:
  def run(context: PerformanceScenarioContext, managedLoad: ManagedProjectLoad): Unit =
    new Runner(context).run(managedLoad)

  private final class Runner(context: PerformanceScenarioContext):
    import context.*
    def run(managedLoad: ManagedProjectLoad): Unit =
      val draft = scenarioDraft(managedLoad)
      val core = coreAnalysis()
      val maybeIndex = loadOrBuildRestoredStartupRowSearchIndex(managedLoad, draft, core)
      maybeIndex match
        case None =>
          recorder.event(
            "restored all entries startup guard",
            "status" -> "Skipped",
            "reason" -> "row-search index unavailable",
            "foregroundDecision" -> "Unknown",
            "candidateTargets" -> 0
          )
        case Some(rowSearch) =>
          val searchText = restoredStartupSearchText(rowSearch.index)
          val candidateScope =
            Option.when(searchText.nonEmpty) {
              AllEntryAnalysisCandidatePlanner.plan(
                AllEntryAnalysisCandidatePlanner.Input(
                  scope = None,
                  searchText = searchText,
                  sourcePackageFilter = None,
                  showManagedOnly = false,
                  draft = draft,
                  rowSearchIndex = Some(rowSearch.index),
                  volatileTargets = entryRowSearchVolatileTargets(managedLoad, draft)
                )
              )
            }.flatten
          val requiredMode = EntryAnalysisDisplayPolicy.modeForEntryRows(None, searchText)
          val useStartupBackground =
            EntryAnalysisForegroundPolicy.shouldUseStartupBackgroundAnalysis(
              startupPending = true,
              scope = None,
              requiredMode = requiredMode,
              candidateScope = candidateScope
            )
          val decision = if useStartupBackground then "DeferredToStartupPrewarm" else "Foreground"
          val candidateTargets = candidateScope.map(_.targets.size).getOrElse(0)
          recorder.event(
            "restored all entries startup guard",
            "status" -> "Ready",
            "rowSearchIndex" -> rowSearch.source,
            "rowSearchFacts" -> rowSearch.index.factsByKey.size,
            "searchText" -> searchText,
            "requiredMode" -> requiredMode.toString,
            "candidateTargets" -> candidateTargets,
            "candidateReason" -> candidateScope.map(_.reason).getOrElse("none"),
            "foregroundDecision" -> decision
          )

          candidateScope.foreach { scope =>
            val progress = PerformanceScenarioProgress("restored all entries candidate startup", options.printProgress)
            val displayStatsBefore = entryDisplayResourceCache.stats
            val analysis =
              recorder.time(
                "restored all entries candidate target analysis",
                progress.details ++ displayStatsSince(displayStatsBefore) ++ Vector("candidateTargets" -> scope.targets.size)
              ) {
                TargetAnalysisBuilder.buildTargetAnalysis(
                  snapshot,
                  None,
                  draft,
                  core,
                  (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
                  result => progress.accept(result.message),
                  entryDisplayResourceCache = entryDisplayResourceCache,
                  collectTgiLookupStats = true,
                  entryDisplayOptions = EntryAnalysisDisplayPolicy.optionsFor(requiredMode),
                  candidateTargets = Some(scope.targets)
                )
              }
            recorder.addSpans(analysis.phaseTimings)
            recorder.event(
              "restored all entries candidate analysis result",
              "candidateTargets" -> scope.targets.size,
              "scopeCoverage" -> scopeCoverageLabel(analysis.scopeCoverage),
              "entries" -> analysis.vanillaEntries.size,
              "patchTargets" -> analysis.resolution.targets.size,
              "displayedNames" -> analysis.entryDisplays.displaysByKey.size,
              "complete" -> analysis.complete
            )
          }

    private def loadOrBuildRestoredStartupRowSearchIndex(
        managedLoad: ManagedProjectLoad,
        draft: MenuEditDraft,
        core: CoreAnalysisCache
    ): Option[RowSearchIndexForScenario] =
      val store =
        EntryRowSearchStore(
          snapshot.pluginsScan.files ++ snapshot.coreGameScan.files ++ snapshot.localeScan.files,
          contextFingerprint = EntryRowSearchContextFingerprint.forProject(managedLoad.project)
        )
      val loaded =
        recorder.time("restored all entries row-search cache load") {
          store.loadFull()
        }
      loaded.index match
        case Some(index) if loaded.status == EntryRowSearchCacheStatus.Hit =>
          Some(RowSearchIndexForScenario(index, "Hit"))
        case _ =>
          loaded.message.foreach(message =>
            recorder.event(
              "restored all entries row-search cache miss",
              "status" -> loaded.status,
              "message" -> message
            )
          )
          val analysis = fullAllEntryNameAnalysis(draft, core)
          if !analysis.canPersistFullEntryRows then
            recorder.event("restored all entries row-search incomplete source", "status" -> "Skipped", "diagnostics" -> analysis.diagnostics.size)
            return None
          val rowInput =
            EntryTableRowsBuilder.Input(
              value = snapshot,
              scope = None,
              draft = draft,
              targetAnalysis = Some(analysis),
              resourceEdits = ManagedDisplayResourceEdits.fromProject(managedLoad.project),
              draftDisplayRows = Map.empty,
              searchText = "",
              filterEntriesBySelectedNode = false,
              showRelatedFloraEntries = false,
              showOverriddenEntries = false,
              showBlockedEntries = false,
              parentLabel = parentLabel
            )
          val rows =
            recorder.time("restored all entries row-search projection build") {
              EntryTableRowsBuilder.build(rowInput)
            }
          val (facts, snapshotRows) =
            EntryRowSearchSnapshots.factsFor(rows)
          val saved =
            recorder.time("restored all entries row-search cache save") {
              store.saveFull(facts, snapshotRows)
            }
          saved match
            case Left(message) =>
              recorder.event(
                "restored all entries row-search cache save",
                "status" -> "Failed",
                "message" -> message
              )
              None
            case Right(()) =>
              val reloaded = store.loadFull()
              reloaded.index.map(index => RowSearchIndexForScenario(index, "Built"))

    private def fullAllEntryNameAnalysis(draft: MenuEditDraft, core: CoreAnalysisCache): TargetAnalysisResult =
      firstFullAllEntryNameAnalysis match
        case Some(existing) =>
          recorder.time("restored all entries full-name analysis reuse", Vector("cache" -> "Hit")) {
            existing
          }
        case None =>
          val progress = PerformanceScenarioProgress("restored all entries row-search setup", options.printProgress)
          val displayStatsBefore = entryDisplayResourceCache.stats
          val analysis =
            recorder.time("restored all entries full-name analysis build", progress.details ++ displayStatsSince(displayStatsBefore)) {
              TargetAnalysisBuilder.buildTargetAnalysis(
                snapshot,
                None,
                draft,
                core,
                (pluginProgress, displaySnapshotRequest) => pluginAnalysis(pluginProgress, displaySnapshotRequest),
                result => progress.accept(result.message),
                entryDisplayResourceCache = entryDisplayResourceCache,
                collectTgiLookupStats = true,
                entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly
              )
            }
          recorder.addSpans(analysis.phaseTimings)
          storeTargetAnalysis(PerformanceScenarioContext.TargetAnalysisCacheKey(None, draft, EntryDisplayResolveOptions.NamesOnly), analysis)
          analysis

    private def restoredStartupSearchText(index: EntryRowSearchIndex): String =
      val configured = options.entrySearch.trim
      if configured.nonEmpty then configured
      else mostSelectiveSearchToken(index).getOrElse("")

    private def mostSelectiveSearchToken(index: EntryRowSearchIndex): Option[String] =
      val tokens =
        index.factsByKey.valuesIterator
          .flatMap(fact => fact.searchText.split("\\s+").iterator.map(_.trim).filter(_.length >= 4).toSet)
          .toVector
          .distinct
      tokens
        .map(token => (token, index.searchCandidates(token).size))
        .filter(_._2 > 0)
        .sortBy { case (token, matches) => (matches, token.length, token) }
        .headOption
        .map(_._1)

    private def entryRowSearchVolatileTargets(managedLoad: ManagedProjectLoad, draft: MenuEditDraft): Set[TgiKey] =
      val draftTargets =
        (draft.visibleAssignmentsForScope(None) ++ draft.hiddenAssignmentsForScope(None)).iterator.map(_.targetTgi)
      val resourceEditTargets =
        ManagedDisplayResourceEdits.fromProject(managedLoad.project).iterator.collect {
          case edit if edit.target.ownerKind == DisplayResourceOwnerKind.Entry => edit.target.targetTgi
        }
      (draftTargets ++ resourceEditTargets).toSet

    private def scopeCoverageLabel(coverage: TargetAnalysisScopeCoverage): String =
      coverage match
        case TargetAnalysisScopeCoverage.Full                      => "Full"
        case TargetAnalysisScopeCoverage.CandidateTargets(targets) => s"CandidateTargets(${targets.size})"

    private final case class RowSearchIndexForScenario(index: EntryRowSearchIndex, source: String)
