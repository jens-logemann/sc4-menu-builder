package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.DbpfReadCompleteness
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.cache.{CoreDirectoryCache, DisplaySnapshotRequest, PluginDirectoryCache, PluginVanillaGraphCache}
import ch.jevans.sc4menu.dbpf.{
  DbpfPackageIndexResult,
  ExemplarProperties,
  ExemplarPropertySnapshot,
  TgiIndex,
  TgiLookup,
  TgiOccurrence
}
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  DraftMenuAssignment,
  EntryDisplayKey,
  EntryDisplayResolveOptions,
  EntryDisplayResourceCache,
  EntryDisplayResolver,
  FloraCycleIndex,
  MenuEditDraft,
  MenuTreeEntrySummary,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchTargetResolution,
  PatchTargetResolver,
  VanillaMenuEntryIndex,
  VanillaMenuEntryIndexer
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginVanillaAnalysis}
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, ScanDiagnostic}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}

import java.nio.file.Path
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.duration.Duration

object TargetAnalysisBuilder:
  def buildCoreAnalysis(value: MenuBuilderSnapshot, progress: String => Unit = _ => ()): CoreAnalysisCache =
    val phases = PerformanceSpanRecorder()
    val localeDirectoryResult =
      phases.timeWith("core analysis: locale DAT index") {
        CoreDirectoryCache().refresh(value.localeScan.files, progress)
      }(result =>
        Vector(
          "packages" -> result.index.packages.size,
          "entries" -> result.index.entryCount,
          "diagnostics" -> result.index.diagnostics.size,
          "cacheHits" -> result.stats.cacheHits,
          "cacheMisses" -> result.stats.cacheMisses
        )
      )
    phases.addSpans(localeDirectoryResult.stats.phaseTimings)
    val index =
      phases.timeWith("core analysis: merge core and locale indexes") {
        mergeIndexes(value.coreMenuIconIndex, localeDirectoryResult.index)
      }(merged => Vector("packages" -> merged.packages.size, "entries" -> merged.entryCount, "diagnostics" -> merged.diagnostics.size))
    val tgiIndex =
      phases.timeWith("core analysis: TGI index") {
        TgiIndex.fromPackages(index.packages)
      }(index => Vector("uniqueTgis" -> index.size, "occurrences" -> index.occurrenceCount))
    val coreSnapshots =
      phases.timeWith("core analysis: exemplar snapshots") {
        PluginVanillaAnalysis.readCoreSnapshots(index.packages, progress = progress)
      }(snapshots => Vector("packages" -> snapshots.packageSnapshots.size, "diagnostics" -> snapshots.diagnostics.size))
    val vanillaEntries =
      phases.timeWith("core analysis: vanilla entry index") {
        VanillaMenuEntryIndexer().indexSnapshots(coreSnapshots.packageSnapshots, tgiIndex)
      }(entries => Vector("entries" -> entries.entries.size, "overwritten" -> entries.overwrittenEntries.size, "blocked" -> entries.blockedEntries.size))
    val nativeBuildingOrdering =
      phases.timeWith("core analysis: native building ordering") {
        NativeBuildingOrdering.fromVanillaIndex(vanillaEntries)
      }(ordering => Vector("buildings" -> ordering.buildingCount, "buckets" -> ordering.bucketCount))
    val nativeFloraOrdering =
      phases.timeWith("core analysis: native flora ordering") {
        NativeFloraOrdering.fromVanillaIndex(
          vanillaEntries,
          index.packages.map(pkg => pkg.file.path -> pkg.entryCount).toMap
        )
      }(ordering => Vector("targets" -> ordering.orderByTarget.size))
    CoreAnalysisCache(
      index,
      tgiIndex,
      coreSnapshots,
      vanillaEntries,
      nativeBuildingOrdering,
      nativeFloraOrdering,
      phases.result
    )

  def buildPluginAnalysis(
      value: MenuBuilderSnapshot,
      core: CoreAnalysisCache,
      displaySnapshotRequest: DisplaySnapshotRequest = DisplaySnapshotRequest.None,
      progress: String => Unit = _ => (),
      cancelIfRequested: () => Unit = () => ()
  ): PluginVanillaAnalysis =
    val graphCache = PluginVanillaGraphCache()
    progress(I18n.text("targetAnalysis.progress.checkingPluginGraphCache"))
    cancelIfRequested()
    val graphLoad =
      graphCache.load(
        pluginFiles = value.pluginsScan.files,
        includeDisabled = value.config.includeDisabledFiles,
        coreFiles = value.coreGameScan.files,
        localeFiles = value.localeScan.files,
        displaySnapshotRequest = displaySnapshotRequest
      )
    graphLoad.graph match
      case Some(graph) =>
        progress(I18n.text("targetAnalysis.progress.usingPluginGraphCache", graph.vanillaEntries.size))
        PluginVanillaAnalysis.fromGraph(
          graph = graph,
          corePackageCount = core.index.packages.size,
          coreTgiIndex = core.tgiIndex,
          pluginFileCount = value.pluginsScan.files.size,
          elapsed = graphLoad.elapsed,
          cachePhaseTimings = graphLoad.phaseTimings
        )
      case None =>
        cancelIfRequested()
        progress(
          graphLoad.message match
            case Some(message) =>
              I18n.text("targetAnalysis.progress.pluginGraphCacheMessage", graphLoad.status.toString.toLowerCase, message)
            case None =>
              I18n.text("targetAnalysis.progress.pluginGraphCacheStatus", graphLoad.status.toString.toLowerCase)
        )
        val metadata = value.loadMenuMetadata(progress, cancelIfRequested)
        cancelIfRequested()
        val analysis =
          PluginVanillaAnalysis.fromMetadata(
            metadata = metadata,
            corePackages = core.index.packages,
            coreSnapshots = core.coreSnapshots,
            parallelism = PluginDirectoryCache.defaultParallelism,
            progress = progress
          )
        cancelIfRequested()
        progress(I18n.text("targetAnalysis.progress.savingPluginGraphCache"))
        graphCache
          .save(
            pluginFiles = value.pluginsScan.files,
            includeDisabled = value.config.includeDisabledFiles,
            coreFiles = value.coreGameScan.files,
            localeFiles = value.localeScan.files,
            graph = PluginVanillaAnalysis.toGraph(analysis, metadata.pluginTgiIndex).copy(
              diagnostics = (analysis.diagnostics ++ core.index.diagnostics).distinct
            )
          )
          .fold(
            message =>
              analysis.copy(
                diagnostics = analysis.diagnostics :+
                  ScanDiagnostic(
                    Some(graphCache.cachePath),
                    DiagnosticSeverity.Warning,
                    I18n.text("targetAnalysis.diagnostic.pluginGraphCacheSaveFailed", message)
                  )
              ),
            _ => analysis
          )

  def buildTreeEntrySummary(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      core: CoreAnalysisCache,
      plugin: PluginVanillaAnalysis,
      progress: String => Unit = _ => ()
  ): MenuTreeEntrySummary =
    buildTreeEntrySummaryWithTimings(value, draft, core, plugin, progress).summary

  def treeSummaryDraftAssignments(draft: MenuEditDraft): Vector[DraftMenuAssignment] =
    draft.visibleAssignments ++ draft.hiddenAssignmentsForScope(None)

  def treeSummaryDisplaySnapshotRequest(draft: MenuEditDraft): DisplaySnapshotRequest =
    DisplaySnapshotRequest.targeted(treeSummaryDraftAssignments(draft).iterator.map(_.targetTgi).toSet)

  def buildTreeEntrySummaryWithTimings(
      value: MenuBuilderSnapshot,
      draft: MenuEditDraft,
      core: CoreAnalysisCache,
      plugin: PluginVanillaAnalysis,
      progress: String => Unit = _ => ()
  ): TreeEntrySummaryBuild =
    val phases = PerformanceSpanRecorder()
    val tgiIndex = plugin.tgiIndex
    progress(I18n.text("targetAnalysis.progress.treeFiltersCounting"))
    val draftAssignments =
      phases.timeWith("tree summary: draft assignments") {
        treeSummaryDraftAssignments(draft)
          .map(MenuEntryUiKeys.draftAssignmentToMenuAssignment)
      }(assignments => Vector("assignments" -> assignments.size))
    val patchedTargetTgis = draftAssignments.map(_.targetTgi).toSet
    val queriedTargetTgis =
      patchedTargetTgis ++
        core.vanillaEntries.allEntries.iterator.map(_.targetTgi) ++
        plugin.vanillaEntries.allEntries.iterator.map(_.targetTgi)
    phases.timeWith("tree summary: TGI prefetch") {
      tgiIndex.prefetch(queriedTargetTgis)
    }(_ => Vector("targets" -> queriedTargetTgis.size))
    val coreVanilla =
      phases.timeWith("tree summary: core vanilla reclassify") {
        core.vanillaEntries.reclassify(tgiIndex, plugin.lotBindingIndex)
      }(entries => Vector("entries" -> entries.entries.size, "overwritten" -> entries.overwrittenEntries.size, "blocked" -> entries.blockedEntries.size))
    val pluginVanilla =
      phases.timeWith("tree summary: plugin vanilla reclassify") {
        plugin.vanillaEntries.reclassify(tgiIndex, plugin.lotBindingIndex)
      }(entries => Vector("entries" -> entries.entries.size, "overwritten" -> entries.overwrittenEntries.size, "blocked" -> entries.blockedEntries.size))
    val visibleVanilla =
      phases.timeWith("tree summary: visible vanilla") {
        combineVanillaEntries(coreVanilla, pluginVanilla).withoutTargets(patchedTargetTgis)
      }(entries => Vector("entries" -> entries.entries.size, "overwritten" -> entries.overwrittenEntries.size, "blocked" -> entries.blockedEntries.size))
    val installedPatchTargets =
      phases.timeWith("tree summary: installed patch targets") {
        draftAssignments
          .filter(assignment => tgiIndex.occurrences(assignment.targetTgi).nonEmpty)
          .map(_.targetTgi)
          .toSet
      }(targets => Vector("installedTargets" -> targets.size, "assignments" -> draftAssignments.size))
    val blockedPatchTargets =
      phases.timeWith("tree summary: blocked patch targets") {
        draftAssignments.iterator
          .map(assignment => EntryDisplayKey(assignment.itemKind, assignment.targetTgi))
          .filter(key =>
            plugin.displaySnapshotsByTgi.get(key.targetTgi).exists(snapshot =>
              plugin.lotBindingIndex.blocks(key.itemKind, key.targetTgi, snapshot)
            )
          )
          .toSet
      }(targets => Vector("blockedTargets" -> targets.size, "displaySnapshots" -> plugin.displaySnapshotsByTgi.size))
    progress(I18n.text("targetAnalysis.progress.treeFiltersApplying"))
    val summary =
      phases.timeWith("tree summary: count merge") {
        MenuTreeEntrySummary.fromEntries(
          draftAssignments,
          installedPatchTargets,
          blockedPatchTargets,
          visibleVanilla,
          plugin.floraCycleIndex
        )
      }(summary => Vector("parents" -> summary.countsByParentId.size))
    TreeEntrySummaryBuild(summary, phases.result,
      DbpfReadCompleteness.isComplete(core.index.diagnostics.iterator ++ core.coreSnapshots.diagnostics.iterator ++ plugin.diagnostics.iterator))

  def buildTargetAnalysis(
      current: MenuBuilderSnapshot,
      parentId: Option[String],
      draft: MenuEditDraft,
      core: CoreAnalysisCache,
      loadPlugin: (String => Unit, DisplaySnapshotRequest) => PluginVanillaAnalysis,
      publishPartial: TargetAnalysisResult => Unit = _ => (),
      cancelIfRequested: () => Unit = () => (),
      entryDisplayResourceCache: EntryDisplayResourceCache = EntryDisplayResourceCache(),
      collectTgiLookupStats: Boolean = false,
      entryDisplayOptions: EntryDisplayResolveOptions = EntryDisplayResolveOptions.Full,
      candidateTargets: Option[Set[TgiKey]] = None
  ): TargetAnalysisResult =
    val started = System.nanoTime()
    val phases = PerformanceSpanRecorder()
    val scopeCoverage =
      candidateTargets match
        case Some(targets) => TargetAnalysisScopeCoverage.CandidateTargets(targets)
        case None          => TargetAnalysisScopeCoverage.Full
    def inCandidateScope(target: TgiKey): Boolean =
      candidateTargets.forall(_.contains(target))
    def filterCandidateVanilla(index: VanillaMenuEntryIndex): VanillaMenuEntryIndex =
      candidateTargets.map(index.matchingTargets).getOrElse(index)
    val patchAssignments =
      phases.timeWith("target analysis: draft scope") {
        val visible = draft.visibleAssignmentsForScope(parentId)
        val hidden = draft.hiddenAssignmentsForScope(parentId)
        (visible ++ hidden)
          .distinctBy(assignment => assignment.parentId -> assignment.entry)
          .filter(assignment => inCandidateScope(assignment.targetTgi))
          .map(MenuEntryUiKeys.draftAssignmentToMenuAssignment)
      }(assignments => Vector("patchAssignments" -> assignments.size))
    val patchedTargetTgis =
      phases.timeWith("target analysis: patched target set") {
        draft.visibleAssignments.iterator.map(_.targetTgi).filter(inCandidateScope).toSet
      }(targets => Vector("targets" -> targets.size))
    cancelIfRequested()
    val coreVanillaAll =
      phases.timeWith("target analysis: core vanilla scope") {
        filterCandidateVanilla(scopeVanillaEntries(core.vanillaEntries, parentId))
      }(entries => Vector("entries" -> entries.size))
    val corePatchedVanilla =
      phases.timeWith("target analysis: core submenu suppression") {
        coreVanillaAll.matchingTargets(patchedTargetTgis)
      }(entries => Vector("entries" -> entries.size))
    val coreVanilla =
      phases.timeWith("target analysis: core visible vanilla") {
        coreVanillaAll.withoutTargets(patchedTargetTgis)
      }(entries => Vector("entries" -> entries.size))
    val coreDisplayBuild =
      phases.timeWith("target analysis: core display resolution") {
        EntryDisplayResolver.resolveVanillaWithTimings(
          coreVanilla.entries,
          core.tgiIndex,
          CatalogLotBindingIndex.Empty,
          entryDisplayResourceCache,
          entryDisplayOptions,
          cancelIfRequested
        )
      }(build => Vector("displays" -> build.resolution.displaysByKey.size, "diagnostics" -> build.resolution.diagnostics.size))
    phases.addSpans(prefixSpans("target analysis: core display", coreDisplayBuild.phaseTimings))
    val coreDisplays = coreDisplayBuild.resolution
    cancelIfRequested()
    val displayMessage =
      if entryDisplayOptions.includeIcons && entryDisplayOptions.includeDescriptions then I18n.text("targetAnalysis.progress.resolvingNamesDescriptionsIcons")
      else if entryDisplayOptions.includeIcons && entryDisplayOptions.includeNames then I18n.text("targetAnalysis.progress.resolvingNamesIcons")
      else if entryDisplayOptions.includeIcons then I18n.text("targetAnalysis.progress.resolvingIcons")
      else if entryDisplayOptions.includeDescriptions then I18n.text("targetAnalysis.progress.resolvingNamesDescriptions")
      else I18n.text("targetAnalysis.progress.resolvingNames")
    val coreResult =
      TargetAnalysisResult(
        parentId = parentId,
        resolution = PatchTargetResolution(Vector.empty, Vector.empty),
        entryDisplays = coreDisplays,
        vanillaEntries = coreVanilla,
        suppressedVanillaEntries = corePatchedVanilla,
        floraCycleIndex = FloraCycleIndex.Empty,
        nativeBuildingOrdering = core.nativeBuildingOrdering,
        nativeFloraOrdering = core.nativeFloraOrdering,
        diagnostics = (core.index.diagnostics ++ core.coreSnapshots.diagnostics ++ coreVanilla.diagnostics ++ coreDisplays.diagnostics).distinct,
        elapsed = Duration.fromNanos(System.nanoTime() - started),
        message = I18n.text("targetAnalysis.progress.coreEntriesIndexingPlugins", displayMessage, coreVanilla.size),
        complete = false,
        entryDisplaysIncludeNames = entryDisplayOptions.includeNames,
        entryDisplaysIncludeIcons = entryDisplayOptions.includeIcons,
        entryDisplaysIncludeDescriptions = entryDisplayOptions.includeDescriptions,
        scopeCoverage = scopeCoverage,
        phaseTimings = phases.result
      )
    publishPartial(coreResult)
    cancelIfRequested()

    val displaySnapshotRequest =
      pluginDisplaySnapshotRequest(parentId, patchAssignments, candidateTargets)
    val plugin =
      phases.timeWith("target analysis: plugin analysis load") {
        loadPlugin(message =>
          publishPartial(coreResult.copy(message = message, elapsed = Duration.fromNanos(System.nanoTime() - started))),
          displaySnapshotRequest
        )
      }(analysis =>
        Vector(
          "vanillaEntries" -> analysis.vanillaEntries.entries.size,
          "pluginTgis" -> analysis.pluginTgiUniqueCount,
          "displaySnapshots" -> analysis.displaySnapshotsByTgi.size,
          "displaySnapshotCoverage" -> analysis.displaySnapshotCoverage.label,
          "diagnostics" -> analysis.diagnostics.size
        )
      )
    phases.addSpans(prefixSpans("target analysis: plugin analysis", plugin.phaseTimings))
    cancelIfRequested()
    val baseTgiIndex = plugin.tgiIndex
    phases.timeWith("target analysis: TGI prefetch") {
      val targets = targetPrefetchKeys(parentId, patchAssignments, coreVanillaAll, plugin.vanillaEntries, entryDisplayOptions, candidateTargets)
      baseTgiIndex.prefetch(targets)
      targets.size
    }(count => Vector("targets" -> count))
    val tgiLookupStats = Option.when(collectTgiLookupStats)(new CountingTgiLookup(plugin.tgiIndex))
    val tgiIndex: TgiLookup = tgiLookupStats.getOrElse(baseTgiIndex)
    val coreVanillaAllFinal =
      phases.timeWith("target analysis: core final reclassify") {
        filterCandidateVanilla(scopeAndReclassify(core.vanillaEntries, parentId, tgiIndex, plugin.lotBindingIndex))
      }(entries => Vector("entries" -> entries.size, "blocked" -> entries.blockedEntries.size))
    val pluginVanilla =
      phases.timeWith("target analysis: plugin vanilla reclassify") {
        filterCandidateVanilla(scopeAndReclassify(plugin.vanillaEntries, parentId, tgiIndex, plugin.lotBindingIndex))
      }(entries => Vector("entries" -> entries.size, "blocked" -> entries.blockedEntries.size))
    val pluginVanillaVisible =
      phases.timeWith("target analysis: plugin visible vanilla") {
        pluginVanilla.withoutTargets(patchedTargetTgis)
      }(entries => Vector("entries" -> entries.size))
    val combinedVanillaAll =
      phases.timeWith("target analysis: combined vanilla") {
        combineVanillaEntries(coreVanillaAllFinal, pluginVanilla)
      }(entries => Vector("entries" -> entries.size, "blocked" -> entries.blockedEntries.size))
    val suppressedVanilla =
      phases.timeWith("target analysis: combined submenu suppression") {
        combinedVanillaAll.matchingTargets(patchedTargetTgis)
      }(entries => Vector("entries" -> entries.size))
    val combinedVanilla =
      phases.timeWith("target analysis: combined visible vanilla") {
        combinedVanillaAll.withoutTargets(patchedTargetTgis)
      }(entries => Vector("entries" -> entries.size, "blocked" -> entries.blockedEntries.size))
    val resolution =
      phases.timeWith("target analysis: patch target resolution") {
        PatchTargetResolver.resolveAssignments(patchAssignments, tgiIndex)
      }(resolution =>
        Vector(
          "targets" -> resolution.targets.size,
          "unparseable" -> resolution.unparseableTargets.size
        )
      )
    publishPartial(
      coreResult.copy(message = I18n.text("targetAnalysis.progress.phaseEllipsis", displayMessage), elapsed = Duration.fromNanos(System.nanoTime() - started))
    )
    val requestedDisplayKeys = displayKeys(patchAssignments, combinedVanilla)
    val displays =
      phases.timeWith("target analysis: combined display resolution") {
        EntryDisplayResolver.resolveKeysWithTimings(
          requestedDisplayKeys,
          tgiIndex,
          plugin.lotBindingIndex,
          entryDisplayResourceCache,
          combinedDisplaySnapshots(plugin.displaySnapshotsByTgi, combinedVanilla),
          entryDisplayOptions,
          cancelIfRequested
        )
      }(build => Vector("displays" -> build.resolution.displaysByKey.size, "diagnostics" -> build.resolution.diagnostics.size))
    phases.addSpans(prefixSpans("target analysis: combined display", displays.phaseTimings))
    val displayResolution = displays.resolution
    phases.timeWith("target analysis: display-name index save") {
      if parentId.isEmpty && scopeCoverage.isFull && entryDisplayOptions.includeNames &&
          DbpfReadCompleteness.isComplete(core.index.diagnostics.iterator ++ core.coreSnapshots.diagnostics.iterator ++ plugin.diagnostics.iterator) then
        entryDisplayResourceCache.saveFullDisplayNameIndex(requestedDisplayKeys, displayResolution).getOrElse(false)
      else false
    }(saved => Vector("saved" -> saved))
    phases.time("target analysis: display cache flush") {
      entryDisplayResourceCache.flushPersistent()
    }
    cancelIfRequested()
    tgiLookupStats.foreach(stats => phases.addSpan(stats.toSpan))
    TargetAnalysisResult(
      parentId = parentId,
      resolution = resolution,
      entryDisplays = displayResolution,
      vanillaEntries = combinedVanilla,
      suppressedVanillaEntries = suppressedVanilla,
      floraCycleIndex = plugin.floraCycleIndex,
      nativeBuildingOrdering = plugin.nativeBuildingOrdering,
      nativeFloraOrdering = plugin.nativeFloraOrdering,
      diagnostics = (core.index.diagnostics ++ core.coreSnapshots.diagnostics ++ plugin.diagnostics ++
        combinedVanilla.diagnostics ++ displayResolution.diagnostics).distinct,
      elapsed = Duration.fromNanos(System.nanoTime() - started),
      message =
        s"Resolved ${patchAssignments.size} patch targets and ${combinedVanilla.size} entries " +
          s"(${coreVanillaAllFinal.size} core, ${pluginVanillaVisible.size} plugin, " +
          s"${combinedVanilla.blockedEntries.size} blocked hidden, ${suppressedVanilla.size} submenu-patched vanilla hidden)",
      complete = true,
      entryDisplaysIncludeNames = entryDisplayOptions.includeNames,
      entryDisplaysIncludeIcons = entryDisplayOptions.includeIcons,
      entryDisplaysIncludeDescriptions = entryDisplayOptions.includeDescriptions,
      scopeCoverage = scopeCoverage,
      phaseTimings = phases.result
    )

  def scopeVanillaEntries(index: VanillaMenuEntryIndex, parentId: Option[String]): VanillaMenuEntryIndex =
    parentId match
      case Some(id) =>
        index.copy(
          entries = index.entriesForParent(id),
          overwrittenEntries = index.overwrittenEntriesForParent(id),
          blockedEntries = index.blockedEntriesForParent(id)
        )
      case None => index

  private def scopeAndReclassify(
      index: VanillaMenuEntryIndex,
      parentId: Option[String],
      tgiIndex: TgiLookup,
      lotBindingIndex: CatalogLotBindingIndex
  ): VanillaMenuEntryIndex =
    scopeVanillaEntries(index, parentId).reclassify(tgiIndex, lotBindingIndex)

  private def targetPrefetchKeys(
      parentId: Option[String],
      patchAssignments: Vector[ch.jevans.sc4menu.menu.MenuEntryAssignment],
      coreVanilla: VanillaMenuEntryIndex,
      pluginVanilla: VanillaMenuEntryIndex,
      entryDisplayOptions: EntryDisplayResolveOptions,
      candidateTargets: Option[Set[TgiKey]]
  ): Set[TgiKey] =
    val scopedPlugin =
      candidateTargets
        .map(targets => scopeVanillaEntries(pluginVanilla, parentId).matchingTargets(targets))
        .getOrElse(scopeVanillaEntries(pluginVanilla, parentId))
    val vanillaEntries = coreVanilla.allEntries ++ scopedPlugin.allEntries
    (patchAssignments.iterator.map(_.targetTgi) ++
      vanillaEntries.iterator.map(_.targetTgi) ++
      vanillaEntries.iterator.flatMap(displayResourcePrefetchKeys(_, entryDisplayOptions))).toSet

  private def pluginDisplaySnapshotRequest(
      parentId: Option[String],
      patchAssignments: Vector[ch.jevans.sc4menu.menu.MenuEntryAssignment],
      candidateTargets: Option[Set[TgiKey]]
  ): DisplaySnapshotRequest =
    candidateTargets match
      case Some(targets) => DisplaySnapshotRequest.targeted(targets)
      case None if parentId.isEmpty =>
        DisplaySnapshotRequest.All
      case None =>
        DisplaySnapshotRequest.targeted(patchAssignments.iterator.map(_.targetTgi).toSet)

  private def displayKeys(
      patchAssignments: Vector[ch.jevans.sc4menu.menu.MenuEntryAssignment],
      vanillaEntries: VanillaMenuEntryIndex
  ): Vector[EntryDisplayKey] =
    (patchAssignments.iterator.map(assignment => EntryDisplayKey(assignment.itemKind, assignment.targetTgi)) ++
      vanillaEntries.allEntries.iterator.map(entry => EntryDisplayKey(entry.itemKind, entry.targetTgi))).toVector

  private def combinedDisplaySnapshots(
      patchSnapshots: Map[TgiKey, ExemplarPropertySnapshot],
      vanillaEntries: VanillaMenuEntryIndex
  ): Map[TgiKey, ExemplarPropertySnapshot] =
    patchSnapshots ++ EntryDisplayResolver.vanillaSnapshotsByTarget(vanillaEntries.allEntries)

  private def displayResourcePrefetchKeys(
      entry: ch.jevans.sc4menu.menu.VanillaMenuEntry,
      entryDisplayOptions: EntryDisplayResolveOptions
  ): Vector[TgiKey] =
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = entry.targetTgi,
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = entry.displayProperties,
        entryOrdinal = entry.entryOrdinal
      )
    val nameKeys =
      Option
        .when(entryDisplayOptions.includeNames)(ExemplarProperties.ltextKeys(snapshot, Sc4SubmenuProperties.UserVisibleNameKey))
        .getOrElse(Vector.empty)
    val textKeys =
      nameKeys ++
        Option
          .when(entryDisplayOptions.includeDescriptions)(ExemplarProperties.ltextKeys(snapshot, Sc4SubmenuProperties.ItemDescriptionKey))
          .getOrElse(Vector.empty)
    val iconKeys =
      if entryDisplayOptions.includeIcons then
        ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon)
          .map(iid => TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid))
          .toVector
      else Vector.empty
    textKeys ++ iconKeys

  def combineVanillaEntries(
      first: VanillaMenuEntryIndex,
      second: VanillaMenuEntryIndex
  ): VanillaMenuEntryIndex =
    VanillaMenuEntryIndex(
      entries = first.entries ++ second.entries,
      overwrittenEntries = first.overwrittenEntries ++ second.overwrittenEntries,
      blockedEntries = first.blockedEntries ++ second.blockedEntries,
      diagnostics = first.diagnostics ++ second.diagnostics
    )

  def combinedActiveVanillaEntries(
      core: CoreAnalysisCache,
      plugin: PluginVanillaAnalysis
  ): VanillaMenuEntryIndex =
    val targetTgis =
      core.vanillaEntries.allEntries.iterator.map(_.targetTgi).toSet ++
        plugin.vanillaEntries.allEntries.iterator.map(_.targetTgi)
    plugin.tgiIndex.prefetch(targetTgis)
    val coreVanilla = core.vanillaEntries.reclassify(plugin.tgiIndex, plugin.lotBindingIndex)
    val pluginVanilla = plugin.vanillaEntries.reclassify(plugin.tgiIndex, plugin.lotBindingIndex)
    combineVanillaEntries(coreVanilla, pluginVanilla)

  private def mergeIndexes(first: DbpfPackageIndexResult, second: DbpfPackageIndexResult): DbpfPackageIndexResult =
    DbpfPackageIndexResult(first.packages ++ second.packages, first.diagnostics ++ second.diagnostics)

  private def prefixSpans(prefix: String, spans: Vector[PerformanceSpan]): Vector[PerformanceSpan] =
    spans.map(span => span.copy(label = s"$prefix: ${span.label}"))

  private final class CountingTgiLookup(delegate: TgiLookup) extends TgiLookup:
    private val occurrenceCalls = AtomicLong()
    private val effectiveCalls = AtomicLong()
    private val imageInstanceCalls = AtomicLong()
    private val occurrenceKeys = ConcurrentHashMap.newKeySet[TgiKey]()
    private val effectiveKeys = ConcurrentHashMap.newKeySet[TgiKey]()
    private val imageInstanceKeys = ConcurrentHashMap.newKeySet[String]()

    override def hasImageOccurrenceIndex: Boolean =
      delegate.hasImageOccurrenceIndex

    override def prefetch(tgis: Set[TgiKey]): Unit =
      delegate.prefetch(tgis)

    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      occurrenceCalls.incrementAndGet()
      occurrenceKeys.add(tgi)
      delegate.occurrences(tgi)

    override def occurrencesFor(tgis: Set[TgiKey]): Map[TgiKey, Vector[TgiOccurrence]] =
      tgis.foreach { tgi =>
        occurrenceCalls.incrementAndGet()
        occurrenceKeys.add(tgi)
      }
      delegate.occurrencesFor(tgis)

    override def effectiveOccurrence(tgi: TgiKey): Option[TgiOccurrence] =
      effectiveCalls.incrementAndGet()
      effectiveKeys.add(tgi)
      delegate.effectiveOccurrence(tgi)

    override def imageOccurrencesWithInstance(path: Path, instanceId: Int): Vector[TgiOccurrence] =
      imageInstanceCalls.incrementAndGet()
      imageInstanceKeys.add(s"${path.toAbsolutePath.normalize()}#$instanceId")
      delegate.imageOccurrencesWithInstance(path, instanceId)

    override def imageOccurrencesWithInstances(requests: Set[(Path, Int)]): Map[(Path, Int), Vector[TgiOccurrence]] =
      requests.foreach { case (path, instanceId) =>
        imageInstanceCalls.incrementAndGet()
        imageInstanceKeys.add(s"${path.toAbsolutePath.normalize()}#$instanceId")
      }
      delegate.imageOccurrencesWithInstances(requests)

    def toSpan: PerformanceSpan =
      PerformanceSpan(
        "target analysis: TGI lookup counts",
        Duration.Zero,
        Vector(
          "occurrenceCalls" -> occurrenceCalls.get().toString,
          "uniqueOccurrenceTgis" -> occurrenceKeys.size().toString,
          "effectiveCalls" -> effectiveCalls.get().toString,
          "uniqueEffectiveTgis" -> effectiveKeys.size().toString,
          "imageInstanceCalls" -> imageInstanceCalls.get().toString,
          "uniqueImageInstanceRequests" -> imageInstanceKeys.size().toString,
          "hasImageOccurrenceIndex" -> hasImageOccurrenceIndex.toString
        )
      )
