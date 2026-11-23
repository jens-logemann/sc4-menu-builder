package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{DisplaySnapshotRequest, PluginVanillaGraphCache}
import ch.jevans.sc4menu.menu.VanillaMenuEntryIndex
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginVanillaAnalysis}

object ImplicitExportBaselineSupport:
  def resolve(
      cachedEntries: Option[VanillaMenuEntryIndex],
      currentCore: Option[CoreAnalysisCache],
      currentPlugin: Option[PluginVanillaAnalysis],
      completeAllEntryBaseline: Option[VanillaMenuEntryIndex],
      loadIfMissing: Boolean,
      loadCore: () => CoreAnalysisCache,
      loadPluginBaseline: CoreAnalysisCache => Option[PluginVanillaAnalysis],
      cacheEntries: (CoreAnalysisCache, PluginVanillaAnalysis) => VanillaMenuEntryIndex
  ): Option[VanillaMenuEntryIndex] =
    cachedEntries
      .orElse {
        for
          core <- currentCore
          plugin <- currentPlugin
        yield cacheEntries(core, plugin)
      }
      .orElse(completeAllEntryBaseline)
      .orElse {
        if loadIfMissing then
          val core = currentCore.getOrElse(loadCore())
          currentPlugin
            .orElse(loadPluginBaseline(core))
            .map(plugin => cacheEntries(core, plugin))
        else None
      }

  def loadPluginAnalysisFromGraphCache(
      value: MenuBuilderSnapshot,
      core: CoreAnalysisCache,
      graphCache: PluginVanillaGraphCache
  ): Option[PluginVanillaAnalysis] =
    val graphLoad =
      graphCache.load(
        pluginFiles = value.pluginsScan.files,
        includeDisabled = value.config.includeDisabledFiles,
        coreFiles = value.coreGameScan.files,
        localeFiles = value.localeScan.files,
        displaySnapshotRequest = DisplaySnapshotRequest.None
      )
    graphLoad.graph.map { graph =>
      PluginVanillaAnalysis.fromGraph(
        graph = graph,
        corePackageCount = core.index.packages.size,
        coreTgiIndex = core.tgiIndex,
        pluginFileCount = value.pluginsScan.files.size,
        elapsed = graphLoad.elapsed,
        cachePhaseTimings = graphLoad.phaseTimings
      )
    }
