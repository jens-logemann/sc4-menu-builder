package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{CacheLayerStatus, CacheStatus}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{EntryDisplayResourceCacheStats, MenuTreeEntrySummary, PatchedItemKind}
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginVanillaAnalysis}

final case class DiagnosticsOverviewRuntime(
    treeEntrySummary: Option[MenuTreeEntrySummary],
    treeEntrySummaryLoading: Boolean,
    targetAnalysisCache: TargetAnalysisSessionCache,
    entryDisplayResourceStats: EntryDisplayResourceCacheStats,
    pluginAnalysis: Option[PluginVanillaAnalysis]
)

object DiagnosticsOverviewText:
  def render(
      value: MenuBuilderSnapshot,
      cacheStatus: CacheStatus,
      runtime: DiagnosticsOverviewRuntime
  ): String =
    val lines =
      Vector(
        I18n.text("diagnostics.overview.title"),
        "",
        I18n.text("diagnostics.overview.section.configuration"),
        I18n.text("diagnostics.overview.plugins", value.config.pluginsFolder),
        I18n.text("diagnostics.overview.output", value.config.outputFolder),
        I18n.text("diagnostics.overview.coreGameData", value.config.gameDataFolder.map(_.toString).getOrElse(I18n.text("common.notConfigured"))),
        I18n.text("diagnostics.overview.localeDat", value.config.localeDatFile.map(_.toString).getOrElse(I18n.text("common.notConfigured"))),
        I18n.text("diagnostics.overview.canonicalTreeSource", value.config.canonicalTreeSourceFolder.map(_.toString).getOrElse(I18n.text("common.notConfigured"))),
        "",
        I18n.text("diagnostics.overview.section.loadedFiles"),
        I18n.text("diagnostics.overview.coreGameDats", value.coreGameScan.files.size),
        I18n.text("diagnostics.overview.localeDatFiles", value.localeScan.files.size),
        I18n.text("diagnostics.overview.pluginFiles", value.pluginsScan.files.size),
        I18n.text("diagnostics.overview.enabledFiles", value.pluginsScan.enabledFiles.size),
        I18n.text("diagnostics.overview.disabledFiles", value.pluginsScan.disabledFiles.size),
        I18n.text("diagnostics.overview.pluginDbpfPackages", value.pluginPackageCount),
        "",
        I18n.text("diagnostics.overview.section.localCache")
      ) ++ cacheOverviewLines(cacheStatus) ++
      Vector(
        "",
        I18n.text("diagnostics.overview.section.runtimeData"),
        I18n.text("diagnostics.overview.treeEntrySummary", treeSummaryText(runtime.treeEntrySummary, runtime.treeEntrySummaryLoading)),
        I18n.text("diagnostics.overview.entryDisplayAnalysis", displayAnalysisText(runtime.targetAnalysisCache)),
        I18n.text("diagnostics.overview.entryDisplayResources", resourceStatsText(runtime.entryDisplayResourceStats)),
        "",
        I18n.text("diagnostics.overview.section.menuSources"),
        I18n.text("diagnostics.overview.menuDefinitionPackages", value.submenuIndex.packages.size),
        I18n.text("diagnostics.overview.menuDefinitionTgis", value.submenuTgiIndex.size),
        I18n.text("diagnostics.overview.menuMetadataCache", value.pluginMetadataStatsView.summary),
        "",
        I18n.text("diagnostics.overview.section.menuButtonsResources"),
        I18n.text("diagnostics.overview.submenuButtons", value.submenuButtonCount),
        I18n.text("diagnostics.overview.completeButtonPackages", value.completeButtonPackageCount),
        I18n.text("diagnostics.overview.resolvedNames", value.buttonTexts.nameCount),
        I18n.text("diagnostics.overview.resolvedDescriptions", value.buttonTexts.descriptionCount),
        I18n.text("diagnostics.overview.resolvedPngIcons", value.buttonIcons.pngIconCount),
        "",
        I18n.text("diagnostics.overview.section.assignments"),
        I18n.text("diagnostics.overview.patchPackages", value.submenuPatchPackageCount),
        I18n.text("diagnostics.overview.patchCohorts", value.patchCohorts.size),
        I18n.text("diagnostics.overview.patchTargetRefs", value.patchCohorts.map(_.targetCount).sum),
        I18n.text("diagnostics.overview.buttonEntryAssignments", value.assignmentIndex.size),
        I18n.text("diagnostics.overview.overriddenPatchAssignments", value.assignmentIndex.overriddenAssignments.size),
        I18n.text("diagnostics.overview.assignmentParents", value.assignmentIndex.distinctParentIds.size),
        I18n.text("diagnostics.overview.buildingTargetRefs", targetRefs(value, PatchedItemKind.Building)),
        I18n.text("diagnostics.overview.floraTargetRefs", targetRefs(value, PatchedItemKind.Flora)),
        I18n.text("diagnostics.overview.floraClickCycleGroups", floraCycleGroupText(value, runtime)),
        "",
        I18n.text("details.section.findings"),
        I18n.text("diagnostics.overview.duplicateButtonIds", value.topology.duplicateButtonIds.size),
        I18n.text("diagnostics.overview.orphanedSubmenuEntries", value.topology.orphanEntries.size),
        I18n.text("diagnostics.overview.overwrittenSubmenuTgis", value.submenuTgiIndex.overwrittenOccurrences.size),
        I18n.text("diagnostics.overview.diagnostics", value.diagnostics.size)
      )
    lines.mkString(System.lineSeparator())

  private[ui] def treeSummaryText(summary: Option[MenuTreeEntrySummary], loading: Boolean): String =
    summary match
      case Some(value) =>
        val totalEntries = value.countsByParentId.valuesIterator.map(_.totalEntries).sum
        val installedEntries = value.countsByParentId.valuesIterator.map(_.installedEntries).sum
        I18n.text("diagnostics.overview.treeSummaryValue", value.countsByParentId.size, totalEntries, installedEntries)
      case None if loading => I18n.text("common.loading")
      case None            => I18n.text("common.notLoaded")

  private[ui] def displayAnalysisText(cache: TargetAnalysisSessionCache): String =
    val allEntries =
      cache.visible(None)
        .filter(_.complete)
        .map(result => I18n.text("diagnostics.overview.allEntryDisplays", result.entryDisplays.displaysByKey.size))
    val scopedCount = cache.valuesIterator.count(result => result.parentId.nonEmpty && result.complete)
    val scoped =
      Option.when(scopedCount > 0)(I18n.text("diagnostics.overview.selectedMenuScopes", scopedCount))
    (allEntries.toVector ++ scoped.toVector) match
      case values if values.nonEmpty => values.mkString("; ")
      case _                         => I18n.text("common.notLoaded")

  private[ui] def resourceStatsText(stats: EntryDisplayResourceCacheStats): String =
    val reads =
      stats.ltextReads + stats.targetedLTextReads + stats.imageReads + stats.targetedImageReads +
        stats.targetedTextAndImageReads + stats.exemplarReads
    val hits =
      stats.ltextHits + stats.targetedLTextHits + stats.imageHits + stats.targetedImageHits +
        stats.targetedTextAndImageHits + stats.exemplarHits
    if reads == 0 && hits == 0 then I18n.text("common.notUsedYet")
    else I18n.text("diagnostics.overview.resourceStats", reads, hits)

  private[ui] def floraCycleGroupText(value: MenuBuilderSnapshot, runtime: DiagnosticsOverviewRuntime): String =
    runtime.pluginAnalysis.map(_.floraCycleIndex.size)
      .orElse(value.loadedMenuMetadata.map(_.floraCycleIndex.size))
      .map(_.toString)
      .getOrElse(I18n.text("common.loading"))

  private[ui] def cacheOverviewLines(status: CacheStatus): Vector[String] =
    Vector(
      I18n.text("diagnostics.overview.totalCacheFiles", status.totalRecords),
      I18n.text("diagnostics.overview.totalCacheSize", formatCacheBytes(status.totalBytes)),
      I18n.text("diagnostics.overview.cacheFolder", ch.jevans.sc4menu.config.AppPaths.cacheDirectory),
      cacheLayerLine(status.directory),
      cacheLayerLine(status.exemplar),
      cacheLayerLine(status.coreDirectory),
      cacheLayerLine(status.coreExemplar),
      cacheLayerLine(status.coreMenuIcons),
      cacheLayerLine(status.pluginManifest),
      cacheLayerLine(status.pluginMetadataBundle),
      cacheLayerLine(status.pluginVanillaGraph),
      cacheLayerLine(status.buttonResources),
      cacheLayerLine(status.startupMenuGraph),
      cacheLayerLine(status.treeEntrySummary),
      cacheLayerLine(status.entryDisplayResources),
      cacheLayerLine(status.entryDisplayNameSearch),
      cacheLayerLine(status.entryRowSearch)
    )

  private[ui] def cacheLayerLine(layer: CacheLayerStatus): String =
    val label =
      layer.label match
        case "Core menu icons"         => I18n.text("diagnostics.overview.coreMenuIconsCache")
        case "Tree entry summary"      => I18n.text("diagnostics.overview.treeEntrySummaryCache")
        case "Entry display resources" => I18n.text("diagnostics.overview.entryDisplayResourcesCache")
        case "Entry display-name search" => I18n.text("diagnostics.overview.entryDisplayNameSearchCache")
        case "Entry row search"        => I18n.text("diagnostics.overview.entryRowSearchCache")
        case other                     => other
    I18n.text("diagnostics.overview.cacheLayer", label, layer.recordCount, formatCacheBytes(layer.totalBytes))

  private[ui] def formatCacheBytes(bytes: Long): String =
    if bytes >= 1024L * 1024L then f"${bytes.toDouble / (1024.0 * 1024.0)}%.1f MiB"
    else if bytes >= 1024L then f"${bytes.toDouble / 1024.0}%.1f KiB"
    else s"$bytes B"

  private def targetRefs(value: MenuBuilderSnapshot, kind: PatchedItemKind): Int =
    value.patchCohorts
      .filter(_.assignments.exists(_.itemKind == kind))
      .map(_.targetCount)
      .sum
