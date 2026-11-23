package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{CoreDirectoryCache, PluginVanillaGraphCache}
import ch.jevans.sc4menu.dbpf.TgiLookup
import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuExportTgiReservations}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.util.logging.Logger

/** Captured snapshot/source capabilities; fallback computations do not mutate window caches. */
object CapturedExportWriteSources:
  def prepare(
      snapshot: Option[MenuBuilderSnapshot],
      flora: Option[FloraCycleIndex],
      loadedLookup: () => Option[TgiLookup],
      pluginLookup: Option[TgiLookup],
      implicitLookup: Option[TgiLookup],
      readyCore: Option[CoreAnalysisCache],
      reservations: ExportTgiReservationCache[MenuBuilderSnapshot],
      logger: Logger
  ): ExportWriteSources =
    val reserved = snapshot match
      case None => (_: java.nio.file.Path) => Set.empty[ch.jevans.sc4menu.model.TgiKey]
      case Some(value) => reservations.capture(value) { output =>
        val started = System.nanoTime()
        val pluginPackages = value.loadMenuMetadata().pluginIndex.packages
        val localePackages = CoreDirectoryCache().refresh(value.localeScan.files).index.packages
        val result = MenuExportTgiReservations.fromPackages(pluginPackages ++ value.coreMenuIconIndex.packages ++ localePackages, output)
        logger.info(s"Prepared ${result.size} generated-output TGI reservations in ${(System.nanoTime() - started) / 1000000L} ms; " +
          s"pluginPackages=${pluginPackages.size}; corePackages=${value.coreMenuIconIndex.packages.size}; localePackages=${localePackages.size}")
        result
      }
    ExportWriteSources(flora, reserved, aliases =>
      if aliases.isEmpty then aliases
      else resolveAliases(aliases, loadedLookup, pluginLookup, implicitLookup, () => snapshot.flatMap { value =>
        val core = readyCore.getOrElse(TargetAnalysisBuilder.buildCoreAnalysis(value))
        ImplicitExportBaselineSupport.loadPluginAnalysisFromGraphCache(value, core, PluginVanillaGraphCache()).map(_.tgiIndex)
      }, logger)
    )

  private def resolveAliases(
      aliases: Vector[ch.jevans.sc4menu.menu.GeneratedEntryAlias],
      loadedLookup: () => Option[TgiLookup],
      pluginLookup: Option[TgiLookup],
      implicitLookup: Option[TgiLookup],
      loadGraph: () => Option[TgiLookup],
      logger: Logger
  ): Vector[ch.jevans.sc4menu.menu.GeneratedEntryAlias] =
    val lookup = GeneratedAliasHealthLookup.select(
      aliases.iterator.map(_.spec.sourceEntry.targetTgi).toSet, loadedLookup(), pluginLookup, implicitLookup, loadGraph
    )
    lookup.index match
      case Some(index) => aliases.map(_.resolvingUnavailableSourceWith(index))
      case None =>
        if aliases.nonEmpty then logger.warning(s"Generated alias source lookup unavailable during DBPF write; aliases=${aliases.size}; " +
          "the writer will retain persisted paths and fail safely if they remain unreadable")
        aliases
