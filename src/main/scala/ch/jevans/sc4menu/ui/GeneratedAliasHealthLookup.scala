package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.TgiLookup
import ch.jevans.sc4menu.model.TgiKey

enum GeneratedAliasHealthLookupSource:
  case NotRequired
  case LoadedMetadata
  case CurrentPluginAnalysis
  case ImplicitExportBaseline
  case PluginGraphCache
  case Deferred

  def label: String =
    this match
      case NotRequired            => "not-required"
      case LoadedMetadata         => "loaded-metadata"
      case CurrentPluginAnalysis  => "current-plugin-analysis"
      case ImplicitExportBaseline => "implicit-export-baseline"
      case PluginGraphCache       => "plugin-graph-cache"
      case Deferred               => "deferred"

final case class GeneratedAliasHealthLookup(
    index: Option[TgiLookup],
    source: GeneratedAliasHealthLookupSource,
    sourceTgiCount: Int
):
  def deferred: Boolean =
    source == GeneratedAliasHealthLookupSource.Deferred

object GeneratedAliasHealthLookup:
  def notRequired: GeneratedAliasHealthLookup =
    GeneratedAliasHealthLookup(None, GeneratedAliasHealthLookupSource.NotRequired, 0)

  def select(
      sourceTgis: Set[TgiKey],
      loadedMetadata: Option[TgiLookup],
      currentPluginAnalysis: Option[TgiLookup],
      implicitExportBaseline: Option[TgiLookup],
      loadPluginGraph: () => Option[TgiLookup]
  ): GeneratedAliasHealthLookup =
    if sourceTgis.isEmpty then notRequired
    else
      val selected =
        loadedMetadata
          .map(GeneratedAliasHealthLookupSource.LoadedMetadata -> _)
          .orElse(currentPluginAnalysis.map(GeneratedAliasHealthLookupSource.CurrentPluginAnalysis -> _))
          .orElse(implicitExportBaseline.map(GeneratedAliasHealthLookupSource.ImplicitExportBaseline -> _))
          .orElse(loadPluginGraph().map(GeneratedAliasHealthLookupSource.PluginGraphCache -> _))

      selected match
        case Some((source, index)) =>
          index.prefetch(sourceTgis)
          GeneratedAliasHealthLookup(Some(index), source, sourceTgis.size)
        case None =>
          GeneratedAliasHealthLookup(None, GeneratedAliasHealthLookupSource.Deferred, sourceTgis.size)
end GeneratedAliasHealthLookup
