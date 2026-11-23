package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.EntryDisplayResolveOptions

object EntryAnalysisDisplayPolicy:
  def modeForEntryRows(parentId: Option[String], searchText: String): TargetAnalysisDisplayMode =
    parentId match
      case Some(_) => TargetAnalysisDisplayMode.WithIcons
      case None => TargetAnalysisDisplayMode.NamesOnly

  def optionsFor(mode: TargetAnalysisDisplayMode): EntryDisplayResolveOptions =
    mode match
      case TargetAnalysisDisplayMode.WithIcons => EntryDisplayResolveOptions.Full
      case TargetAnalysisDisplayMode.IconsOnly => EntryDisplayResolveOptions.IconsOnly
      case TargetAnalysisDisplayMode.IconImagesOnly => EntryDisplayResolveOptions.IconImagesOnly
      case TargetAnalysisDisplayMode.TextOnly  => EntryDisplayResolveOptions.TextOnly
      case TargetAnalysisDisplayMode.NamesOnly => EntryDisplayResolveOptions.NamesOnly

  def requiresAllEntryDescriptions(parentId: Option[String], searchText: String): Boolean =
    // All Entries must not trigger broad description hydration from search/detail selection.
    // Descriptions may still arrive through selected-menu analysis or explicit editor hydration.
    false
