package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.LocatedSubmenuButton
import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.Path
import java.util.Locale

enum IconBuilderSourceKind:
  case MenuTree
  case Entry

enum IconBuilderSourceFilter:
  case SameMenu
  case EntriesInMenu
  case MenuTree
  case CanonicalSource
  case Entry
  case SameDirectory
  case SameDat
  case SelectedEntries

  def label: String =
    this match
      case SameMenu        => I18n.text("iconSource.filter.sameMenu")
      case EntriesInMenu   => I18n.text("iconSource.filter.entriesInMenu")
      case MenuTree        => I18n.text("iconSource.filter.menuTree")
      case CanonicalSource => I18n.text("iconSource.filter.canonicalSource")
      case Entry           => I18n.text("iconSource.filter.entry")
      case SameDirectory   => I18n.text("iconSource.filter.sameDirectory")
      case SameDat         => I18n.text("iconSource.filter.sameDat")
      case SelectedEntries => I18n.text("iconSource.filter.selectedEntries")

  def tooltip: String =
    this match
      case SameMenu        => I18n.text("iconSource.filter.sameMenu.tooltip")
      case EntriesInMenu   => I18n.text("iconSource.filter.entriesInMenu.tooltip")
      case MenuTree        => I18n.text("iconSource.filter.menuTree.tooltip")
      case CanonicalSource => I18n.text("iconSource.filter.canonicalSource.tooltip")
      case Entry           => I18n.text("iconSource.filter.entry.tooltip")
      case SameDirectory   => I18n.text("iconSource.filter.sameDirectory.tooltip")
      case SameDat         => I18n.text("iconSource.filter.sameDat.tooltip")
      case SelectedEntries => I18n.text("iconSource.filter.selectedEntries.tooltip")

final case class IconBuilderSourceContext(
    menuId: Option[String] = None,
    sourcePath: Option[Path] = None,
    currentOwnerTgi: Option[TgiKey] = None,
    selectedEntryOwners: Set[TgiKey] = Set.empty,
    defaultFilters: Set[IconBuilderSourceFilter] = Set.empty
):
  val normalizedMenuId: Option[String] =
    menuId.map(IconBuilderSourceMenuId.normalized)
  val normalizedSourcePath: Option[String] =
    sourcePath.map(SourcePathGrouping.normalized)
  val normalizedSourceDirectories: Set[String] =
    sourcePath.toSet.flatMap(SourcePathGrouping.normalizedFolderKeys)
  val normalizedSourceDirectory: Option[String] =
    normalizedSourceDirectories.headOption

object IconBuilderSourceContext:
  def forMenuButton(button: LocatedSubmenuButton): IconBuilderSourceContext =
    IconBuilderSourceContext(
      menuId = button.id.orElse(button.definition.parentId),
      sourcePath = Some(button.relativePath),
      currentOwnerTgi = Some(button.definition.entryTgi),
      defaultFilters = Set(IconBuilderSourceFilter.SameMenu)
    )

final case class IconBuilderSource(
    label: String,
    detail: String,
    icon: ImageResourceSnapshot,
    ownerTgi: Option[TgiKey] = None,
    searchTerms: Vector[String] = Vector.empty,
    kind: IconBuilderSourceKind = IconBuilderSourceKind.Entry,
    menuIds: Set[String] = Set.empty,
    sourcePath: Option[Path] = None,
    sourcePaths: Set[Path] = Set.empty,
    canonicalSourceIcon: Boolean = false
):
  lazy val allSourcePaths: Set[Path] =
    sourcePaths ++ sourcePath.toSet

  lazy val searchText: String =
    (
      Vector(label, detail, icon.entryTgi.display) ++
        ownerTgi.map(_.display) ++
        allSourcePaths.toVector.map(_.toString) ++
        searchTerms
    )
      .mkString(" ")
      .toLowerCase(Locale.ROOT)

  lazy val normalizedMenuIds: Set[String] =
    menuIds.map(IconBuilderSourceMenuId.normalized)

  lazy val normalizedSourcePath: Option[String] =
    sourcePath.map(SourcePathGrouping.normalized)
  lazy val normalizedSourceDirectory: Option[String] =
    normalizedSourceDirectories.headOption
  lazy val normalizedSourcePaths: Set[String] =
    allSourcePaths.map(SourcePathGrouping.normalized)
  lazy val normalizedSourceDirectories: Set[String] =
    allSourcePaths.flatMap(SourcePathGrouping.normalizedFolderKeys)

object IconBuilderSource:
  final case class IdentityKey(
      kind: IconBuilderSourceKind,
      ownerOrIconTgi: TgiKey,
      iconTgi: TgiKey,
      ownerlessLabel: Option[String]
  )

  def fromRows(rows: Iterable[EntryTableRow]): Vector[IconBuilderSource] =
    unique(
      rows.toVector.flatMap { row =>
        row.displayIcon.filter(_.bytes.nonEmpty).map { icon =>
          IconBuilderSource(
            label = row.displayLabel,
            detail = I18n.text("iconSource.detail.menuEntry", row.menuLabel, row.kindLabel),
            icon = icon,
            ownerTgi = Some(row.targetTgi),
            searchTerms = Vector(row.parentId, row.kindLabel, row.sourceLabel) ++ row.sourceGroupingPath.map(_.toString),
            kind = IconBuilderSourceKind.Entry,
            menuIds = Set(row.parentId),
            sourcePath = row.sourceGroupingPath
          )
        }
      }
    )

  def unique(sources: Iterable[IconBuilderSource]): Vector[IconBuilderSource] =
    val result = scala.collection.mutable.LinkedHashMap.empty[IdentityKey, IconBuilderSource]
    sources.foreach { source =>
      val key = identityKey(source)
      if source.icon.bytes.nonEmpty then
        result.updateWith(key) {
          case Some(existing) => Some(merge(existing, source))
          case None => Some(source)
        }
    }
    result.values.toVector

  def identityKey(source: IconBuilderSource): IdentityKey =
    IdentityKey(
      kind = source.kind,
      ownerOrIconTgi = source.ownerTgi.getOrElse(source.icon.entryTgi),
      iconTgi = source.icon.entryTgi,
      ownerlessLabel = Option.when(source.ownerTgi.isEmpty)(source.label)
    )

  private def merge(existing: IconBuilderSource, source: IconBuilderSource): IconBuilderSource =
    val preferred =
      if labelQuality(source) > labelQuality(existing) then source else existing
    val other = if preferred eq existing then source else existing
    preferred.copy(
      menuIds = existing.menuIds ++ source.menuIds,
      searchTerms = (existing.searchTerms ++ source.searchTerms).distinct,
      sourcePath = preferred.sourcePath.orElse(other.sourcePath),
      sourcePaths = existing.allSourcePaths ++ source.allSourcePaths,
      canonicalSourceIcon = existing.canonicalSourceIcon || source.canonicalSourceIcon
    )

  private def labelQuality(source: IconBuilderSource): Int =
    val label = source.label.trim
    if label.isEmpty then 0
    else
      source.ownerTgi match
        case Some(owner) if label.equalsIgnoreCase(owner.display) => 1
        case _                                                    => 2
end IconBuilderSource

final case class IconBuilderSourceFilterState(
    activeFilters: Set[IconBuilderSourceFilter] = Set.empty
):
  def activeCount: Int = activeFilters.size
  def withFilter(filter: IconBuilderSourceFilter, selected: Boolean): IconBuilderSourceFilterState =
    if selected then copy(activeFilters = activeFilters + filter)
    else copy(activeFilters = activeFilters - filter)

final case class IconBuilderSourceFilterPreference(
    filter: IconBuilderSourceFilter,
    whenFilterHasSources: IconBuilderSourceFilter
)

final case class IconBuilderSourceFilterResult(
    sources: Vector[IconBuilderSource],
    totalSourceCount: Int,
    filterCounts: Map[IconBuilderSourceFilter, Int]
):
  def filteredCount: Int = sources.size

object IconBuilderSourceIndex:
  def apply(sources: Vector[IconBuilderSource]): IconBuilderSourceIndex =
    new IconBuilderSourceIndex(sources)

final class IconBuilderSourceIndex private (sources: Vector[IconBuilderSource]):
  private final case class IndexedSource(source: IconBuilderSource, searchText: String)
  private val indexed = sources.map(source => IndexedSource(source, source.searchText))

  def filter(
      query: String,
      state: IconBuilderSourceFilterState,
      context: IconBuilderSourceContext
  ): IconBuilderSourceFilterResult =
    val effectiveState = pruneState(state, context)
    val searchQuery = SearchTextQuery.fromUserInput(query)
    val filtered =
      indexed.collect {
        case indexedSource
            if searchQuery.matchesNormalized(indexedSource.searchText) &&
              matchesActiveFilters(indexedSource.source, effectiveState, context) =>
          indexedSource.source
      }
    IconBuilderSourceFilterResult(
      sources = filtered,
      totalSourceCount = sources.size,
      filterCounts = offeredFilterCounts(context)
    )

  def filterCounts(context: IconBuilderSourceContext): Map[IconBuilderSourceFilter, Int] =
    IconBuilderSourceFilter.values
      .map(filter => filter -> indexed.count(source => matchesFilter(source.source, filter, context)))
      .toMap

  def offeredFilterCounts(context: IconBuilderSourceContext): Map[IconBuilderSourceFilter, Int] =
    val usefulCounts = usefulFilterCounts(context)
    filterCounts(context).filter { case (filter, _) => usefulCounts.getOrElse(filter, 0) > 0 }

  def pruneState(state: IconBuilderSourceFilterState, context: IconBuilderSourceContext): IconBuilderSourceFilterState =
    val availableFilters = usefulFilterCounts(context).keySet
    state.copy(activeFilters = state.activeFilters.intersect(availableFilters))

  def applyPreferredDefaultFilter(
      state: IconBuilderSourceFilterState,
      context: IconBuilderSourceContext,
      preference: IconBuilderSourceFilterPreference
  ): IconBuilderSourceFilterState =
    if state.activeFilters.nonEmpty && !state.activeFilters.subsetOf(context.defaultFilters) then state
    else
      val counts = offeredFilterCounts(context)
      val hasPreferred = counts.getOrElse(preference.filter, 0) > 0
      val hasRequiredSources = counts.getOrElse(preference.whenFilterHasSources, 0) > 0
      if hasPreferred && hasRequiredSources then state.withFilter(preference.filter, selected = true)
      else state

  private def usefulFilterCounts(context: IconBuilderSourceContext): Map[IconBuilderSourceFilter, Int] =
    IconBuilderSourceFilter.values
      .map(filter => filter -> indexed.count(source => matchesUsefulFilterSource(source.source, filter, context)))
      .filter(_._2 > 0)
      .toMap

  private def matchesActiveFilters(
      source: IconBuilderSource,
      state: IconBuilderSourceFilterState,
      context: IconBuilderSourceContext
  ): Boolean =
    state.activeFilters.isEmpty || state.activeFilters.exists(matchesFilter(source, _, context))

  private def matchesUsefulFilterSource(
      source: IconBuilderSource,
      filter: IconBuilderSourceFilter,
      context: IconBuilderSourceContext
  ): Boolean =
    matchesFilter(source, filter, context) && !isCurrentSource(source, context)

  private def isCurrentSource(source: IconBuilderSource, context: IconBuilderSourceContext): Boolean =
    context.currentOwnerTgi.exists(current => source.ownerTgi.contains(current))

  private def matchesFilter(
      source: IconBuilderSource,
      filter: IconBuilderSourceFilter,
      context: IconBuilderSourceContext
  ): Boolean =
    filter match
      case IconBuilderSourceFilter.SameMenu =>
        context.normalizedMenuId.exists(source.normalizedMenuIds.contains)
      case IconBuilderSourceFilter.EntriesInMenu =>
        source.kind == IconBuilderSourceKind.Entry &&
          context.normalizedMenuId.exists(source.normalizedMenuIds.contains)
      case IconBuilderSourceFilter.MenuTree =>
        source.kind == IconBuilderSourceKind.MenuTree
      case IconBuilderSourceFilter.CanonicalSource =>
        source.canonicalSourceIcon
      case IconBuilderSourceFilter.Entry =>
        source.kind == IconBuilderSourceKind.Entry
      case IconBuilderSourceFilter.SameDirectory =>
        context.normalizedSourceDirectories.exists(source.normalizedSourceDirectories.contains)
      case IconBuilderSourceFilter.SameDat =>
        context.normalizedSourcePath.exists(source.normalizedSourcePaths.contains)
      case IconBuilderSourceFilter.SelectedEntries =>
        source.kind == IconBuilderSourceKind.Entry &&
          source.ownerTgi.exists(context.selectedEntryOwners.contains)

private object IconBuilderSourceMenuId:
  def normalized(menuId: String): String =
    menuId.trim.toLowerCase(Locale.ROOT)
