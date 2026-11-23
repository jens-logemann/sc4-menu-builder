package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.config.TreeFilterPreferences
import ch.jevans.sc4menu.model.TgiKey

final case class MenuTreeEntryCounts(totalEntries: Int, installedEntries: Int):
  def hasEntries: Boolean = totalEntries > 0
  def hasInstalledEntries: Boolean = installedEntries > 0

object MenuTreeEntryCounts:
  val Empty: MenuTreeEntryCounts = MenuTreeEntryCounts(0, 0)

final case class MenuTreeEntrySummary(countsByParentId: Map[String, MenuTreeEntryCounts]):
  def countsFor(parentId: String): MenuTreeEntryCounts =
    countsByParentId.getOrElse(parentId, MenuTreeEntryCounts.Empty)

object MenuTreeEntrySummary:
  val Empty: MenuTreeEntrySummary = MenuTreeEntrySummary(Map.empty)

  def fromEntries(
      assignments: Vector[MenuEntryAssignment],
      installedPatchTargets: Set[TgiKey],
      blockedPatchTargets: Set[EntryDisplayKey] = Set.empty,
      vanillaEntries: VanillaMenuEntryIndex,
      floraCycles: FloraCycleIndex = FloraCycleIndex.Empty
  ): MenuTreeEntrySummary =
    val visibleAssignments =
      FloraEntryGrouper
        .patchAssignments(assignments, floraCycles, expandRelated = false)
        .rows
        .map(_.assignment)
    val countableAssignments =
      visibleAssignments.filterNot(assignment =>
        blockedPatchTargets.contains(EntryDisplayKey(assignment.itemKind, assignment.targetTgi))
      )
    val assignmentCounts =
      countableAssignments
        .groupBy(_.parentId)
        .view
        .mapValues { parentAssignments =>
          MenuTreeEntryCounts(
            totalEntries = parentAssignments.size,
            installedEntries = parentAssignments.count(assignment => installedPatchTargets.contains(assignment.targetTgi))
          )
        }
        .toMap
    val vanillaCounts =
      vanillaEntries.entries
        .groupBy(_.parentId)
        .view
        .mapValues(entries => MenuTreeEntryCounts(totalEntries = entries.size, installedEntries = entries.size))
        .toMap

    MenuTreeEntrySummary(mergeCounts(assignmentCounts, vanillaCounts))

  private def mergeCounts(
      first: Map[String, MenuTreeEntryCounts],
      second: Map[String, MenuTreeEntryCounts]
  ): Map[String, MenuTreeEntryCounts] =
    (first.keySet ++ second.keySet).map { parentId =>
      val a = first.getOrElse(parentId, MenuTreeEntryCounts.Empty)
      val b = second.getOrElse(parentId, MenuTreeEntryCounts.Empty)
      parentId -> MenuTreeEntryCounts(a.totalEntries + b.totalEntries, a.installedEntries + b.installedEntries)
    }.toMap

object MenuTreeFilter:
  def isFiltering(preferences: TreeFilterPreferences): Boolean =
    requiresEntrySummary(preferences) || preferences.showManagedOnly || preferences.showCanonicalOnly

  def requiresEntrySummary(preferences: TreeFilterPreferences): Boolean =
    preferences.hideNodesWithoutEntries ||
      preferences.hideNodesWithoutInstalledEntries ||
      (preferences.showCanonicalOnly && preferences.showMenusWithInstalledEntries)

  def parentHasMatchingEntries(
      parentId: String,
      preferences: TreeFilterPreferences,
      summary: MenuTreeEntrySummary
  ): Boolean =
    val counts = summary.countsFor(parentId)
    (!preferences.hideNodesWithoutEntries || counts.hasEntries) &&
      (!preferences.hideNodesWithoutInstalledEntries || !counts.hasEntries || counts.hasInstalledEntries)

  def keepParent(
      parentId: String,
      hasVisibleChildren: Boolean,
      preferences: TreeFilterPreferences,
      summary: Option[MenuTreeEntrySummary]
  ): Boolean =
    summary match
      case None => true
      case Some(value) =>
        !isFiltering(preferences) || hasVisibleChildren || parentHasMatchingEntries(parentId, preferences, value)
