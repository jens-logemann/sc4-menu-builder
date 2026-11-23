package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.TgiLookup
import ch.jevans.sc4menu.model.TgiKey

object MenuTreeEntrySummaryDelta:
  def applyOperations(
      summary: MenuTreeEntrySummary,
      operations: Iterable[MenuEditOperation],
      isInstalled: MenuEntryRef => Boolean
  ): Option[MenuTreeEntrySummary] =
    val installedCache = scala.collection.mutable.HashMap.empty[MenuEntryRef, Boolean]
    def cachedInstalled(entry: MenuEntryRef): Boolean =
      installedCache.getOrElseUpdate(entry, isInstalled(entry))
    val counts = scala.collection.mutable.Map.from(summary.countsByParentId)
    operations.foreach {
      case MenuEditOperation.Add(parentId, entry) =>
        adjust(counts, parentId, entry, 1, cachedInstalled)
      case MenuEditOperation.CopySource(_, _) =>
        ()
      case MenuEditOperation.CopyTo(parentId, entry) =>
        adjust(counts, parentId, entry, 1, cachedInstalled)
      case MenuEditOperation.Move(_, toParentId, entry) =>
        adjust(counts, toParentId, entry, 1, cachedInstalled)
      case MenuEditOperation.Remove(_, _) =>
        ()
      case MenuEditOperation.Reorder(_, _, _, _, _) =>
        ()
      case MenuEditOperation.MoveButton(_, _, _) =>
        ()
      case MenuEditOperation.ReorderButtons(_, _, _, _) =>
        ()
    }
    Some(MenuTreeEntrySummary(counts.toMap))

  def applyOperationsWithLookup(
      summary: MenuTreeEntrySummary,
      operations: Iterable[MenuEditOperation],
      lookup: TgiLookup
  ): Option[MenuTreeEntrySummary] =
    val operationVector = operations.toVector
    lookup.prefetch(entryTgisForInstalledLookup(operationVector))
    applyOperations(
      summary,
      operationVector,
      entry => lookup.occurrences(entry.targetTgi).nonEmpty
    )

  def affectsEntryCounts(operations: Iterable[MenuEditOperation]): Boolean =
    operations.exists {
      case MenuEditOperation.Add(_, _)         => true
      case MenuEditOperation.CopyTo(_, _)      => true
      case MenuEditOperation.Move(_, _, _)     => true
      case MenuEditOperation.Remove(_, _)      => false
      case MenuEditOperation.CopySource(_, _)       => false
      case MenuEditOperation.Reorder(_, _, _, _, _) => false
      case MenuEditOperation.MoveButton(_, _, _)    => false
      case MenuEditOperation.ReorderButtons(_, _, _, _) => false
    }

  def entriesForInstalledLookup(operations: Iterable[MenuEditOperation]): Set[MenuEntryRef] =
    operations.iterator.flatMap {
      case MenuEditOperation.Add(_, entry)       => Some(entry)
      case MenuEditOperation.CopyTo(_, entry)    => Some(entry)
      case MenuEditOperation.Move(_, _, entry)   => Some(entry)
      case MenuEditOperation.Remove(_, _)        => None
      case MenuEditOperation.CopySource(_, _)    => None
      case MenuEditOperation.Reorder(_, _, _, _, _) => None
      case MenuEditOperation.MoveButton(_, _, _)    => None
      case MenuEditOperation.ReorderButtons(_, _, _, _) => None
    }.toSet

  def entryTgisForInstalledLookup(operations: Iterable[MenuEditOperation]): Set[TgiKey] =
    entriesForInstalledLookup(operations).map(_.targetTgi)

  private def adjust(
      counts: scala.collection.mutable.Map[String, MenuTreeEntryCounts],
      parentId: String,
      entry: MenuEntryRef,
      totalDelta: Int,
      isInstalled: MenuEntryRef => Boolean
  ): Unit =
    val current = counts.getOrElse(parentId, MenuTreeEntryCounts.Empty)
    val installedDelta = if isInstalled(entry) then totalDelta else 0
    val next =
      MenuTreeEntryCounts(
        totalEntries = (current.totalEntries + totalDelta).max(0),
        installedEntries = (current.installedEntries + installedDelta).max(0)
      )
    if next == MenuTreeEntryCounts.Empty then counts -= parentId
    else counts += parentId -> next

end MenuTreeEntrySummaryDelta
