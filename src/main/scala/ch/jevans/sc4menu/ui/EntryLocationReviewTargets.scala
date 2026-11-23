package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedEntryLocationReviewIndex
import ch.jevans.sc4menu.menu.MenuEntryRef

object EntryLocationReviewTargets:
  def effectiveParentIds(row: EntryTableRow): Vector[String] =
    val selectableParents =
      row.menuRelationship.selectableLocations
        .map(_.parentId)
        .filter(_.nonEmpty)
        .distinct
    if row.parentId.nonEmpty && (selectableParents.isEmpty || selectableParents.contains(row.parentId)) then Vector(row.parentId)
    else selectableParents

  def targets(row: EntryTableRow): Vector[(String, MenuEntryRef)] =
    val entry = MenuEntryUiKeys.entryRef(row)
    effectiveParentIds(row).map(_ -> entry)

  def isReviewed(row: EntryTableRow, index: ManagedEntryLocationReviewIndex): Boolean =
    val entry = MenuEntryUiKeys.entryRef(row)
    val parents = effectiveParentIds(row)
    parents.nonEmpty && parents.forall(parentId => index.isReviewed(parentId, entry))
