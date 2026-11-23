package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeRemoval, ManagedChangeScope}
import ch.jevans.sc4menu.menu.MenuEntryRef

import scala.collection.mutable

object GeneratedEntryAliasConversionSupport:
  def aliasParentIds(row: ExportPreviewRow): Vector[String] =
    aliasParentIds(row.target.preservedParents, row.target.addedParents)

  def aliasParentIds(preservedParents: Vector[String], addedParents: Vector[String]): Vector[String] =
    val distinctAdded = addedParents.distinct
    if preservedParents.nonEmpty then distinctAdded
    else distinctAdded.drop(1)

  def copyRemovalScopes(rows: Vector[ExportPreviewRow]): Vector[ManagedChangeRemoval] =
    val entriesByParent = mutable.LinkedHashMap.empty[String, mutable.LinkedHashSet[MenuEntryRef]]
    rows.foreach { row =>
      aliasParentIds(row).foreach { parentId =>
        entriesByParent
          .getOrElseUpdate(parentId, mutable.LinkedHashSet.empty)
          .add(row.target.key.entry)
      }
    }
    entriesByParent.toVector.map { case (parentId, entries) =>
      ManagedChangeRemoval(
        ManagedChangeScope.Menu(parentId, entries.toSet),
        Set(ManagedChangeKind.Copy)
      )
    }
end GeneratedEntryAliasConversionSupport
