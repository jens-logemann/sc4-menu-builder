package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuEntryRef, MenuPlacementChangeKind, MenuPlacementOrderTrigger, MenuReorderOrigin}
import java.time.Instant
import scala.collection.mutable

/** Ordered pure compaction and derived-order repair of managed changes. */
private[managed] object ManagedProjectChangeNormalization:
  def normalizeChanges(changes: Vector[ManagedMenuChange]): Vector[ManagedMenuChange] =
    compactDuplicateSemanticChanges(
      compactRemovesOfManagedPlacements(
        compactActiveMoveChains(changes)
      )
    )

  private def compactActiveMoveChains(changes: Vector[ManagedMenuChange]): Vector[ManagedMenuChange] =
    val result = mutable.ArrayBuffer.empty[ManagedMenuChange]
    changes.foreach { change =>
      activeMove(change) match
        case Some((sourceParentId, targetParentId, entry)) if sourceParentId == targetParentId =>
          ()
        case Some((sourceParentId, targetParentId, entry)) =>
          val previousIndex =
            result.lastIndexWhere(candidate =>
              activeMove(candidate).exists { case (_, _, previousEntry) =>
                ManagedMenuOperation.sameEntry(previousEntry, entry)
              }
            )
          if previousIndex < 0 then result += change
          else
            val previous = result(previousIndex)
            activeMove(previous) match
              case Some((previousSourceParentId, previousTargetParentId, _)) if previousTargetParentId == sourceParentId =>
                if previousSourceParentId == targetParentId then
                  result.remove(previousIndex)
                else
                  result.update(
                    previousIndex,
                    change.copy(operation = ManagedMenuOperation.MoveAssignment(previousSourceParentId, targetParentId, entry))
                  )
              case _ =>
                result += change
        case None =>
          result += change
    }
    result.toVector

  private def compactDuplicateSemanticChanges(changes: Vector[ManagedMenuChange]): Vector[ManagedMenuChange] =
    val seen = mutable.Set.empty[String]
    changes.filter { change =>
      val key = change.operation.semanticKey
      if seen.contains(key) then false
      else
        seen += key
        true
    }

  private def compactRemovesOfManagedPlacements(changes: Vector[ManagedMenuChange]): Vector[ManagedMenuChange] =
    val result = mutable.ArrayBuffer.empty[ManagedMenuChange]
    changes.foreach { change =>
      change.operation match
        case ManagedMenuOperation.RemoveAssignment(parentId, entry) if change.enabled =>
          val canceledIndexes =
            result.indices.filter(index => createsManagedPlacement(result(index), parentId, entry)).toVector
          if canceledIndexes.isEmpty then result += change
          else
            val canceledTriggers =
              canceledIndexes.flatMap(index => placementOrderTrigger(result(index).operation))
            canceledIndexes.reverse.foreach(result.remove)
            removeDerivedOrderTriggers(result, canceledTriggers.toVector)
        case _ =>
          result += change
    }
    result.toVector

  private def createsManagedPlacement(change: ManagedMenuChange, parentId: String, entry: MenuEntryRef): Boolean =
    change.enabled &&
      (
        change.operation match
          case ManagedMenuOperation.AddAssignment(candidateParentId, candidateEntry) =>
            candidateParentId == parentId && ManagedMenuOperation.sameEntry(candidateEntry, entry)
          case ManagedMenuOperation.CopyAssignment(_, targetParentId, candidateEntry) =>
            targetParentId == parentId && ManagedMenuOperation.sameEntry(candidateEntry, entry)
          case ManagedMenuOperation.MoveAssignment(_, targetParentId, candidateEntry) =>
            targetParentId == parentId && ManagedMenuOperation.sameEntry(candidateEntry, entry)
          case ManagedMenuOperation.CreateEntryAlias(alias) =>
            alias.targetParentIdHex == parentId && ManagedMenuOperation.sameEntry(alias.entryRef, entry)
          case _ =>
            false
      )

  private def placementOrderTrigger(operation: ManagedMenuOperation): Option[MenuPlacementOrderTrigger] =
    operation match
      case ManagedMenuOperation.CopyAssignment(sourceParentId, targetParentId, entry) =>
        Some(MenuPlacementOrderTrigger(MenuPlacementChangeKind.Copy, sourceParentId, targetParentId, entry))
      case ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, entry) =>
        Some(MenuPlacementOrderTrigger(MenuPlacementChangeKind.Move, sourceParentId, targetParentId, entry))
      case _ =>
        None

  private def removeDerivedOrderTriggers(
      changes: mutable.ArrayBuffer[ManagedMenuChange],
      removedTriggers: Vector[MenuPlacementOrderTrigger]
  ): Unit =
    if removedTriggers.nonEmpty then
      val removedTriggerSet = removedTriggers.toSet
      changes.indices.reverse.foreach { index =>
        changes(index).operation match
          case ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, MenuReorderOrigin.DerivedFromPlacement(triggers)) =>
            val triggersToRemove = triggers.filter(removedTriggerSet.contains)
            if triggersToRemove.nonEmpty then
              updateDerivedReorder(
                changes(index),
                parentId,
                entries,
                changedEntries,
                orderValues,
                triggers,
                triggersToRemove,
                changes(index).metadata.updatedAt
              ) match
                case ChangeRemovalTransform.Keep(nextChange) =>
                  changes.update(index, nextChange)
                case ChangeRemovalTransform.Update(nextChange) =>
                  changes.update(index, nextChange)
                case ChangeRemovalTransform.Remove =>
                  changes.remove(index)
          case _ =>
            ()
      }

  def updateDerivedReorder(
      change: ManagedMenuChange,
      parentId: String,
      entries: Vector[MenuEntryRef],
      changedEntries: Set[MenuEntryRef],
      orderValues: Vector[Int],
      triggers: Vector[MenuPlacementOrderTrigger],
      removedTriggers: Vector[MenuPlacementOrderTrigger],
      timestamp: Instant
  ): ChangeRemovalTransform =
    if removedTriggers.isEmpty then ChangeRemovalTransform.Keep(change)
    else
      val removedEntries = removedTriggers.map(_.entry).toSet
      val remainingTriggers = triggers.filterNot(removedTriggers.toSet)
      if remainingTriggers.isEmpty then ChangeRemovalTransform.Remove
      else
        ChangeRemovalTransform.Update(
          change.copy(
            operation = ManagedMenuOperation.Reorder(
              parentId,
              entries.filterNot(entry => removedEntries.exists(ManagedMenuOperation.sameEntry(_, entry))),
              changedEntries.filterNot(entry => removedEntries.exists(ManagedMenuOperation.sameEntry(_, entry))),
              orderValuesForRemainingEntries(entries, orderValues, removedEntries),
              MenuReorderOrigin.DerivedFromPlacement(remainingTriggers)
            ),
            metadata = change.metadata.copy(updatedAt = timestamp)
          )
        )

  private def orderValuesForRemainingEntries(
      entries: Vector[MenuEntryRef],
      orderValues: Vector[Int],
      removedEntries: Set[MenuEntryRef]
  ): Vector[Int] =
    entries
      .zip(orderValues.padTo(entries.size, 0))
      .filterNot { case (entry, _) => removedEntries.exists(ManagedMenuOperation.sameEntry(_, entry)) }
      .map(_._2)

  private def activeMove(change: ManagedMenuChange): Option[(String, String, MenuEntryRef)] =
    change.operation match
      case ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, entry) if change.enabled =>
        Some((sourceParentId, targetParentId, entry))
      case _ =>
        None

private[managed] enum ChangeRemovalTransform:
  case Keep(change: ManagedMenuChange)
  case Update(change: ManagedMenuChange)
  case Remove
