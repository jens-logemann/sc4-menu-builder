package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuEditDraft, MenuEditOperation, MenuEntryRef}
import java.time.Instant
import scala.collection.mutable
import ManagedMenuProject.{SchemaVersion, empty, changeFor, normalizeChanges, withNormalizedChanges, rebuildDraftOverlay}

/** Pure conversion of edit intent, preserving stable change identity and reversible session overlays. */
private[managed] object ManagedProjectDraftConversion:
  def fromDraft(
      projectId: String,
      draft: MenuEditDraft,
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    val operations = semanticOperations(draft.operations)
    val metadata = ManagedChangeMetadata.created(sessionId, timestamp)
    val changes = operations.zipWithIndex.map { case (operation, index) =>
      changeFor(operation, index, metadata)
    }
    withNormalizedChanges(ManagedMenuProject(SchemaVersion, projectId, Vector.empty, Vector.empty), changes, updateOutputFileName = true)

  def mergeDraft(
      projectId: String,
      existing: Option[ManagedMenuProject],
      draft: MenuEditDraft,
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    val base = existing.getOrElse(empty(projectId))
    val knownOperations = base.changes.map(_.operation.semanticKey).toSet
    val newOperations = semanticOperations(draft.operations).filterNot(operation => knownOperations.contains(operation.semanticKey))
    val metadata = ManagedChangeMetadata.created(sessionId, timestamp)
    val newChanges = newOperations.zipWithIndex.map { case (operation, index) =>
      changeFor(operation, base.changes.size + index, metadata)
    }
    withNormalizedChanges(
      base.copy(schemaVersion = SchemaVersion, projectId = base.projectId),
      base.changes ++ newChanges,
      updateOutputFileName = true
    )

  // Autosave rewrites the current app-run session but keeps earlier sessions as durable managed intent.
  def replaceSessionDraft(
      projectId: String,
      existing: Option[ManagedMenuProject],
      draft: MenuEditDraft,
      sessionId: String,
      timestamp: Instant
  ): ManagedMenuProject =
    val base = existing.getOrElse(empty(projectId))
    val baselineChanges =
      base.draftOverlay
        .map(_.baselineChanges)
        .getOrElse(base.changes.filter(change => !change.metadata.isFromSession(sessionId) || !change.operation.replacedByDraftAutosave))
    val baselineExportSets = base.draftOverlay.map(_.baselineExportSets).getOrElse(base.exportSets)
    val previousDraftChanges =
      base.draftOverlay
        .map(_.changes)
        .getOrElse(base.changes.filter(change => change.metadata.isFromSession(sessionId) && change.operation.replacedByDraftAutosave))
    val preservedDraftChanges =
      previousDraftChanges.filter(change => !change.metadata.isFromSession(sessionId) || !change.operation.replacedByDraftAutosave)
    val currentChangesByOperation =
      previousDraftChanges
        .filter(change => change.metadata.isFromSession(sessionId) && change.operation.replacedByDraftAutosave)
        .groupBy(_.operation.semanticKey)
        .view
        .mapValues(changes => mutable.Queue.from(changes))
        .toMap
    val preservedProjectedOperations =
      normalizeChanges(baselineChanges ++ preservedDraftChanges).flatMap(change => replayedDraftOperation(change.operation))
    val currentOperations =
      operationsAfterPreservedOperations(
        semanticOperations(draft.operations),
        preservedProjectedOperations
      )
    val metadata = ManagedChangeMetadata.created(sessionId, timestamp)
    val currentChanges = currentOperations.zipWithIndex.map { case (operation, index) =>
      currentChangesByOperation
        .get(operation.semanticKey)
        .filter(_.nonEmpty)
        .map(_.dequeue())
        .getOrElse(changeFor(operation, baselineChanges.size + preservedDraftChanges.size + index, metadata))
    }
    val currentChangesById = currentChanges.map(change => change.id -> change).toMap
    val retainedDraftChanges =
      previousDraftChanges.flatMap { change =>
        if change.metadata.isFromSession(sessionId) && change.operation.replacedByDraftAutosave then currentChangesById.get(change.id)
        else Some(change)
      }
    val retainedIds = retainedDraftChanges.map(_.id).toSet
    val nextDraftChanges = retainedDraftChanges ++ currentChanges.filterNot(change => retainedIds.contains(change.id))
    rebuildDraftOverlay(
      base.copy(schemaVersion = SchemaVersion, projectId = base.projectId),
      ManagedDraftOverlay(
        baselineChanges = baselineChanges,
        baselineExportSets = baselineExportSets,
        changes = nextDraftChanges
      )
    )

  private def operationsAfterPreservedOperations(
      draftOperations: Vector[ManagedMenuOperation],
      preservedOperations: Vector[ManagedMenuOperation]
  ): Vector[ManagedMenuOperation] =
    // The UI may replay preserved managed intent in table/tree order, not in project-file order.
    // Treat preserved operations as a multiset so autosave only records genuinely new intent.
    val remainingPreserved = mutable.Map.empty[String, Int]
    preservedOperations.foreach { operation =>
      val key = operation.semanticKey
      remainingPreserved.update(key, remainingPreserved.getOrElse(key, 0) + 1)
    }
    draftOperations.filterNot { operation =>
      val key = operation.semanticKey
      remainingPreserved.get(key) match
        case Some(count) if count > 1 =>
          remainingPreserved.update(key, count - 1)
          true
        case Some(_) =>
          remainingPreserved.remove(key)
          true
        case None =>
          false
    }

  private def replayedDraftOperation(operation: ManagedMenuOperation): Option[ManagedMenuOperation] =
    operation match
      case ManagedMenuOperation.CreateEntryAlias(alias) =>
        Some(ManagedMenuOperation.AddAssignment(alias.targetParentIdHex, alias.entryRef))
      case _ if operation.replacedByDraftAutosave =>
        Some(operation)
      case _ =>
        None

  private def semanticOperations(operations: Vector[MenuEditOperation]): Vector[ManagedMenuOperation] =
    val result = mutable.ArrayBuffer.empty[ManagedMenuOperation]
    val copySources = mutable.Map.empty[MenuEntryRef, mutable.Queue[String]]

    operations.foreach {
      case MenuEditOperation.Add(parentId, entry) =>
        result += ManagedMenuOperation.AddAssignment(parentId, entry)
      case MenuEditOperation.CopySource(parentId, entry) =>
        copySources.getOrElseUpdate(entry, mutable.Queue.empty).enqueue(parentId)
      case MenuEditOperation.CopyTo(targetParentId, entry) =>
        val sourceParentId = copySources.get(entry).filter(_.nonEmpty).map(_.dequeue()).getOrElse(targetParentId)
        result += ManagedMenuOperation.CopyAssignment(sourceParentId, targetParentId, entry)
      case MenuEditOperation.Move(sourceParentId, targetParentId, entry) =>
        result += ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, entry)
      case MenuEditOperation.Remove(parentId, entry) =>
        result += ManagedMenuOperation.RemoveAssignment(parentId, entry)
      case MenuEditOperation.Reorder(parentId, entries, changedEntries, orderValues, origin) =>
        result += ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, origin)
      case MenuEditOperation.MoveButton(sourceParentId, targetParentId, button) =>
        result += ManagedMenuOperation.MoveButton(sourceParentId, targetParentId, button)
      case MenuEditOperation.ReorderButtons(parentId, buttons, changedButtons, orderValues) =>
        result += ManagedMenuOperation.ReorderButtons(parentId, buttons, changedButtons, orderValues)
    }

    result.toVector
