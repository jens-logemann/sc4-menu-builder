package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.EntryRowSearchIndex

/** Captured miss-path inputs. No cache lookup, resource enumeration or row work occurs at construction. */
final case class EntryRowsBuildPlan(
    input: EntryTableRowsBuilder.Input,
    cachedBaseRows: Option[EntryTableRowsBuilder.BaseRows],
    persistentSnapshotIndex: Option[EntryRowSearchIndex],
    shouldPersistRowSearch: Boolean
):
  def run(operations: EntryRowsBuildOperations, isCancelled: () => Boolean): EntryRowsRefreshController.Result =
    val cancellableInput = input.copy(isCancelled = isCancelled)
    val persistentSnapshotBaseRows = persistentSnapshotIndex.flatMap(operations.materializeSnapshot)
    val baseRowsForBuild = cachedBaseRows.orElse(persistentSnapshotBaseRows)
    val result = baseRowsForBuild match
      case Some(baseRows) => operations.projectRows(baseRows, cancellableInput)
      case None           => operations.buildRows(cancellableInput)
    val savedSearchIndex =
      if shouldPersistRowSearch then operations.saveSearchIndex(result)
      else None
    EntryRowsRefreshController.Result(result, savedSearchIndex, persistentSnapshotBaseRows.nonEmpty)

/** Existing row algorithms and IO owners, called only by the background plan. */
trait EntryRowsBuildOperations:
  def materializeSnapshot(index: EntryRowSearchIndex): Option[EntryTableRowsBuilder.BaseRows]
  def buildRows(input: EntryTableRowsBuilder.Input): EntryTableRowsBuilder.Result = EntryTableRowsBuilder.build(input)
  def projectRows(baseRows: EntryTableRowsBuilder.BaseRows, input: EntryTableRowsBuilder.Input): EntryTableRowsBuilder.Result =
    EntryTableRowsBuilder.projectRows(baseRows, input)
  def saveSearchIndex(result: EntryTableRowsBuilder.Result): Option[EntryRowSearchIndex]
