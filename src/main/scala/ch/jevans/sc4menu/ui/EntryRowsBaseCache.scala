package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.menu.{MenuEditDraft, MenuEntryRef}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

final class EntryRowsBaseCache(maxEntries: Int = 4):
  private var version = 0L
  def revision: Long = version

  private var states: Vector[EntryRowsBaseCache.State] = Vector.empty

  def cached(input: EntryRowsBaseCache.Input): Option[EntryTableRowsBuilder.BaseRows] =
    states.find(_.matches(input)).map(_.baseRows)

  def store(input: EntryRowsBaseCache.Input, baseRows: EntryTableRowsBuilder.BaseRows): Unit =
    version += 1
    val state = EntryRowsBaseCache.State(input, baseRows)
    states = (state +: states.filterNot(_.matches(input))).take(maxEntries.max(1))

  def invalidate(): Unit =
    version += 1
    states = Vector.empty

object EntryRowsBaseCache:
  final case class Input(
      snapshotValue: MenuBuilderSnapshot,
      scope: Option[String],
      draft: MenuEditDraft,
      targetAnalysis: Option[TargetAnalysisResult],
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      managedOutputState: ManagedOutputUiState,
      draftDisplayRows: Map[MenuEntryRef, EntryTableRow],
      showRelatedFloraEntries: Boolean
  )

  private final case class State(input: Input, baseRows: EntryTableRowsBuilder.BaseRows):
    def matches(next: Input): Boolean =
      EntryRowsBaseCache.matches(input, next)

  private[ui] def matches(input: Input, next: Input): Boolean =
    (input.snapshotValue.asInstanceOf[AnyRef] eq next.snapshotValue.asInstanceOf[AnyRef]) &&
      input.scope == next.scope &&
      input.draft == next.draft &&
      sameTargetAnalysis(input.targetAnalysis, next.targetAnalysis) &&
      input.resourceEdits == next.resourceEdits &&
      input.managedOutputState.signature == next.managedOutputState.signature &&
      input.draftDisplayRows == next.draftDisplayRows &&
      input.showRelatedFloraEntries == next.showRelatedFloraEntries

  private def sameTargetAnalysis(left: Option[TargetAnalysisResult], right: Option[TargetAnalysisResult]): Boolean =
    (left, right) match
      case (Some(a), Some(b)) => a.asInstanceOf[AnyRef] eq b.asInstanceOf[AnyRef]
      case (None, None)       => true
      case _                  => false
