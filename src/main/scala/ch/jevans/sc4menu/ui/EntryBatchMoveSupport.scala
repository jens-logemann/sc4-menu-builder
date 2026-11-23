package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.MenuEntryRef

import java.nio.file.Path

enum EntryBatchMoveScope:
  case SamePackage
  case SameFolder

  def label: String =
    this match
      case SamePackage => I18n.text("entryEdit.batchMove.scope.sameDat")
      case SameFolder  => I18n.text("entryEdit.batchMove.scope.sameFolder")

final case class EntryBatchMoveCandidate(
    parentId: String,
    entry: MenuEntryRef,
    label: String,
    sourcePath: Option[Path],
    exemplarSourcePath: Option[Path],
    menuEditable: Boolean,
    row: Option[EntryTableRow] = None
):
  def sourceGroupingPath: Option[Path] =
    exemplarSourcePath.orElse(sourcePath)

  def toTransferEntry: EntryTransferEntry =
    EntryTransferEntry(parentId, entry, label, row)

final case class EntryBatchMoveCandidateGroup(
    scope: EntryBatchMoveScope,
    candidates: Vector[EntryBatchMoveCandidate]
)

object EntryBatchMoveSupport:
  def fromRow(row: EntryTableRow, entryRef: EntryTableRow => MenuEntryRef): EntryBatchMoveCandidate =
    EntryBatchMoveCandidate(
      parentId = row.parentId,
      entry = entryRef(row),
      label = row.entryLabel,
      sourcePath = row.sourcePath,
      exemplarSourcePath = row.exemplarSourcePath,
      menuEditable = row.menuEditable,
      row = Some(row)
    )

  def candidateGroups(
      anchor: EntryBatchMoveCandidate,
      candidates: Vector[EntryBatchMoveCandidate],
      targetParentId: String
  ): Vector[EntryBatchMoveCandidateGroup] =
    EntryBatchMoveScope.values.toVector.flatMap { scope =>
      val matches = matchingCandidates(scope, anchor, candidates, targetParentId)
      Option.when(matches.nonEmpty)(EntryBatchMoveCandidateGroup(scope, matches))
    }

  def candidates(
      scope: EntryBatchMoveScope,
      anchor: EntryTableRow,
      rows: Vector[EntryTableRow],
      targetParentId: String,
      entryRef: EntryTableRow => MenuEntryRef
  ): Vector[EntryTableRow] =
    val anchorCandidate = fromRow(anchor, entryRef)
    val rowCandidates = rows.map(fromRow(_, entryRef))
    matchingCandidates(scope, anchorCandidate, rowCandidates, targetParentId).flatMap(_.row)

  private def matchingCandidates(
      scope: EntryBatchMoveScope,
      anchor: EntryBatchMoveCandidate,
      rows: Vector[EntryBatchMoveCandidate],
      targetParentId: String
  ): Vector[EntryBatchMoveCandidate] =
    anchor.sourceGroupingPath match
      case None => Vector.empty
      case Some(anchorPath) =>
        val anchorEntry = anchor.entry
        rows
          .filter(candidate =>
            candidate.menuEditable &&
              candidate.parentId != targetParentId &&
              !(anchor.parentId == targetParentId && candidate.entry == anchorEntry) &&
              candidate.sourceGroupingPath.exists(path => matches(scope, anchorPath, path))
          )
          .distinctBy(candidate => candidate.parentId -> candidate.entry)

  private def matches(scope: EntryBatchMoveScope, anchorPath: Path, candidatePath: Path): Boolean =
    scope match
      case EntryBatchMoveScope.SamePackage =>
        SourcePathGrouping.samePackage(anchorPath, candidatePath)
      case EntryBatchMoveScope.SameFolder =>
        SourcePathGrouping.sameFolder(anchorPath, candidatePath)
end EntryBatchMoveSupport
