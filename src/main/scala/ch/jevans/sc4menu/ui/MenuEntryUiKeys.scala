package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{
  DraftMenuAssignment,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuEntrySourceOrder,
  PatchedItemKind,
  PatchTargetReference
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

import java.nio.file.Path

object MenuEntryUiKeys:
  val DraftPatchFile: Path = Path.of("__sc4_menu_builder_draft__")

  def realPatchFile(assignment: MenuEntryAssignment): Option[Path] =
    Option.unless(isDraftPatchFile(assignment.patchFile))(assignment.patchFile)

  def isDraftPatchFile(path: Path): Boolean =
    path == DraftPatchFile

  def entryRef(
      itemKind: PatchedItemKind,
      targetTgi: TgiKey,
      buttonClass: Option[Int] = None
  ): MenuEntryRef =
    MenuEntryRef(itemKind, PatchTargetReference(targetTgi.gid, targetTgi.iid), buttonClass)

  def entryRef(row: EntryTableRow): MenuEntryRef =
    row.draftAssignment
      .map(_.entry)
      .getOrElse(entryRef(row.itemKind, row.targetTgi, row.patchAssignment.flatMap(_.buttonClass)))

  def rowKeys(rows: Vector[EntryTableRow]): Vector[(String, MenuEntryRef)] =
    rows.map(row => row.parentId -> entryRef(row))

  def draftAssignmentToMenuAssignment(assignment: DraftMenuAssignment): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = assignment.parentId,
      itemKind = assignment.entry.itemKind,
      buttonClass = assignment.entry.buttonClass,
      target = assignment.entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0, 0),
      patchFile = assignment.sourcePatchFile.getOrElse(DraftPatchFile),
      sourcePropertyId = submenuPropertyFor(assignment.entry.itemKind),
      sourceOrder = assignment.orderHint
        .map(order => MenuEntrySourceOrder(Int.MaxValue - 1, 0, order, 0))
        .getOrElse(MenuEntrySourceOrder.Unspecified)
    )

  def submenuPropertyFor(itemKind: PatchedItemKind): Int =
    itemKind match
      case PatchedItemKind.Building => Sc4SubmenuProperties.BuildingSubmenus
      case _                        => Sc4SubmenuProperties.ItemSubmenuParentId
