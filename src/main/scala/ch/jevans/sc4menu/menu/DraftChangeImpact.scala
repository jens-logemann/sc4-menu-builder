package ch.jevans.sc4menu.menu

final case class DraftChangeImpact(
    parentIds: Set[String] = Set.empty,
    entries: Set[MenuEntryRef] = Set.empty,
    buttons: Set[MenuButtonRef] = Set.empty,
    globalTargetAnalysisAffected: Boolean = false
):
  def +(other: DraftChangeImpact): DraftChangeImpact =
    DraftChangeImpact(
      parentIds = parentIds ++ other.parentIds,
      entries = entries ++ other.entries,
      buttons = buttons ++ other.buttons,
      globalTargetAnalysisAffected = globalTargetAnalysisAffected || other.globalTargetAnalysisAffected
    )

object DraftChangeImpact:
  val Empty: DraftChangeImpact = DraftChangeImpact()

  def apply(operation: MenuEditOperation): DraftChangeImpact =
    operation match
      case MenuEditOperation.Add(parentId, entry) =>
        DraftChangeImpact(parentIds = Set(parentId), entries = Set(entry))

      case MenuEditOperation.CopySource(parentId, entry) =>
        DraftChangeImpact(parentIds = Set(parentId), entries = Set(entry))

      case MenuEditOperation.CopyTo(parentId, entry) =>
        DraftChangeImpact(parentIds = Set(parentId), entries = Set(entry))

      case MenuEditOperation.Move(fromParentId, toParentId, entry) =>
        DraftChangeImpact(parentIds = Set(fromParentId, toParentId), entries = Set(entry))

      case MenuEditOperation.Remove(parentId, entry) =>
        DraftChangeImpact(parentIds = Set(parentId), entries = Set(entry))

      case MenuEditOperation.Reorder(parentId, entries, _, _, _) =>
        DraftChangeImpact(parentIds = Set(parentId), entries = entries.toSet)

      case MenuEditOperation.MoveButton(fromParentId, toParentId, button) =>
        DraftChangeImpact(parentIds = Set(fromParentId, toParentId), buttons = Set(button))

      case MenuEditOperation.ReorderButtons(parentId, _, changedButtons, _) =>
        DraftChangeImpact(parentIds = Set(parentId), buttons = changedButtons)

  def combine(operations: Iterable[MenuEditOperation]): DraftChangeImpact =
    operations.foldLeft(Empty)(_ + apply(_))
