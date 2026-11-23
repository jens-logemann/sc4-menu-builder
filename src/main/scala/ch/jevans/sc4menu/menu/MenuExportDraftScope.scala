package ch.jevans.sc4menu.menu

object MenuExportDraftScope:
  def entryOperations(draft: MenuEditDraft): Vector[MenuEditOperation] =
    draft.operations.filter(isEntryExportOperation)

  def buttonOperations(draft: MenuEditDraft): Vector[MenuEditOperation] =
    draft.operations.filter(isButtonExportOperation)

  def isEntryExportOperation(operation: MenuEditOperation): Boolean =
    operation match
      case MenuEditOperation.Add(_, _)              => true
      case MenuEditOperation.CopySource(_, _)       => true
      case MenuEditOperation.CopyTo(_, _)           => true
      case MenuEditOperation.Move(_, _, _)          => true
      case MenuEditOperation.Remove(_, _)           => true
      case MenuEditOperation.Reorder(_, _, _, _, _) => true
      case MenuEditOperation.MoveButton(_, _, _)        => false
      case MenuEditOperation.ReorderButtons(_, _, _, _) => false

  def isButtonExportOperation(operation: MenuEditOperation): Boolean =
    operation match
      case MenuEditOperation.MoveButton(_, _, _)        => true
      case MenuEditOperation.ReorderButtons(_, _, _, _) => true
      case _                                            => false
