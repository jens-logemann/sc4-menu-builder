package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedGeneratedMenuButton
import ch.jevans.sc4menu.menu.{DraftAssignmentState, LocatedSubmenuButton, MenuButtonRef, MenuEditDraft, MenuEditOperation}
import ch.jevans.sc4menu.model.{Hex, TgiKey}

object ManagedTreeFilterScope:
  def parentIds(
      draft: MenuEditDraft,
      generatedButtons: Vector[ManagedGeneratedMenuButton],
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]],
      buttonStates: Map[TgiKey, MenuTreeButtonState]
  ): Set[String] =
    entryParents(draft) ++
      buttonOperationParents(draft, childrenByParentId) ++
      generatedButtonParents(generatedButtons) ++
      managedButtonParents(childrenByParentId, buttonStates)

  def defaultVisibleParentIds(
      draft: MenuEditDraft,
      generatedButtons: Vector[ManagedGeneratedMenuButton],
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]],
      buttonStates: Map[TgiKey, MenuTreeButtonState]
  ): Set[String] =
    visibleEntryParents(draft) ++
      visibleButtonOperationParents(draft, childrenByParentId) ++
      generatedButtonParents(generatedButtons) ++
      managedButtonParents(childrenByParentId, buttonStates)

  private def entryParents(draft: MenuEditDraft): Set[String] =
    val operationParents =
      draft.operations.flatMap {
        case MenuEditOperation.Add(parentId, _) =>
          Vector(parentId)
        case MenuEditOperation.CopySource(parentId, _) =>
          Vector(parentId)
        case MenuEditOperation.CopyTo(parentId, _) =>
          Vector(parentId)
        case MenuEditOperation.Move(fromParentId, toParentId, _) =>
          Vector(fromParentId, toParentId)
        case MenuEditOperation.Remove(parentId, _) =>
          Vector(parentId)
        case MenuEditOperation.Reorder(parentId, _, _, _, _) =>
          Vector(parentId)
        case MenuEditOperation.MoveButton(fromParentId, toParentId, _) =>
          Vector(fromParentId, toParentId)
        case MenuEditOperation.ReorderButtons(parentId, _, _, _) =>
          Vector(parentId)
      }.toSet
    val visibleManagedParents =
      draft.visibleAssignments.collect {
        case assignment if assignment.state != DraftAssignmentState.Existing || assignment.orderChanged =>
          assignment.parentId
      }.toSet
    val hiddenManagedParents =
      draft.hiddenAssignmentsForScope(None).map(_.parentId).toSet
    operationParents ++ visibleManagedParents ++ hiddenManagedParents

  private def visibleEntryParents(draft: MenuEditDraft): Set[String] =
    draft.operations.flatMap {
      case MenuEditOperation.Add(parentId, _) =>
        Vector(parentId)
      case MenuEditOperation.CopySource(_, _) =>
        Vector.empty
      case MenuEditOperation.CopyTo(parentId, _) =>
        Vector(parentId)
      case MenuEditOperation.Move(_, toParentId, _) =>
        Vector(toParentId)
      case MenuEditOperation.Remove(_, _) =>
        Vector.empty
      case MenuEditOperation.Reorder(parentId, _, _, _, _) =>
        Vector(parentId)
      case MenuEditOperation.MoveButton(_, _, _) =>
        Vector.empty
      case MenuEditOperation.ReorderButtons(_, _, _, _) =>
        Vector.empty
    }.toSet ++
      draft.visibleAssignments.collect {
        case assignment if assignment.state != DraftAssignmentState.Existing || assignment.orderChanged =>
          assignment.parentId
      }.toSet

  private def buttonOperationParents(
      draft: MenuEditDraft,
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]]
  ): Set[String] =
    val buttonIdByRef = resolvedButtonIds(childrenByParentId)
    draft.operations.flatMap {
      case MenuEditOperation.MoveButton(fromParentId, toParentId, button) =>
        Vector(Some(fromParentId), Some(toParentId), buttonIdByRef.get(button).flatten).flatten
      case MenuEditOperation.ReorderButtons(parentId, _, changedButtons, _) =>
        Vector(parentId) ++ changedButtons.toVector.flatMap(button => buttonIdByRef.get(button).flatten)
      case _ =>
        Vector.empty
    }.toSet

  private def visibleButtonOperationParents(
      draft: MenuEditDraft,
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]]
  ): Set[String] =
    val buttonIdByRef = resolvedButtonIds(childrenByParentId)
    draft.operations.flatMap {
      case MenuEditOperation.MoveButton(_, toParentId, button) =>
        Vector(Some(toParentId), buttonIdByRef.get(button).flatten).flatten
      case MenuEditOperation.ReorderButtons(parentId, _, changedButtons, _) =>
        Vector(parentId) ++ changedButtons.toVector.flatMap(button => buttonIdByRef.get(button).flatten)
      case _ =>
        Vector.empty
    }.toSet

  private def resolvedButtonIds(childrenByParentId: Map[String, Vector[LocatedSubmenuButton]]): Map[MenuButtonRef, Option[String]] =
    childrenByParentId.valuesIterator
      .flatMap(buttons => buttons.map(button => MenuButtonRef.from(button) -> button.id))
      .toMap

  private def generatedButtonParents(generatedButtons: Vector[ManagedGeneratedMenuButton]): Set[String] =
    generatedButtons.flatMap { generated =>
      Vector(Hex.u32(generated.button.spec.parentId), generated.button.buttonIdHex)
    }.toSet

  private def managedButtonParents(
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]],
      buttonStates: Map[TgiKey, MenuTreeButtonState]
  ): Set[String] =
    childrenByParentId.iterator.flatMap { case (parentId, buttons) =>
      buttons.flatMap { button =>
        val managed = buttonStates.contains(button.definition.entryTgi)
        Option.when(managed)(Vector(parentId) ++ button.id).getOrElse(Vector.empty)
      }
    }.toSet
end ManagedTreeFilterScope
