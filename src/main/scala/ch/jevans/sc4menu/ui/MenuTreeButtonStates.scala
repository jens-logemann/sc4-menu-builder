package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdit, ManagedProjectHealth}
import ch.jevans.sc4menu.menu.{MenuButtonDraftIndex, MenuButtonRef}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.DisplayResourceOwnerKind

object MenuTreeButtonStates:
  def withDisplayEdits(
      baseStates: Map[TgiKey, MenuTreeButtonState],
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      health: ManagedProjectHealth = ManagedProjectHealth.Empty
  ): Map[TgiKey, MenuTreeButtonState] =
    displayEditStates(baseStates.keySet, resourceEdits, health) ++ baseStates

  def activeDisplayEditedButtonTgis(
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      health: ManagedProjectHealth
  ): Set[TgiKey] =
    resourceEdits.collect {
      case edit
          if edit.target.ownerKind == DisplayResourceOwnerKind.MenuButton &&
            ExportPreviewResourceState.fromHealth(health, edit) != ExportPreviewResourceState.Satisfied =>
        edit.target.targetTgi
    }.toSet

  def withDraftButtonChanges(
      baseStates: Map[TgiKey, MenuTreeButtonState],
      draft: MenuButtonDraftIndex
  ): Map[TgiKey, MenuTreeButtonState] =
    effectiveDraftStates(draft).foldLeft(baseStates) { case (states, (tgi, state)) =>
      states.get(tgi) match
        case Some(MenuTreeButtonState.ManagedPending | MenuTreeButtonState.ManagedStaleOutput) =>
          states
        case _ =>
          states.updated(tgi, state)
    }

  private def displayEditStates(
      reservedButtonTgis: Set[TgiKey],
      resourceEdits: Vector[ManagedDisplayResourceEdit],
      health: ManagedProjectHealth
  ): Map[TgiKey, MenuTreeButtonState] =
    activeDisplayEditedButtonTgis(resourceEdits, health)
      .filterNot(reservedButtonTgis.contains)
      .map(_ -> MenuTreeButtonState.DisplayEdited)
      .toMap

  private def effectiveDraftStates(draft: MenuButtonDraftIndex): Map[TgiKey, MenuTreeButtonState] =
    (draft.movedButtons ++ draft.changedOrderButtons)
      .flatMap(ref => effectiveDraftState(draft, ref))
      .toMap

  private def effectiveDraftState(draft: MenuButtonDraftIndex, ref: MenuButtonRef): Option[(TgiKey, MenuTreeButtonState)] =
    draft.baseButtons.get(ref).flatMap { button =>
      val parentChanged =
        draft.movedButtons.contains(ref) &&
          draft.parentOf(ref) != button.parentId
      val orderChanged =
        draft.changedOrderButtons.contains(ref) &&
          draft.itemOrderOf(ref) != button.definition.itemOrderValue
      Option.when(parentChanged || orderChanged)(button.definition.entryTgi -> MenuTreeButtonState.ManagedPending)
    }
