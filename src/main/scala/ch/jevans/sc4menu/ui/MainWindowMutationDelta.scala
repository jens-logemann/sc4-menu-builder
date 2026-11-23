package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedChangeRemovalResult, ManagedMenuChange, ManagedMenuOperation}
import ch.jevans.sc4menu.menu.{DraftChangeImpact, MenuButtonRef, MenuEntryRef}
import ch.jevans.sc4menu.model.Hex
import ch.jevans.sc4menu.resource.{DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}

final case class MainWindowMutationDelta(
    parentIds: Set[String] = Set.empty,
    entries: Set[MenuEntryRef] = Set.empty,
    buttons: Set[MenuButtonRef] = Set.empty,
    resourceTargets: Set[DisplayResourceTarget] = Set.empty,
    entryPlacementOrOrderAffected: Boolean = false,
    entryDisplayAffected: Boolean = false,
    entryMenuLabelsAffected: Boolean = false,
    buttonTopologyAffected: Boolean = false,
    buttonDisplayAffected: Boolean = false,
    buttonIconPossiblyAffected: Boolean = false
):
  def +(other: MainWindowMutationDelta): MainWindowMutationDelta =
    MainWindowMutationDelta(
      parentIds = parentIds ++ other.parentIds,
      entries = entries ++ other.entries,
      buttons = buttons ++ other.buttons,
      resourceTargets = resourceTargets ++ other.resourceTargets,
      entryPlacementOrOrderAffected = entryPlacementOrOrderAffected || other.entryPlacementOrOrderAffected,
      entryDisplayAffected = entryDisplayAffected || other.entryDisplayAffected,
      entryMenuLabelsAffected = entryMenuLabelsAffected || other.entryMenuLabelsAffected,
      buttonTopologyAffected = buttonTopologyAffected || other.buttonTopologyAffected,
      buttonDisplayAffected = buttonDisplayAffected || other.buttonDisplayAffected,
      buttonIconPossiblyAffected = buttonIconPossiblyAffected || other.buttonIconPossiblyAffected
    )

  def affectsEntryRows: Boolean =
    entryPlacementOrOrderAffected || entryDisplayAffected || entryMenuLabelsAffected

  def affectsTree: Boolean =
    buttonTopologyAffected || buttonDisplayAffected

  def affectsEntryAnalysis: Boolean =
    entryPlacementOrOrderAffected

  def toDraftImpact: DraftChangeImpact =
    DraftChangeImpact(parentIds = parentIds, entries = entries, buttons = buttons)

object MainWindowMutationDelta:
  val Empty: MainWindowMutationDelta = MainWindowMutationDelta()

  def fromDraftImpact(impact: DraftChangeImpact): MainWindowMutationDelta =
    MainWindowMutationDelta(
      parentIds = impact.parentIds,
      entries = impact.entries,
      buttons = impact.buttons,
      entryPlacementOrOrderAffected = impact.entries.nonEmpty,
      buttonTopologyAffected = impact.buttons.nonEmpty
    )

  def fromRemovalResult(result: ManagedChangeRemovalResult): MainWindowMutationDelta =
    fromManagedChanges(result.removedChanges ++ result.updatedChanges)

  def fromManagedChanges(changes: Iterable[ManagedMenuChange]): MainWindowMutationDelta =
    changes.foldLeft(Empty) { (delta, change) =>
      delta + fromManagedOperation(change.operation)
    }

  def fromManagedOperation(operation: ManagedMenuOperation): MainWindowMutationDelta =
    operation match
      case ManagedMenuOperation.AddAssignment(parentId, entry) =>
        entryChange(Set(parentId), Set(entry))
      case ManagedMenuOperation.CopyAssignment(sourceParentId, targetParentId, entry) =>
        entryChange(Set(sourceParentId, targetParentId), Set(entry))
      case ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, entry) =>
        entryChange(Set(sourceParentId, targetParentId), Set(entry))
      case ManagedMenuOperation.RemoveAssignment(parentId, entry) =>
        entryChange(Set(parentId), Set(entry))
      case ManagedMenuOperation.Reorder(parentId, _, changedEntries, _, origin) =>
        entryChange(Set(parentId) ++ operation.parentIds, changedEntries ++ origin.triggerEntries)
      case ManagedMenuOperation.OrphanAssignment(previousParentId, entry, removedButton) =>
        entryChange(Set(previousParentId), Set(entry)).copy(buttons = Set(removedButton))
      case ManagedMenuOperation.EditDisplayResources(target, _, edits) =>
        resourceChange(target, edits)
      case ManagedMenuOperation.CreateButton(button) =>
        MainWindowMutationDelta(
          parentIds = Set(Hex.u32(button.spec.parentId), button.buttonIdHex),
          buttons = Set(MenuButtonRef(button.entryTgi)),
          buttonTopologyAffected = true,
          buttonDisplayAffected = true,
          buttonIconPossiblyAffected = true
        )
      case ManagedMenuOperation.CreateEntryAlias(alias) =>
        entryChange(Set(alias.targetParentIdHex), Set(alias.entryRef))
      case ManagedMenuOperation.MoveButton(sourceParentId, targetParentId, button) =>
        MainWindowMutationDelta(
          parentIds = Set(sourceParentId, targetParentId),
          buttons = Set(button),
          buttonTopologyAffected = true
        )
      case ManagedMenuOperation.ReorderButtons(parentId, _, changedButtons, _) =>
        MainWindowMutationDelta(
          parentIds = Set(parentId),
          buttons = changedButtons,
          buttonTopologyAffected = true
        )

  private def entryChange(parentIds: Set[String], entries: Set[MenuEntryRef]): MainWindowMutationDelta =
    MainWindowMutationDelta(
      parentIds = parentIds,
      entries = entries,
      entryPlacementOrOrderAffected = true
    )

  private def resourceChange(target: DisplayResourceTarget, edits: Vector[DisplayResourceEdit]): MainWindowMutationDelta =
    target.ownerKind match
      case DisplayResourceOwnerKind.Entry =>
        MainWindowMutationDelta(
          entries = Set.empty,
          resourceTargets = Set(target),
          entryDisplayAffected = true
        )
      case DisplayResourceOwnerKind.MenuButton =>
        MainWindowMutationDelta(
          buttons = Set(MenuButtonRef(target.targetTgi)),
          resourceTargets = Set(target),
          entryMenuLabelsAffected = edits.exists {
            case DisplayResourceEdit.Text(DisplayTextField.Name, _) => true
            case _                                                  => false
          },
          buttonDisplayAffected = true,
          buttonIconPossiblyAffected = edits.exists {
            case DisplayResourceEdit.IconPng(_) => true
            case _                              => false
          }
        )
      case DisplayResourceOwnerKind.Unknown =>
        MainWindowMutationDelta(
          resourceTargets = Set(target),
          entryDisplayAffected = true,
          entryMenuLabelsAffected = true,
          buttonDisplayAffected = true,
          buttonIconPossiblyAffected = edits.exists {
            case DisplayResourceEdit.IconPng(_) => true
            case _                              => false
          }
        )
