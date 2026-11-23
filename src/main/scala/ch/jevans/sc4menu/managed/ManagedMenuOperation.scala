package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, GeneratedMenuButton, MenuButtonRef, MenuEditDraft, MenuEntryRef, MenuPlacementChangeKind, MenuPlacementOrderTrigger, MenuReorderOrigin, PatchedItemKind}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget}
import ch.jevans.sc4menu.model.Hex
import java.security.MessageDigest

enum ManagedMenuOperation:
  case AddAssignment(parentId: String, entry: MenuEntryRef)
  case CopyAssignment(sourceParentId: String, targetParentId: String, entry: MenuEntryRef)
  case MoveAssignment(sourceParentId: String, targetParentId: String, entry: MenuEntryRef)
  case RemoveAssignment(parentId: String, entry: MenuEntryRef)
  case Reorder(
      parentId: String,
      entries: Vector[MenuEntryRef],
      changedEntries: Set[MenuEntryRef],
      orderValues: Vector[Int],
      origin: MenuReorderOrigin = MenuReorderOrigin.Explicit
  )
  case EditDisplayResources(
      target: DisplayResourceTarget,
      binding: DisplayResourceBinding,
      edits: Vector[DisplayResourceEdit]
  )
  case CreateButton(button: GeneratedMenuButton)
  case CreateEntryAlias(alias: GeneratedEntryAlias)
  case MoveButton(sourceParentId: String, targetParentId: String, button: MenuButtonRef)
  case ReorderButtons(parentId: String, buttons: Vector[MenuButtonRef], changedButtons: Set[MenuButtonRef], orderValues: Vector[Int])
  case OrphanAssignment(previousParentId: String, entry: MenuEntryRef, removedButton: MenuButtonRef)

  def applyTo(draft: MenuEditDraft): MenuEditDraft =
    this match
      case AddAssignment(parentId, entry) =>
        draft.add(parentId, entry)
      case CopyAssignment(sourceParentId, targetParentId, entry) =>
        draft.managedCopyPreservingSource(sourceParentId, targetParentId, entry)
      case MoveAssignment(sourceParentId, targetParentId, entry) =>
        draft.move(sourceParentId, targetParentId, entry)
      case RemoveAssignment(parentId, entry) =>
        draft.remove(parentId, entry)
      case Reorder(parentId, entries, changedEntries, orderValues, origin) =>
        draft.reorder(parentId, entries, changedEntries, orderValues, origin)
      case EditDisplayResources(_, _, _) =>
        draft
      case CreateButton(_) =>
        draft
      case CreateEntryAlias(alias) =>
        draft.add(alias.targetParentIdHex, alias.entryRef)
      case MoveButton(sourceParentId, targetParentId, button) =>
        draft.moveButton(sourceParentId, targetParentId, button)
      case ReorderButtons(parentId, buttons, changedButtons, orderValues) =>
        draft.reorderButtons(parentId, buttons, changedButtons, orderValues)
      case OrphanAssignment(_, _, _) =>
        draft

  def kind: ManagedChangeKind =
    this match
      case AddAssignment(_, _)        => ManagedChangeKind.Add
      case CopyAssignment(_, _, _)    => ManagedChangeKind.Copy
      case MoveAssignment(_, _, _)    => ManagedChangeKind.Move
      case RemoveAssignment(_, _)     => ManagedChangeKind.Remove
      case Reorder(_, _, _, _, MenuReorderOrigin.Explicit) => ManagedChangeKind.Reorder
      case Reorder(_, _, _, _, _)                         => ManagedChangeKind.DerivedReorder
      case EditDisplayResources(_, _, _)                  => ManagedChangeKind.ResourceEdit
      case CreateButton(_)                                => ManagedChangeKind.ButtonCreate
      case CreateEntryAlias(_)                            => ManagedChangeKind.EntryAlias
      case MoveButton(_, _, _)                            => ManagedChangeKind.ButtonMove
      case ReorderButtons(_, _, _, _)                     => ManagedChangeKind.ButtonReorder
      case OrphanAssignment(_, _, _)                       => ManagedChangeKind.Orphan

  def affectedEntries: Set[MenuEntryRef] =
    this match
      case AddAssignment(_, entry)        => Set(entry)
      case CopyAssignment(_, _, entry)    => Set(entry)
      case MoveAssignment(_, _, entry)    => Set(entry)
      case RemoveAssignment(_, entry)     => Set(entry)
      case Reorder(_, _, changedEntries, _, MenuReorderOrigin.Explicit) => changedEntries
      case Reorder(_, _, _, _, origin)                                  => origin.triggerEntries
      case EditDisplayResources(_, _, _)                                => Set.empty
      case CreateButton(_)                                              => Set.empty
      case CreateEntryAlias(alias)                                       => Set(alias.entryRef)
      case MoveButton(_, _, _)                                          => Set.empty
      case ReorderButtons(_, _, _, _)                                   => Set.empty
      case OrphanAssignment(_, entry, _)                                 => Set(entry)

  def parentIds: Set[String] =
    this match
      case AddAssignment(parentId, _)              => Set(parentId)
      case CopyAssignment(sourceParentId, targetParentId, _) => Set(sourceParentId, targetParentId)
      case MoveAssignment(sourceParentId, targetParentId, _) => Set(sourceParentId, targetParentId)
      case RemoveAssignment(parentId, _)           => Set(parentId)
      case Reorder(parentId, _, _, _, MenuReorderOrigin.Explicit) => Set(parentId)
      case Reorder(parentId, _, _, _, MenuReorderOrigin.DerivedFromPlacement(triggers)) =>
        Set(parentId) ++ triggers.flatMap(_.parentIds)
      case EditDisplayResources(_, _, _) =>
        Set.empty
      case CreateButton(button) =>
        Set(button.buttonIdHex)
      case CreateEntryAlias(alias) =>
        Set(alias.targetParentIdHex)
      case MoveButton(sourceParentId, targetParentId, _) =>
        Set(sourceParentId, targetParentId)
      case ReorderButtons(parentId, _, _, _) =>
        Set(parentId)
      case OrphanAssignment(previousParentId, _, _) =>
        Set(previousParentId)

  def replacedByDraftAutosave: Boolean =
    this match
      case EditDisplayResources(_, _, _) => false
      case CreateButton(_)               => false
      case CreateEntryAlias(_)           => false
      case OrphanAssignment(_, _, _)      => false
      case _                             => true

  def touches(scope: ManagedChangeScope): Boolean =
    scope match
      case ManagedChangeScope.WholeGame =>
        true
      case ManagedChangeScope.Parent(parentId) =>
        parentIds.contains(parentId)
      case ManagedChangeScope.Menu(parentId, entries) =>
        this match
          case EditDisplayResources(target, _, _) =>
            entries.exists(ManagedMenuOperation.resourceTargetMatchesEntry(target, _))
          case _ =>
            parentIds.contains(parentId) &&
              (entries.isEmpty || affectedEntries.exists(candidate => entries.exists(ManagedMenuOperation.sameEntry(candidate, _))))
      case ManagedChangeScope.Entry(entry) =>
        affectedEntries.exists(ManagedMenuOperation.sameEntry(_, entry)) ||
          resourceTarget.exists(scope.matchesResourceTarget)
      case ManagedChangeScope.Entries(entries) =>
        affectedEntries.exists(candidate => entries.exists(ManagedMenuOperation.sameEntry(candidate, _))) ||
          resourceTarget.exists(scope.matchesResourceTarget)
      case ManagedChangeScope.MenuButton(button) =>
        touchesButton(button) || resourceTarget.exists(scope.matchesResourceTarget)
      case ManagedChangeScope.ResourceTarget(target) =>
        this match
          case EditDisplayResources(candidate, _, _) => candidate.sameIdentity(target)
          case _                                     => false

  private def resourceTarget: Option[DisplayResourceTarget] =
    this match
      case EditDisplayResources(target, _, _) => Some(target)
      case _                                  => None

  private def touchesButton(button: MenuButtonRef): Boolean =
    this match
      case MoveButton(_, _, affected)           => affected == button
      case ReorderButtons(_, _, changed, _)     => changed.contains(button)
      case CreateButton(generated)              => MenuButtonRef(generated.entryTgi) == button
      case OrphanAssignment(_, _, removedButton) => removedButton == button
      case _                                    => false

  def directlyMatches(removal: ManagedChangeRemoval): Boolean =
    removal.kinds.contains(kind) && touches(removal.scope)

  def semanticKey: String =
    ManagedOperationIdentity.key(this)

  // Legacy encoding is retained only for compatible generated change IDs.
  private[managed] def legacyIdText: String =
    this match
      case AddAssignment(parentId, entry) =>
        s"add|$parentId|${ManagedMenuOperation.entryText(entry)}"
      case CopyAssignment(sourceParentId, targetParentId, entry) =>
        s"copy|$sourceParentId|$targetParentId|${ManagedMenuOperation.entryText(entry)}"
      case MoveAssignment(sourceParentId, targetParentId, entry) =>
        s"move|$sourceParentId|$targetParentId|${ManagedMenuOperation.entryText(entry)}"
      case RemoveAssignment(parentId, entry) =>
        s"remove|$parentId|${ManagedMenuOperation.entryText(entry)}"
      case Reorder(parentId, entries, changedEntries, orderValues, origin) =>
        val allEntries = entries.map(ManagedMenuOperation.entryText).mkString(",")
        val changed = changedEntries.toVector.map(ManagedMenuOperation.entryText).sorted.mkString(",")
        val orders = orderValues.mkString(",")
        s"reorder|$parentId|$allEntries|$changed|$orders|${ManagedMenuOperation.originText(origin)}"
      case EditDisplayResources(target, binding, edits) =>
        val editText = edits.map(ManagedMenuOperation.resourceEditText).sorted.mkString(",")
        s"display-resource|${ManagedMenuOperation.resourceTargetText(target)}|${ManagedMenuOperation.resourceBindingText(binding)}|$editText"
      case CreateButton(button) =>
        val spec = button.spec
        s"button-create|${button.buttonIdHex}|${Hex.u32(spec.parentId)}|${spec.itemOrder}|${spec.name}|${spec.description}|${ManagedMenuOperation.sha256Hex(spec.iconPng.toArray)}"
      case CreateEntryAlias(alias) =>
        val spec = alias.spec
        s"entry-alias|${alias.entryTgi.display}|${spec.sourceEntry.targetTgi.display}|${spec.sourceFile}|${spec.sourceEntryOrdinal.map(_.toString).getOrElse("")}|${Hex.u32(spec.targetParentId)}|${spec.itemOrder.map(_.toString).getOrElse("")}|${spec.labelHint}"
      case MoveButton(sourceParentId, targetParentId, button) =>
        s"button-move|$sourceParentId|$targetParentId|${ManagedMenuOperation.buttonText(button)}"
      case ReorderButtons(parentId, buttons, changedButtons, orderValues) =>
        val allButtons = buttons.map(ManagedMenuOperation.buttonText).mkString(",")
        val changed = changedButtons.toVector.map(ManagedMenuOperation.buttonText).sorted.mkString(",")
        val orders = orderValues.mkString(",")
        s"button-reorder|$parentId|$allButtons|$changed|$orders"
      case OrphanAssignment(previousParentId, entry, removedButton) =>
        s"orphan|$previousParentId|${ManagedMenuOperation.entryText(entry)}|${ManagedMenuOperation.buttonText(removedButton)}"

object ManagedMenuOperation:
  def kindForPlacementTrigger(trigger: MenuPlacementOrderTrigger): ManagedChangeKind =
    trigger.kind match
      case MenuPlacementChangeKind.Copy => ManagedChangeKind.Copy
      case MenuPlacementChangeKind.Move => ManagedChangeKind.Move

  def sameEntry(left: MenuEntryRef, right: MenuEntryRef): Boolean =
    left.itemKind == right.itemKind &&
      left.target == right.target &&
      (
        left.buttonClass == right.buttonClass ||
          left.itemKind == PatchedItemKind.Building ||
          left.buttonClass.isEmpty ||
          right.buttonClass.isEmpty
      )

  def resourceTargetMatchesEntry(target: DisplayResourceTarget, entry: MenuEntryRef): Boolean =
    target.ownerKind == DisplayResourceOwnerKind.Entry &&
      target.targetTgi.gid == entry.target.groupId &&
      target.targetTgi.iid == entry.target.instanceId

  private[managed] def buttonText(button: MenuButtonRef): String =
    button.entryTgi.display

  private def entryText(entry: MenuEntryRef): String =
    Vector(
      entry.itemKind.toString,
      Hex.u32(entry.target.groupId),
      Hex.u32(entry.target.instanceId),
      entry.buttonClass.map(Hex.u32).getOrElse("")
    ).mkString(":")

  private def resourceTargetText(target: DisplayResourceTarget): String =
    Vector(
      target.ownerKind.toString,
      target.targetTgi.display
    ).mkString(":")

  private def resourceBindingText(binding: DisplayResourceBinding): String =
    Vector(
      binding.targetTgi.display,
      binding.nameKey.map(_.display).getOrElse(""),
      binding.descriptionKey.map(_.display).getOrElse(""),
      binding.iconInstanceId.map(Hex.u32).getOrElse("")
    ).mkString(":")

  private def resourceEditText(edit: DisplayResourceEdit): String =
    edit match
      case DisplayResourceEdit.Text(field, value) =>
        s"text:${field.label}:$value"
      case DisplayResourceEdit.IconPng(bytes) =>
        s"icon:${sha256Hex(bytes.toArray)}"

  private[managed] def sha256Hex(bytes: Array[Byte]): String =
    val digest = MessageDigest.getInstance("SHA-256")
    digest.digest(bytes).map(byte => f"${byte & 0xff}%02x").mkString

  private def originText(origin: MenuReorderOrigin): String =
    origin match
      case MenuReorderOrigin.Explicit =>
        "explicit"
      case MenuReorderOrigin.DerivedFromPlacement(triggers) =>
        val triggerText = triggers
          .map(trigger =>
            Vector(
              trigger.kind.toString,
              trigger.sourceParentId,
              trigger.targetParentId,
              entryText(trigger.entry)
            ).mkString(":")
          )
          .sorted
          .mkString(",")
        s"derived:$triggerText"
