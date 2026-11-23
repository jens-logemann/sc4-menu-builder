package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuAssignmentIndex, MenuButtonDraftIndex,
  MenuButtonExportPlan, MenuButtonExportTargetPlan, MenuEditDraft, MenuEditOperation, MenuEntryRef,
  MenuExportBaseState, MenuExportDraftScope, MenuExportPlan, MenuExportTargetPlan, MenuTopology, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey

/** Pure reconciliation of managed intent against captured entry and button baselines. */
private[managed] object ManagedPendingDraftProjection:
  def hasPendingDraftWork(
      draft: MenuEditDraft,
      topology: Option[MenuTopology],
      extraButtons: Vector[LocatedSubmenuButton],
      entryBaseState: Option[MenuExportBaseState] = None
  ): Boolean =
    pendingTargetCount(draft, entryBaseState) > 0 || pendingButtonTargetCount(draft, topology, extraButtons) > 0

  def pendingDraft(
      project: ManagedMenuProject,
      base: MenuAssignmentIndex,
      topology: Option[MenuTopology],
      extraButtons: Vector[LocatedSubmenuButton],
      entryBaseState: Option[MenuExportBaseState]
  ): MenuEditDraft =
    val enabledChanges = project.enabledChanges()
    val completeDraft = enabledChanges.foldLeft(MenuEditDraft(base)) { case (draft, change) =>
      change.operation.applyTo(draft)
    }
    val effectiveEntryBase = entryBaseState.getOrElse(MenuExportBaseState.fromIndex(base))
    val completePlan = MenuExportPlan.fromDraft(completeDraft, effectiveEntryBase)
    val pendingRelationshipEntries = PendingEntryTargets(completePlan.changedTargets.filter(_.hasParentChange).map(_.key.entry))
    val pendingOrderEntries = PendingEntryTargets(completePlan.changedTargets.filter(_.hasOrderChange).map(_.key.entry))

    enabledChanges.foldLeft(MenuEditDraft(base)) { case (draft, change) =>
      val operation = change.operation
      val entryTargetPending = operationHasPendingEntryTarget(operation, pendingRelationshipEntries, pendingOrderEntries)
      if !entryTargetPending then draft
      else
        val next = operation.applyTo(draft)
        if operationStillPending(operation, draft, next, topology, extraButtons, entryBaseState) then next else draft
    }

  private def operationHasPendingEntryTarget(
      operation: ManagedMenuOperation,
      pendingRelationshipEntries: PendingEntryTargets,
      pendingOrderEntries: PendingEntryTargets
  ): Boolean =
    def touches(entries: PendingEntryTargets): Boolean =
      operation.affectedEntries.exists(entries.contains)

    operation match
      case ManagedMenuOperation.AddAssignment(_, _) | ManagedMenuOperation.CopyAssignment(_, _, _) |
          ManagedMenuOperation.MoveAssignment(_, _, _) | ManagedMenuOperation.RemoveAssignment(_, _) |
          ManagedMenuOperation.CreateEntryAlias(_) =>
        touches(pendingRelationshipEntries)
      case ManagedMenuOperation.Reorder(_, _, _, _, _) =>
        touches(pendingOrderEntries)
      case ManagedMenuOperation.OrphanAssignment(_, _, _) =>
        false
      case _ =>
        true

  private final case class PendingEntryTargets(
      buttonClassesByTarget: Map[(PatchedItemKind, TgiKey), Set[Option[Int]]]
  ):
    def contains(entry: MenuEntryRef): Boolean =
      buttonClassesByTarget.get(entry.itemKind -> entry.targetTgi).exists { buttonClasses =>
        entry.itemKind == PatchedItemKind.Building ||
        entry.buttonClass.isEmpty ||
        buttonClasses.contains(None) ||
        buttonClasses.contains(entry.buttonClass)
      }

  private object PendingEntryTargets:
    def apply(entries: Vector[MenuEntryRef]): PendingEntryTargets =
      PendingEntryTargets(
        entries
          .groupMap(entry => entry.itemKind -> entry.targetTgi)(_.buttonClass)
          .view
          .mapValues(_.toSet)
          .toMap
      )

  private def operationStillPending(
      operation: ManagedMenuOperation,
      before: MenuEditDraft,
      after: MenuEditDraft,
      topology: Option[MenuTopology],
      extraButtons: Vector[LocatedSubmenuButton],
      entryBaseState: Option[MenuExportBaseState]
  ): Boolean =
    if after == before then false
    else
      operation match
        case ManagedMenuOperation.AddAssignment(parentId, entry) =>
          entryOperationStillPending(before, after, entryBaseState, entry).getOrElse(!before.contains(parentId, entry))
        case ManagedMenuOperation.CopyAssignment(_, targetParentId, entry) =>
          entryOperationStillPending(before, after, entryBaseState, entry).getOrElse(!before.contains(targetParentId, entry))
        case ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, entry) =>
          entryOperationStillPending(before, after, entryBaseState, entry).getOrElse(
            before.contains(sourceParentId, entry) || !before.contains(targetParentId, entry)
          )
        case ManagedMenuOperation.RemoveAssignment(parentId, entry) =>
          entryOperationStillPending(before, after, entryBaseState, entry).getOrElse(before.contains(parentId, entry))
        case ManagedMenuOperation.Reorder(_, _, _, _, _) =>
          draftTargetSignature(after, topology, extraButtons, entryBaseState) !=
            draftTargetSignature(before, topology, extraButtons, entryBaseState)
        case ManagedMenuOperation.CreateEntryAlias(alias) =>
          !before.contains(alias.targetParentIdHex, alias.entryRef)
        case ManagedMenuOperation.MoveButton(sourceParentId, targetParentId, button) =>
          topology match
            case Some(value) =>
              val index = MenuButtonDraftIndex.fromDraft(value, before, extraButtons)
              index.parentOf(button).contains(sourceParentId) || !index.parentOf(button).contains(targetParentId)
            case None =>
              true
        case ManagedMenuOperation.ReorderButtons(_, _, _, _) =>
          topology match
            case Some(_) =>
              draftTargetSignature(after, topology, extraButtons, entryBaseState) !=
                draftTargetSignature(before, topology, extraButtons, entryBaseState)
            case None    => true
        case ManagedMenuOperation.EditDisplayResources(_, _, _) =>
          false
        case ManagedMenuOperation.CreateButton(_) =>
          false
        case ManagedMenuOperation.OrphanAssignment(_, _, _) =>
          false

  private def entryOperationStillPending(
      before: MenuEditDraft,
      after: MenuEditDraft,
      entryBaseState: Option[MenuExportBaseState],
      entry: MenuEntryRef
  ): Option[Boolean] =
    entryBaseState.map { baseState =>
      entryTargetSignature(after, baseState, entry) != entryTargetSignature(before, baseState, entry)
    }

  private def draftTargetSignature(
      draft: MenuEditDraft,
      topology: Option[MenuTopology],
      extraButtons: Vector[LocatedSubmenuButton],
      entryBaseState: Option[MenuExportBaseState] = None
  ): DraftTargetSignature =
    DraftTargetSignature(
      entryTargets = entryTargetSignature(draft, entryBaseState.getOrElse(MenuExportBaseState.fromIndex(draft.base))),
      buttonTargets = topology
        .map(value => MenuButtonExportPlan.fromDraft(value, draft, extraButtons).changedTargets.map(buttonTargetSignature).toSet)
        .getOrElse(Set.empty)
    )

  private def entryTargetSignature(draft: MenuEditDraft, baseState: MenuExportBaseState): Set[EntryDraftTargetSignature] =
    MenuExportPlan.fromDraft(draft, baseState).changedTargets.map(targetSignature).toSet

  private def entryTargetSignature(
      draft: MenuEditDraft,
      baseState: MenuExportBaseState,
      entry: MenuEntryRef
  ): Set[EntryDraftTargetSignature] =
    val scopedBase = scopedBaseStateForEntry(baseState, entry)
    val scopedDraft = scopedDraftForEntry(draft, entry)
    MenuExportPlan.fromDraft(scopedDraft, scopedBase).changedTargets.map(targetSignature).toSet

  private def scopedBaseStateForEntry(baseState: MenuExportBaseState, entry: MenuEntryRef): MenuExportBaseState =
    MenuExportBaseState(
      targets = baseState.targets.filter { case (key, _) => ManagedMenuOperation.sameEntry(key.entry, entry) },
      itemOrders = baseState.itemOrders.filter { case (targetTgi, _) => targetTgi == entry.targetTgi }
    )

  private def scopedDraftForEntry(draft: MenuEditDraft, entry: MenuEntryRef): MenuEditDraft =
    MenuEditDraft(
      MenuAssignmentIndex.Empty,
      draft.operations.filter(operationAffectsEntry(_, entry))
    )

  private def operationAffectsEntry(operation: MenuEditOperation, entry: MenuEntryRef): Boolean =
    operation match
      case MenuEditOperation.Add(_, candidate) =>
        ManagedMenuOperation.sameEntry(candidate, entry)
      case MenuEditOperation.CopySource(_, candidate) =>
        ManagedMenuOperation.sameEntry(candidate, entry)
      case MenuEditOperation.CopyTo(_, candidate) =>
        ManagedMenuOperation.sameEntry(candidate, entry)
      case MenuEditOperation.Move(_, _, candidate) =>
        ManagedMenuOperation.sameEntry(candidate, entry)
      case MenuEditOperation.Remove(_, candidate) =>
        ManagedMenuOperation.sameEntry(candidate, entry)
      case MenuEditOperation.Reorder(_, _, changedEntries, _, origin) =>
        changedEntries.exists(ManagedMenuOperation.sameEntry(_, entry)) ||
          origin.triggerEntries.exists(ManagedMenuOperation.sameEntry(_, entry))
      case MenuEditOperation.MoveButton(_, _, _) =>
        false
      case MenuEditOperation.ReorderButtons(_, _, _, _) =>
        false

  private def targetSignature(target: MenuExportTargetPlan): EntryDraftTargetSignature =
    EntryDraftTargetSignature(
      sourcePropertyId = target.key.sourcePropertyId,
      itemKind = target.key.itemKind,
      targetTgi = target.key.target.exemplarTgi,
      buttonClass = target.key.buttonClass,
      baseParents = target.baseParents,
      desiredParents = target.desiredParents,
      baseItemOrder = target.baseItemOrder,
      orderHints = target.orderHints.map(hint => hint.parentId -> hint.order)
    )

  private def buttonTargetSignature(target: MenuButtonExportTargetPlan): ButtonDraftTargetSignature =
    ButtonDraftTargetSignature(
      targetTgi = target.targetTgi,
      baseParentId = target.baseParentId,
      desiredParentId = target.desiredParentId,
      baseItemOrder = target.baseItemOrder,
      desiredItemOrder = target.desiredItemOrder
    )

  def pendingTargetCount(draft: MenuEditDraft, entryBaseState: Option[MenuExportBaseState] = None): Int =
    entryBaseState match
      case Some(baseState) => MenuExportPlan.fromDraft(draft, baseState).changedTargets.size
      case None            => MenuExportPlan.fromDraft(draft).changedTargets.size

  private def pendingButtonTargetCount(
      draft: MenuEditDraft,
      topology: Option[MenuTopology],
      extraButtons: Vector[LocatedSubmenuButton]
  ): Int =
    topology match
      case Some(value) =>
        MenuButtonExportPlan.fromDraft(value, draft, extraButtons).changedTargets.size
      case None =>
        if MenuExportDraftScope.buttonOperations(draft).nonEmpty then 1 else 0

  private final case class DraftTargetSignature(
      entryTargets: Set[EntryDraftTargetSignature],
      buttonTargets: Set[ButtonDraftTargetSignature]
  )

  private final case class EntryDraftTargetSignature(
      sourcePropertyId: Int,
      itemKind: PatchedItemKind,
      targetTgi: TgiKey,
      buttonClass: Option[Int],
      baseParents: Vector[String],
      desiredParents: Vector[String],
      baseItemOrder: Option[Int],
      orderHints: Vector[(String, Int)]
  )

  private final case class ButtonDraftTargetSignature(
      targetTgi: TgiKey,
      baseParentId: Option[String],
      desiredParentId: Option[String],
      baseItemOrder: Option[Int],
      desiredItemOrder: Option[Int]
  )
