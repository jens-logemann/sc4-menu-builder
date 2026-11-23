package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.TgiKey

object MenuRelationshipSemantics:
  final case class TargetKey(itemKind: PatchedItemKind, targetTgi: TgiKey)

  def targetKey(entry: MenuEntryRef): TargetKey =
    TargetKey(entry.itemKind, entry.targetTgi)

  def targetKey(itemKind: PatchedItemKind, targetTgi: TgiKey): TargetKey =
    TargetKey(itemKind, targetTgi)

  def targetKey(entry: VanillaMenuEntry): TargetKey =
    targetKey(entry.itemKind, entry.targetTgi)

  def targetKey(key: MenuExportTargetKey): TargetKey =
    targetKey(key.itemKind, key.target.exemplarTgi)

  def explicitRelationshipTargets(base: MenuExportBaseState): Set[TargetKey] =
    base.targets.iterator.map { case (key, _) => targetKey(key) }.toSet

  def explicitRelationshipTargets(draft: MenuEditDraft): Set[TargetKey] =
    val retainedImplicitCopyTargets =
      draft.visibleAssignments.collect {
        case assignment
            if assignment.state == DraftAssignmentState.CopiedSource &&
              assignment.sourcePatchFile.isEmpty =>
          targetKey(displayEntryRef(assignment.entry))
      }.toSet

    draft.visibleAssignments.iterator.collect {
      case assignment if suppressesImplicitVanillaLocations(assignment, retainedImplicitCopyTargets) =>
        targetKey(displayEntryRef(assignment.entry))
    }.toSet

  def displayEntryRef(entry: MenuEntryRef): MenuEntryRef =
    entry.itemKind match
      case PatchedItemKind.Building =>
        entry.copy(buttonClass = None)
      case _ =>
        entry

  private def suppressesImplicitVanillaLocations(
      assignment: DraftMenuAssignment,
      retainedImplicitCopyTargets: Set[TargetKey]
  ): Boolean =
    assignment.state match
      case DraftAssignmentState.Existing =>
        assignment.sourcePatchFile.nonEmpty
      case DraftAssignmentState.Added | DraftAssignmentState.Moved =>
        true
      case DraftAssignmentState.CopiedSource =>
        assignment.sourcePatchFile.nonEmpty
      case DraftAssignmentState.CopiedTarget =>
        !retainedImplicitCopyTargets.contains(targetKey(displayEntryRef(assignment.entry)))
      case DraftAssignmentState.Removed =>
        false
