package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.Path

final case class MenuEntryRef(
    itemKind: PatchedItemKind,
    target: PatchTargetReference,
    buttonClass: Option[Int] = None
):
  def targetTgi: TgiKey = target.exemplarTgi

final case class MenuButtonRef(entryTgi: TgiKey)

object MenuButtonRef:
  def from(button: LocatedSubmenuButton): MenuButtonRef =
    MenuButtonRef(button.definition.entryTgi)

enum DraftAssignmentState:
  case Existing
  case Added
  case Moved
  case CopiedSource
  case CopiedTarget
  case Removed

final case class DraftMenuAssignment(
    parentId: String,
    entry: MenuEntryRef,
    state: DraftAssignmentState,
    sourcePatchFile: Option[Path],
    orderHint: Option[Int] = None,
    orderChanged: Boolean = false
):
  def targetTgi: TgiKey = entry.targetTgi

enum MenuEditOperation:
  case Add(parentId: String, entry: MenuEntryRef)
  case CopySource(parentId: String, entry: MenuEntryRef)
  case CopyTo(parentId: String, entry: MenuEntryRef)
  case Move(fromParentId: String, toParentId: String, entry: MenuEntryRef)
  case Remove(parentId: String, entry: MenuEntryRef)
  case Reorder(
      parentId: String,
      entries: Vector[MenuEntryRef],
      changedEntries: Set[MenuEntryRef],
      orderValues: Vector[Int],
      origin: MenuReorderOrigin = MenuReorderOrigin.Explicit
  )
  case MoveButton(fromParentId: String, toParentId: String, button: MenuButtonRef)
  case ReorderButtons(
      parentId: String,
      buttons: Vector[MenuButtonRef],
      changedButtons: Set[MenuButtonRef],
      orderValues: Vector[Int]
  )

enum MenuPlacementChangeKind:
  case Copy
  case Move

final case class MenuPlacementOrderTrigger(
    kind: MenuPlacementChangeKind,
    sourceParentId: String,
    targetParentId: String,
    entry: MenuEntryRef
):
  def parentIds: Set[String] =
    Set(sourceParentId, targetParentId)

enum MenuReorderOrigin:
  case Explicit
  case DerivedFromPlacement(triggers: Vector[MenuPlacementOrderTrigger])

  def triggerEntries: Set[MenuEntryRef] =
    this match
      case Explicit => Set.empty
      case DerivedFromPlacement(triggers) => triggers.map(_.entry).toSet

final case class MenuEditDraft(
    base: MenuAssignmentIndex,
    operations: Vector[MenuEditOperation] = Vector.empty
):
  def isDirty: Boolean = operations.nonEmpty

  def add(parentId: String, entry: MenuEntryRef): MenuEditDraft =
    copy(operations = operations :+ MenuEditOperation.Add(parentId, entry))

  def copyTo(parentId: String, entry: MenuEntryRef): MenuEditDraft =
    copy(operations = operations :+ MenuEditOperation.CopyTo(parentId, entry))

  def copyPreservingSource(sourceParentId: String, targetParentId: String, entry: MenuEntryRef): MenuEditDraft =
    copyPreservingSource(sourceParentId, targetParentId, entry, preserveSatisfiedIntent = false)

  def managedCopyPreservingSource(sourceParentId: String, targetParentId: String, entry: MenuEntryRef): MenuEditDraft =
    copyPreservingSource(sourceParentId, targetParentId, entry, preserveSatisfiedIntent = true)

  private def copyPreservingSource(
      sourceParentId: String,
      targetParentId: String,
      entry: MenuEntryRef,
      preserveSatisfiedIntent: Boolean
  ): MenuEditDraft =
    if sourceParentId == targetParentId || (!preserveSatisfiedIntent && contains(targetParentId, entry)) then this
    else
      copy(operations = operations :+
        MenuEditOperation.CopySource(sourceParentId, entry) :+
        MenuEditOperation.CopyTo(targetParentId, entry))

  def move(fromParentId: String, toParentId: String, entry: MenuEntryRef): MenuEditDraft =
    if fromParentId == toParentId then this
    else copy(operations = operations :+ MenuEditOperation.Move(fromParentId, toParentId, entry))

  def remove(parentId: String, entry: MenuEntryRef): MenuEditDraft =
    copy(operations = operations :+ MenuEditOperation.Remove(parentId, entry))

  def reorder(
      parentId: String,
      entries: Vector[MenuEntryRef],
      changedEntries: Set[MenuEntryRef] = Set.empty,
      orderValues: Vector[Int] = Vector.empty,
      origin: MenuReorderOrigin = MenuReorderOrigin.Explicit
  ): MenuEditDraft =
    val distinctEntries = entries.distinct
    copy(operations = operations :+ MenuEditOperation.Reorder(
      parentId,
      distinctEntries,
      changedEntries,
      normalizedOrderValues(entries, distinctEntries, orderValues),
      origin
    ))

  def moveButton(fromParentId: String, toParentId: String, button: MenuButtonRef): MenuEditDraft =
    if fromParentId == toParentId then this
    else copy(operations = operations :+ MenuEditOperation.MoveButton(fromParentId, toParentId, button))

  def reorderButtons(
      parentId: String,
      buttons: Vector[MenuButtonRef],
      changedButtons: Set[MenuButtonRef] = Set.empty,
      orderValues: Vector[Int] = Vector.empty
  ): MenuEditDraft =
    val distinctButtons = buttons.distinct
    copy(operations = operations :+ MenuEditOperation.ReorderButtons(
      parentId,
      distinctButtons,
      changedButtons,
      normalizedButtonOrderValues(buttons, distinctButtons, orderValues)
    ))

  def hides(parentId: String, entry: MenuEntryRef): Boolean =
    hiddenAssignmentKeys.contains(assignmentKey(parentId, entry))

  def contains(parentId: String, entry: MenuEntryRef): Boolean =
    val targetKey = assignmentKey(parentId, entry)
    visibleAssignmentsForParent(parentId).exists(assignment => assignmentKey(assignment.parentId, assignment.entry) == targetKey)

  def orderHint(parentId: String, entry: MenuEntryRef): Option[Int] =
    orderHintByKey.get(assignmentKey(parentId, entry))

  def orderChanged(parentId: String, entry: MenuEntryRef): Boolean =
    orderChangedKeys.contains(assignmentKey(parentId, entry))

  def hiddenAssignmentsForScope(parentId: Option[String]): Vector[DraftMenuAssignment] =
    val possibleHiddenKeys =
      parentId match
        case None => hiddenAssignmentKeys
        case Some(selectedParentId) => hiddenAssignmentKeys.filter(_.parentId == selectedParentId)
    if possibleHiddenKeys.isEmpty then Vector.empty
    else
      val hidden = scala.collection.mutable.LinkedHashMap[DraftAssignmentKey, DraftMenuAssignment]()
      operations.foreach {
        case MenuEditOperation.Move(fromParentId, _, entry) =>
          if parentId.forall(_ == fromParentId) then
            hidden += assignmentKey(fromParentId, entry) ->
              DraftMenuAssignment(fromParentId, entry, DraftAssignmentState.Moved, None)
        case MenuEditOperation.Remove(removedParentId, entry) =>
          if parentId.forall(_ == removedParentId) then
            hidden += assignmentKey(removedParentId, entry) ->
              DraftMenuAssignment(removedParentId, entry, DraftAssignmentState.Removed, None)
        case MenuEditOperation.Add(addedParentId, entry) =>
          hidden -= assignmentKey(addedParentId, entry)
        case MenuEditOperation.CopySource(sourceParentId, entry) =>
          hidden -= assignmentKey(sourceParentId, entry)
        case MenuEditOperation.CopyTo(copiedParentId, entry) =>
          hidden -= assignmentKey(copiedParentId, entry)
        case MenuEditOperation.Reorder(_, _, _, _, _) =>
          ()
        case MenuEditOperation.MoveButton(_, _, _) =>
          ()
        case MenuEditOperation.ReorderButtons(_, _, _, _) =>
          ()
      }
      val visibleKeys = visibleAssignmentsForScope(parentId).map(assignment => assignmentKey(assignment.parentId, assignment.entry)).toSet
      hidden.values.filterNot(assignment => visibleKeys.contains(assignmentKey(assignment.parentId, assignment.entry))).toVector

  lazy val hiddenAssignmentKeys: Set[DraftAssignmentKey] =
    operations.collect {
      case MenuEditOperation.Move(fromParentId, _, entry) => assignmentKey(fromParentId, entry)
      case MenuEditOperation.Remove(parentId, entry)      => assignmentKey(parentId, entry)
    }.toSet

  private lazy val orderState: (Map[DraftAssignmentKey, Int], Set[DraftAssignmentKey]) =
    val hints = scala.collection.mutable.LinkedHashMap[DraftAssignmentKey, Int]()
    val changed = scala.collection.mutable.Set[DraftAssignmentKey]()
    def clearParent(parentId: String): Unit =
      hints.keys.filter(_.parentId == parentId).toVector.foreach(hints.remove)
      changed.filter(_.parentId == parentId).toVector.foreach(changed.remove)
    operations.foreach {
      case MenuEditOperation.Add(parentId, _) =>
        clearParent(parentId)
      case MenuEditOperation.CopySource(_, _) =>
        ()
      case MenuEditOperation.CopyTo(parentId, _) =>
        clearParent(parentId)
      case MenuEditOperation.Move(fromParentId, toParentId, _) =>
        clearParent(fromParentId)
        clearParent(toParentId)
      case MenuEditOperation.Remove(parentId, _) =>
        clearParent(parentId)
      case MenuEditOperation.Reorder(parentId, entries, changedEntries, orderValues, _) =>
        clearParent(parentId)
        entries.zip(orderValues).foreach { case (entry, orderValue) =>
          hints += assignmentKey(parentId, entry) -> orderValue
        }
        changedEntries.foreach(entry => changed += assignmentKey(parentId, entry))
      case MenuEditOperation.MoveButton(_, _, _) =>
        ()
      case MenuEditOperation.ReorderButtons(_, _, _, _) =>
        ()
    }
    (hints.toMap, changed.toSet)

  private lazy val orderHintByKey: Map[DraftAssignmentKey, Int] =
    orderState._1

  private lazy val orderChangedKeys: Set[DraftAssignmentKey] =
    orderState._2

  lazy val visibleAssignments: Vector[DraftMenuAssignment] =
    val assignments =
      scala.collection.mutable.LinkedHashMap[DraftAssignmentKey, DraftMenuAssignment]()
    val (orderHints, changedKeys) = orderState

    base.assignments.foreach { assignment =>
      val entry = MenuEntryRef(assignment.itemKind, assignment.target, assignment.buttonClass)
      assignments += assignmentKey(assignment.parentId, entry) ->
        DraftMenuAssignment(
          parentId = assignment.parentId,
          entry = entry,
          state = DraftAssignmentState.Existing,
          sourcePatchFile = Some(assignment.patchFile)
        )
    }

    operations.foreach {
      case MenuEditOperation.Add(parentId, entry) =>
        assignments += assignmentKey(parentId, entry) ->
          DraftMenuAssignment(parentId, entry, DraftAssignmentState.Added, None)

      case MenuEditOperation.CopySource(parentId, entry) =>
        val key = assignmentKey(parentId, entry)
        val sourcePatchFile = assignments.get(key).flatMap(_.sourcePatchFile)
        assignments += key ->
          DraftMenuAssignment(parentId, entry, DraftAssignmentState.CopiedSource, sourcePatchFile)

      case MenuEditOperation.CopyTo(parentId, entry) =>
        assignments += assignmentKey(parentId, entry) ->
          DraftMenuAssignment(parentId, entry, DraftAssignmentState.CopiedTarget, None)

      case MenuEditOperation.Move(fromParentId, toParentId, entry) =>
        assignments -= assignmentKey(fromParentId, entry)
        assignments += assignmentKey(toParentId, entry) ->
          DraftMenuAssignment(toParentId, entry, DraftAssignmentState.Moved, None)

      case MenuEditOperation.Remove(parentId, entry) =>
        assignments -= assignmentKey(parentId, entry)

      case MenuEditOperation.Reorder(_, _, _, _, _) =>
        ()

      case MenuEditOperation.MoveButton(_, _, _) =>
        ()

      case MenuEditOperation.ReorderButtons(_, _, _, _) =>
        ()
    }

    assignments.toVector.map { case (key, assignment) =>
      assignment.copy(
        orderHint = orderHints.get(key),
        orderChanged = changedKeys.contains(key)
      )
    }

  def visibleAssignmentsForParent(parentId: String): Vector[DraftMenuAssignment] =
    visibleAssignmentsForScope(Some(parentId))

  def visibleAssignmentsForScope(parentId: Option[String]): Vector[DraftMenuAssignment] =
    parentId match
      case None =>
        sortVisibleAssignments(visibleAssignments)
      case Some(selectedParentId) =>
        visibleAssignmentsForSingleParent(selectedParentId)

  private def visibleAssignmentsForSingleParent(parentId: String): Vector[DraftMenuAssignment] =
    val assignments =
      scala.collection.mutable.LinkedHashMap[DraftAssignmentKey, DraftMenuAssignment]()
    val (orderHints, changedKeys) = orderStateForParent(parentId)

    base.assignmentsForParentInIndexOrder(parentId).foreach { assignment =>
      val entry = MenuEntryRef(assignment.itemKind, assignment.target, assignment.buttonClass)
      assignments += assignmentKey(parentId, entry) ->
        DraftMenuAssignment(
          parentId = parentId,
          entry = entry,
          state = DraftAssignmentState.Existing,
          sourcePatchFile = Some(assignment.patchFile)
        )
    }

    operations.foreach {
      case MenuEditOperation.Add(addedParentId, entry) if addedParentId == parentId =>
        assignments += assignmentKey(parentId, entry) ->
          DraftMenuAssignment(parentId, entry, DraftAssignmentState.Added, None)

      case MenuEditOperation.CopySource(sourceParentId, entry) if sourceParentId == parentId =>
        val key = assignmentKey(parentId, entry)
        val sourcePatchFile = assignments.get(key).flatMap(_.sourcePatchFile)
        assignments += key ->
          DraftMenuAssignment(parentId, entry, DraftAssignmentState.CopiedSource, sourcePatchFile)

      case MenuEditOperation.CopyTo(copiedParentId, entry) if copiedParentId == parentId =>
        assignments += assignmentKey(parentId, entry) ->
          DraftMenuAssignment(parentId, entry, DraftAssignmentState.CopiedTarget, None)

      case MenuEditOperation.Move(fromParentId, toParentId, entry) =>
        if fromParentId == parentId then
          assignments -= assignmentKey(parentId, entry)
        if toParentId == parentId then
          assignments += assignmentKey(parentId, entry) ->
            DraftMenuAssignment(parentId, entry, DraftAssignmentState.Moved, None)

      case MenuEditOperation.Remove(removedParentId, entry) if removedParentId == parentId =>
        assignments -= assignmentKey(parentId, entry)

      case _ =>
        ()
    }

    sortVisibleAssignments(assignments.toVector.map { case (key, assignment) =>
      assignment.copy(
        orderHint = orderHints.get(key),
        orderChanged = changedKeys.contains(key)
      )
    })

  private def orderStateForParent(parentId: String): (Map[DraftAssignmentKey, Int], Set[DraftAssignmentKey]) =
    val hints = scala.collection.mutable.LinkedHashMap[DraftAssignmentKey, Int]()
    val changed = scala.collection.mutable.Set[DraftAssignmentKey]()
    def clearParent(): Unit =
      hints.clear()
      changed.clear()
    operations.foreach {
      case MenuEditOperation.Add(addedParentId, _) if addedParentId == parentId =>
        clearParent()
      case MenuEditOperation.CopySource(_, _) =>
        ()
      case MenuEditOperation.CopyTo(copiedParentId, _) if copiedParentId == parentId =>
        clearParent()
      case MenuEditOperation.Move(fromParentId, toParentId, _) if fromParentId == parentId || toParentId == parentId =>
        clearParent()
      case MenuEditOperation.Remove(removedParentId, _) if removedParentId == parentId =>
        clearParent()
      case MenuEditOperation.Reorder(reorderedParentId, entries, changedEntries, orderValues, _) if reorderedParentId == parentId =>
        clearParent()
        entries.zip(orderValues).foreach { case (entry, orderValue) =>
          hints += assignmentKey(parentId, entry) -> orderValue
        }
        changedEntries.foreach(entry => changed += assignmentKey(parentId, entry))
      case _ =>
        ()
    }
    (hints.toMap, changed.toSet)

  private def sortVisibleAssignments(assignments: Vector[DraftMenuAssignment]): Vector[DraftMenuAssignment] =
    if assignments.forall(_.orderHint.isEmpty) then assignments
    else
      assignments
        .zipWithIndex
        .sortBy { case (assignment, index) => (assignment.orderHint.getOrElse(Int.MaxValue), index) }
        .map(_._1)

  private def normalizedOrderValues(
      entries: Vector[MenuEntryRef],
      distinctEntries: Vector[MenuEntryRef],
      orderValues: Vector[Int]
  ): Vector[Int] =
    if orderValues.isEmpty then distinctEntries.indices.toVector
    else if orderValues.size == distinctEntries.size then orderValues
    else if orderValues.size == entries.size then
      val byEntry = scala.collection.mutable.LinkedHashMap.empty[MenuEntryRef, Int]
      entries.zip(orderValues).foreach { case (entry, orderValue) =>
        if !byEntry.contains(entry) then byEntry += entry -> orderValue
      }
      distinctEntries.map(entry => byEntry.getOrElse(entry, distinctEntries.indexOf(entry)))
    else distinctEntries.indices.toVector

  private def normalizedButtonOrderValues(
      buttons: Vector[MenuButtonRef],
      distinctButtons: Vector[MenuButtonRef],
      orderValues: Vector[Int]
  ): Vector[Int] =
    if orderValues.isEmpty then distinctButtons.indices.toVector
    else if orderValues.size == distinctButtons.size then orderValues
    else if orderValues.size == buttons.size then
      val byButton = scala.collection.mutable.LinkedHashMap.empty[MenuButtonRef, Int]
      buttons.zip(orderValues).foreach { case (button, orderValue) =>
        if !byButton.contains(button) then byButton += button -> orderValue
      }
      distinctButtons.map(button => byButton.getOrElse(button, distinctButtons.indexOf(button)))
    else distinctButtons.indices.toVector

  private def assignmentKey(parentId: String, entry: MenuEntryRef): DraftAssignmentKey =
    DraftAssignmentKey(parentId, draftIdentity(entry))

  private def draftIdentity(entry: MenuEntryRef): MenuEntryRef =
    entry.itemKind match
      case PatchedItemKind.Building => entry.copy(buttonClass = None)
      case _                        => entry

final case class DraftAssignmentKey(parentId: String, entry: MenuEntryRef)
