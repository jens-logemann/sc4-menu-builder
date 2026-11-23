package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{
  ManagedDisplayResourceEdit,
  ManagedGeneratedMenuButton,
  ManagedResourceOutputKey,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState
}
import ch.jevans.sc4menu.menu.{
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEditOperation,
  MenuButtonExportPlan,
  MenuButtonExportTargetPlan,
  MenuEntryRef,
  MenuExportIssue,
  MenuExportPlan,
  MenuExportTargetKey,
  MenuExportTargetPlan,
  MenuReorderOrigin,
  PatchedItemKind,
  PatchTargetReference
}
import ch.jevans.sc4menu.model.{Hex, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceEdit, DisplayTextField}

import scala.collection.mutable

final case class ExportPreviewMenuRef(id: String, label: String):
  def display: String = ExportPreviewMenuRef.displayLabel(id, label)
  def detail: String =
    val text = display
    if label.trim == id then s"$text ($id)"
    else if label.contains(id) then label
    else s"$text ($id)"

object ExportPreviewMenuRef:
  def displayLabel(id: String, label: String): String =
    val trimmed = label.trim
    if trimmed == id then I18n.text("export.menu.unknown")
    else trimmed.replace(s" ($id)", "")

final case class ExportPreviewOrderRef(parentId: String, parentLabel: String, order: Int):
  def display: String = I18n.text("export.order.inMenu", order + 1, ExportPreviewMenuRef.displayLabel(parentId, parentLabel))
  def detail: String = I18n.text("export.order.detail", ExportPreviewMenuRef.displayLabel(parentId, parentLabel), parentId, order + 1)

final case class ExportPreviewStats(
    changedTargets: Int,
    satisfiedTargets: Int,
    addedAssignments: Int,
    removedAssignments: Int,
    orderHints: Int,
    issues: Int,
    resourceEdits: Int = 0,
    managedRows: Int = 0
)

final case class ExportPreviewRow(
    target: MenuExportTargetPlan,
    entryLabel: String,
    unmanagedMenus: Vector[ExportPreviewMenuRef],
    currentMenus: Vector[ExportPreviewMenuRef],
    plannedMenus: Vector[ExportPreviewMenuRef],
    addedMenus: Vector[ExportPreviewMenuRef],
    removedMenus: Vector[ExportPreviewMenuRef],
    preservedMenus: Vector[ExportPreviewMenuRef],
    orderHints: Vector[ExportPreviewOrderRef],
    issueLabels: Vector[String],
    intentLabels: Vector[String]
):
  def withEntryLabel(label: String): ExportPreviewRow =
    if entryLabel == label then this else copy(entryLabel = label)

  def isPending: Boolean =
    target.isChanged

  def isSatisfied: Boolean =
    !isPending

  def stateLabel: String =
    if isSatisfied then I18n.text("export.state.satisfied")
    else if hasIssue then I18n.text("export.state.needsReview")
    else I18n.text("export.state.pending")

  def changeLabel: String =
    intentLabel

  def intentLabel: String =
    if intentLabels.nonEmpty then intentLabels.mkString(" + ")
    else if isSatisfied then I18n.text("export.intent.managedChange")
    else pendingIntentLabel

  private def pendingIntentLabel: String =
    (addedMenus.nonEmpty, removedMenus.nonEmpty, target.orderHints.nonEmpty) match
      case (true, true, true)   => I18n.text("export.intent.moveOrder")
      case (true, true, false)  => I18n.text("export.intent.move")
      case (true, false, true)  => I18n.text("export.intent.addOrder")
      case (true, false, false) => if currentMenus.isEmpty then I18n.text("export.intent.add") else I18n.text("export.intent.copy")
      case (false, true, true)  => I18n.text("export.intent.unassignOrder")
      case (false, true, false) => I18n.text("export.intent.unassign")
      case (false, false, true) => I18n.text("export.intent.reorder")
      case _                    => I18n.text("export.intent.change")

  def unmanagedMenuLabel: String =
    menuListLabel(unmanagedMenus)

  def currentMenuLabel: String =
    menuListLabel(currentMenus)

  def plannedMenuLabel: String =
    menuListLabel(plannedMenus)

  def orderLabel: String =
    orderHints.map(_.display).mkString(", ")

  def issueLabel: String =
    issueLabels.mkString(", ")

  def notesLabel: String =
    Vector(orderLabel, issueLabel).filter(_.nonEmpty).mkString("; ")

  def hasAddition: Boolean =
    addedMenus.nonEmpty

  def hasRemoval: Boolean =
    removedMenus.nonEmpty

  def hasOrderChange: Boolean =
    target.orderHints.nonEmpty

  def hasIssue: Boolean =
    issueLabels.nonEmpty

  def searchText: String =
    Vector(
      changeLabel,
      stateLabel,
      intentLabel,
      entryLabel,
      target.key.target.exemplarTgi.display,
      target.key.itemKind.toString,
      ExportPreviewRow.propertyLabel(target.key.sourcePropertyId),
      unmanagedMenus.map(_.detail).mkString(" "),
      currentMenus.map(_.detail).mkString(" "),
      plannedMenus.map(_.detail).mkString(" "),
      addedMenus.map(_.detail).mkString(" "),
      removedMenus.map(_.detail).mkString(" "),
      orderHints.map(_.detail).mkString(" "),
      issueLabel,
      target.sourcePatchFiles.mkString(" ")
    ).mkString(" ").toLowerCase(java.util.Locale.ROOT)

  private def menuListLabel(menus: Vector[ExportPreviewMenuRef]): String =
    if menus.isEmpty then ExportPreviewRow.NoExplicitAssignmentLabel
    else menus.map(_.display).mkString(", ")

object ExportPreviewRow:
  def NoExplicitAssignmentLabel: String = I18n.text("export.noExplicitAssignment")

  def propertyLabel(propertyId: Int): String =
    propertyId match
      case Sc4SubmenuProperties.BuildingSubmenus    => s"Building Submenus (${Hex.u32(propertyId)})"
      case Sc4SubmenuProperties.ItemSubmenuParentId => s"Item Submenu Parent ID (${Hex.u32(propertyId)})"
      case other                                    => Hex.u32(other)

enum ExportPreviewResourceState:
  case Pending
  case Satisfied
  case NeedsReview

  def label: String =
    this match
      case Pending     => I18n.text("export.state.pending")
      case Satisfied   => I18n.text("export.state.satisfied")
      case NeedsReview => I18n.text("export.state.needsReview")

object ExportPreviewResourceState:
  def fromHealth(
      health: ManagedProjectHealth,
      edit: ManagedDisplayResourceEdit
  ): ExportPreviewResourceState =
    fromHealth(
      health,
      health.resourceKeysByChangeId.getOrElse(edit.changeId, Set.empty),
      edit.updatedAt
    )

  def fromHealth(
      health: ManagedProjectHealth,
      expectedKeys: Set[ManagedResourceOutputKey],
      editUpdatedAt: Option[java.time.Instant]
  ): ExportPreviewResourceState =
    if hasResourceConflict(health, expectedKeys) || hasExternalResourceOverride(health, expectedKeys)
    then ExportPreviewResourceState.NeedsReview
    else if health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.MissingOutput]) ||
      hasStaleResourceOutput(health, expectedKeys)
    then ExportPreviewResourceState.Pending
    else if !health.resourceOutputEvaluated && expectedKeys.isEmpty then previewOnlyState(health, editUpdatedAt)
    else if health.state == ManagedProjectHealthState.NoManagedChanges then ExportPreviewResourceState.Pending
    else ExportPreviewResourceState.Satisfied

  private def previewOnlyState(
      health: ManagedProjectHealth,
      editUpdatedAt: Option[java.time.Instant]
  ): ExportPreviewResourceState =
    (editUpdatedAt, health.latestOutputModifiedAt) match
      case (Some(editTime), Some(outputTime)) if !editTime.isAfter(outputTime) =>
        ExportPreviewResourceState.Satisfied
      case _ =>
        ExportPreviewResourceState.Pending

  private def hasExternalResourceOverride(
      health: ManagedProjectHealth,
      expectedKeys: Set[ManagedResourceOutputKey]
  ): Boolean =
    val externalKeys =
      health.issues.collect { case ManagedProjectHealthIssue.ExternalResourceOverride(key, _, _) => key }.toSet
    expectedKeys.nonEmpty && externalKeys.exists(expectedKeys.contains)

  private def hasResourceConflict(
      health: ManagedProjectHealth,
      expectedKeys: Set[ManagedResourceOutputKey]
  ): Boolean =
    val conflictTgis =
      health.issues.collect { case ManagedProjectHealthIssue.ConflictingDisplayResources(conflicts) =>
        conflicts.map(_.entryTgi)
      }.flatten.toSet
    expectedKeys.exists(key => conflictTgis.contains(key.tgi))

  private def hasStaleResourceOutput(
      health: ManagedProjectHealth,
      expectedKeys: Set[ManagedResourceOutputKey]
  ): Boolean =
    expectedKeys.nonEmpty && health.resourceFindings.staleKeys.exists(expectedKeys.contains)

final case class ExportPreviewResourceRow(
    edit: ManagedDisplayResourceEdit,
    state: ExportPreviewResourceState,
    preferredParentIds: Vector[String] = Vector.empty
):
  def stateLabel: String = state.label
  def intentLabel: String = I18n.text("export.intent.editResources")
  def entryLabel: String = edit.target.displayLabel
  def unmanagedLocationLabel: String = I18n.text("export.location.currentDisplayResources")
  def plannedLocationLabel: String = I18n.text("export.location.managedDisplayResources")
  def notesLabel: String = fieldLabel
  def isPending: Boolean = !isSatisfied
  def isSatisfied: Boolean = state == ExportPreviewResourceState.Satisfied
  def hasAddition: Boolean = false
  def hasRemoval: Boolean = false
  def hasOrderChange: Boolean = false
  def hasIssue: Boolean = state == ExportPreviewResourceState.NeedsReview
  def hasResourceEdit: Boolean = true

  def fieldLabel: String =
    edit.fieldLabels.map {
      case "name"        => I18n.text("display.field.name")
      case "description" => I18n.text("display.field.description")
      case "icon"        => I18n.text("display.field.icon")
      case other         => other
    }.mkString(", ")

  def searchText: String =
    Vector(
      stateLabel,
      intentLabel,
      entryLabel,
      edit.target.ownerKind.toString,
      edit.target.targetTgi.display,
      edit.binding.targetTgi.display,
      edit.binding.nameKey.map(_.display).getOrElse(""),
      edit.binding.descriptionKey.map(_.display).getOrElse(""),
      edit.binding.iconInstanceId.map(Hex.u32).getOrElse(""),
      edit.edits.map(ExportPreviewResourceRow.editSearchText).mkString(" ")
    ).mkString(" ").toLowerCase(java.util.Locale.ROOT)

object ExportPreviewResourceRow:
  private def editSearchText(edit: DisplayResourceEdit): String =
    edit match
      case DisplayResourceEdit.Text(field, value) => s"${textFieldLabel(field)} $value"
      case DisplayResourceEdit.IconPng(bytes)     => s"icon png ${bytes.size} bytes"

  private def textFieldLabel(field: DisplayTextField): String =
    field match
      case DisplayTextField.Name        => I18n.text("display.field.name")
      case DisplayTextField.Description => I18n.text("display.field.description")

final case class ExportPreviewButtonRow(
    target: MenuButtonExportTargetPlan,
    buttonLabel: String,
    currentParent: Option[ExportPreviewMenuRef],
    plannedParent: Option[ExportPreviewMenuRef]
):
  def stateLabel: String =
    if isSatisfied then I18n.text("export.state.satisfied") else I18n.text("export.state.pending")

  def intentLabel: String =
    (target.hasParentChange, target.hasOrderChange) match
      case (true, true)   => I18n.text("export.intent.buttonMoveOrder")
      case (true, false)  => I18n.text("export.intent.buttonMove")
      case (false, true)  => I18n.text("export.intent.buttonOrder")
      case (false, false) => I18n.text("export.intent.buttonChange")

  def entryLabel: String = buttonLabel

  def unmanagedLocationLabel: String =
    currentParent.map(_.display).getOrElse(I18n.text("export.noParentMenu"))

  def plannedLocationLabel: String =
    plannedParent.map(_.display).getOrElse(I18n.text("export.noParentMenu"))

  def notesLabel: String =
    target.desiredItemOrder
      .filter(_ => target.orderTouched)
      .map(order => I18n.text("export.order.inMenu", order + 1, orderParentLabel))
      .getOrElse("")

  private def orderParentLabel: String =
    plannedParent.orElse(currentParent).map(_.display).getOrElse(I18n.text("export.noParentMenu"))

  def isPending: Boolean =
    target.isChanged

  def isSatisfied: Boolean =
    !isPending

  def hasAddition: Boolean =
    target.hasParentChange

  def hasRemoval: Boolean =
    target.hasParentChange

  def hasOrderChange: Boolean =
    target.hasOrderChange

  def hasIssue: Boolean =
    false

  def hasResourceEdit: Boolean =
    false

  def searchText: String =
    Vector(
      stateLabel,
      intentLabel,
      buttonLabel,
      target.targetTgi.display,
      target.buttonId.getOrElse(""),
      currentParent.map(_.detail).getOrElse(""),
      plannedParent.map(_.detail).getOrElse(""),
      target.sourceFile.toString,
      notesLabel
    ).mkString(" ").toLowerCase(java.util.Locale.ROOT)

enum ExportPreviewGeneratedButtonState:
  case Pending
  case Satisfied
  case NeedsReview

  def label: String =
    this match
      case Pending     => I18n.text("export.state.pending")
      case Satisfied   => I18n.text("export.state.satisfied")
      case NeedsReview => I18n.text("export.state.needsReview")

object ExportPreviewGeneratedButtonState:
  def fromHealth(
      health: ManagedProjectHealth,
      changeId: String,
      buttonTgi: TgiKey,
      updatedAt: Option[java.time.Instant]
  ): ExportPreviewGeneratedButtonState =
    if health.issues.exists {
        case ManagedProjectHealthIssue.InvalidGeneratedButtonIcon(issueTgi, _) => issueTgi == buttonTgi
        case _ => false
      }
    then NeedsReview
    else if health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.MissingOutput]) ||
      health.generatedButtonFindings.staleChangeIds.contains(changeId)
    then Pending
    else if !health.resourceOutputEvaluated then previewOnlyState(health, updatedAt)
    else if health.state == ManagedProjectHealthState.NoManagedChanges then Pending
    else Satisfied

  private def previewOnlyState(
      health: ManagedProjectHealth,
      updatedAt: Option[java.time.Instant]
  ): ExportPreviewGeneratedButtonState =
    (updatedAt, health.latestOutputModifiedAt) match
      case (Some(changeTime), Some(outputTime)) if !changeTime.isAfter(outputTime) =>
        ExportPreviewGeneratedButtonState.Satisfied
      case _ =>
        ExportPreviewGeneratedButtonState.Pending

final case class ExportPreviewGeneratedButtonRow(
    generated: ManagedGeneratedMenuButton,
    plannedParent: ExportPreviewMenuRef,
    state: ExportPreviewGeneratedButtonState
):
  def stateLabel: String = state.label
  def intentLabel: String = I18n.text("export.intent.createSubmenuButton")
  def entryLabel: String = generated.label
  def unmanagedLocationLabel: String = I18n.text("export.location.notInstalled")
  def plannedLocationLabel: String = plannedParent.display
  def notesLabel: String = I18n.text("export.order.itemOrderInMenu", generated.button.spec.itemOrder, plannedParent.display)
  def isPending: Boolean = !isSatisfied
  def isSatisfied: Boolean = state == ExportPreviewGeneratedButtonState.Satisfied
  def hasAddition: Boolean = true
  def hasRemoval: Boolean = false
  def hasOrderChange: Boolean = false
  def hasIssue: Boolean = state == ExportPreviewGeneratedButtonState.NeedsReview
  def hasResourceEdit: Boolean = false

  def searchText: String =
    Vector(
      stateLabel,
      intentLabel,
      entryLabel,
      generated.button.entryTgi.display,
      generated.button.buttonIdHex,
      plannedParent.detail,
      notesLabel
    ).mkString(" ").toLowerCase(java.util.Locale.ROOT)

final case class ExportPreviewModel(
    rows: Vector[ExportPreviewRow],
    buttonRows: Vector[ExportPreviewButtonRow],
    generatedButtonRows: Vector[ExportPreviewGeneratedButtonRow],
    resourceRows: Vector[ExportPreviewResourceRow],
    stats: ExportPreviewStats
):
  def isEmpty: Boolean = rows.isEmpty && buttonRows.isEmpty && generatedButtonRows.isEmpty && resourceRows.isEmpty

  def withEntryLabels(entryLabel: MenuEntryRef => String): ExportPreviewModel =
    if rows.isEmpty then this
    else
      val labelCache = mutable.Map.empty[MenuEntryRef, String]
      def cachedLabel(entry: MenuEntryRef): String =
        labelCache.getOrElseUpdate(entry, entryLabel(entry))
      copy(rows = rows.map(row => row.withEntryLabel(cachedLabel(row.target.key.entry))))

object ExportPreviewModel:
  val Empty: ExportPreviewModel =
    ExportPreviewModel(Vector.empty, Vector.empty, Vector.empty, Vector.empty, ExportPreviewStats(0, 0, 0, 0, 0, 0, 0, 0))

  def fromPlan(
      plan: MenuExportPlan,
      entryLabel: MenuEntryRef => String,
      parentLabel: String => String,
      intentLabels: MenuExportTargetPlan => Vector[String] = _ => Vector.empty,
      unmanagedBase: Option[MenuAssignmentIndex] = None,
      resourceEdits: Vector[ManagedDisplayResourceEdit] = Vector.empty,
      generatedButtons: Vector[ManagedGeneratedMenuButton] = Vector.empty,
      managedHealth: ManagedProjectHealth = ManagedProjectHealth.Empty,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      buttonLabel: MenuButtonExportTargetPlan => String = target => target.buttonId.getOrElse(target.targetTgi.display)
  ): ExportPreviewModel =
    val issuesByKey = plan.issues.groupBy(issueKey).view.mapValues(_.map(issueLabel)).toMap
    val unmanagedParentsByKey = unmanagedBase.map(parentState).getOrElse(Map.empty)
    val parentLabelCache = mutable.Map.empty[String, String]
    val entryLabelCache = mutable.Map.empty[MenuEntryRef, String]
    def cachedParentLabel(parentId: String): String =
      parentLabelCache.getOrElseUpdate(parentId, parentLabel(parentId))
    def cachedEntryLabel(entry: MenuEntryRef): String =
      entryLabelCache.getOrElseUpdate(entry, entryLabel(entry))
    val rows =
      plan.targets.map { target =>
        val current = menuRefs(target.baseParents, cachedParentLabel)
        val planned = menuRefs(target.desiredParents, cachedParentLabel)
        ExportPreviewRow(
          target = target,
          entryLabel = cachedEntryLabel(target.key.entry),
          unmanagedMenus = menuRefs(unmanagedParentsByKey.getOrElse(target.key, target.baseParents), cachedParentLabel),
          currentMenus = current,
          plannedMenus = planned,
          addedMenus = menuRefs(target.addedParents, cachedParentLabel),
          removedMenus = menuRefs(target.removedParents, cachedParentLabel),
          preservedMenus = menuRefs(target.preservedParents, cachedParentLabel),
          orderHints = target.orderHints.map(hint => ExportPreviewOrderRef(hint.parentId, cachedParentLabel(hint.parentId), hint.order)),
          issueLabels = issuesByKey.getOrElse(target.key, Vector.empty),
          intentLabels = intentLabels(target).distinct
        )
      }
    val preferredResourceParents =
      resourcePreferredParents(plan, unmanagedBase)
    val resourceRows =
      resourceEdits.map { edit =>
        ExportPreviewResourceRow(
          edit,
          ExportPreviewResourceState.fromHealth(managedHealth, edit),
          preferredResourceParents.getOrElse(edit.target.targetTgi, Vector.empty)
        )
      }
    val buttonRows =
      buttonPlan.targets.map { target =>
        ExportPreviewButtonRow(
          target = target,
          buttonLabel = buttonLabel(target),
          currentParent = target.baseParentId.map(id => ExportPreviewMenuRef(id, cachedParentLabel(id))),
          plannedParent = target.desiredParentId.map(id => ExportPreviewMenuRef(id, cachedParentLabel(id)))
        )
      }
    val generatedButtonRows =
      generatedButtons.map { generated =>
        ExportPreviewGeneratedButtonRow(
          generated = generated,
          plannedParent = ExportPreviewMenuRef(Hex.u32(generated.button.spec.parentId), cachedParentLabel(Hex.u32(generated.button.spec.parentId))),
          state = ExportPreviewGeneratedButtonState.fromHealth(
            managedHealth,
            generated.changeId,
            generated.button.entryTgi,
            generated.updatedAt
          )
        )
      }
    ExportPreviewModel(
      rows = rows,
      buttonRows = buttonRows,
      generatedButtonRows = generatedButtonRows,
      resourceRows = resourceRows,
      stats = ExportPreviewStats(
        changedTargets = plan.changedTargets.size + buttonRows.count(_.isPending) + generatedButtonRows.count(_.isPending),
        satisfiedTargets = plan.satisfiedTargets.size + buttonRows.count(_.isSatisfied) + generatedButtonRows.count(_.isSatisfied) + resourceRows.count(_.isSatisfied),
        addedAssignments = plan.addedAssignmentCount + generatedButtonRows.count(!_.isSatisfied),
        removedAssignments = plan.removedAssignmentCount,
        orderHints = plan.orderChangeCount + buttonRows.count(_.hasOrderChange),
        issues = plan.issues.size + buttonRows.count(_.hasIssue) + generatedButtonRows.count(_.hasIssue) + resourceRows.count(_.hasIssue),
        resourceEdits = resourceRows.count(!_.isSatisfied),
        managedRows = rows.size + buttonRows.size + generatedButtonRows.size + resourceRows.size
      )
    )

  private def menuRefs(ids: Vector[String], parentLabel: String => String): Vector[ExportPreviewMenuRef] =
    ids.map(id => ExportPreviewMenuRef(id, parentLabel(id)))

  private def parentState(index: MenuAssignmentIndex): Map[MenuExportTargetKey, Vector[String]] =
    index.assignments
      .groupBy(MenuExportTargetKey.forAssignment)
      .view
      .mapValues(_.map(_.parentId).distinct)
      .toMap

  private def resourcePreferredParents(
      plan: MenuExportPlan,
      unmanagedBase: Option[MenuAssignmentIndex]
  ): Map[TgiKey, Vector[String]] =
    val planParents =
      plan.targets
        .groupBy(_.key.entry.targetTgi)
        .view
        .mapValues(targets =>
          targets.flatMap(target => target.addedParents ++ target.desiredParents ++ target.baseParents).distinct
        )
        .toMap
    val unmanagedParents =
      unmanagedBase
        .map(_.assignments
          .groupBy(_.targetTgi)
          .view
          .mapValues(_.map(_.parentId).distinct)
          .toMap)
        .getOrElse(Map.empty)
    (planParents.keySet ++ unmanagedParents.keySet).map { targetTgi =>
      targetTgi -> (planParents.getOrElse(targetTgi, Vector.empty) ++ unmanagedParents.getOrElse(targetTgi, Vector.empty)).distinct
    }.toMap

  private def issueKey(issue: MenuExportIssue): MenuExportTargetKey =
    issue match
      case MenuExportIssue.ClearsAllParents(key)      => key
      case MenuExportIssue.UnknownItemKind(key)       => key
      case MenuExportIssue.MultipleOrderHints(key, _) => key

  private def issueLabel(issue: MenuExportIssue): String =
    issue match
      case MenuExportIssue.ClearsAllParents(_) =>
        I18n.text("export.issue.clearsAllParents")
      case MenuExportIssue.UnknownItemKind(_) =>
        I18n.text("export.issue.unknownItemKind")
      case MenuExportIssue.MultipleOrderHints(_, _) =>
        I18n.text("export.issue.conflictingOrderHints")

final case class ExportPreviewIntentResolver(operations: Vector[MenuEditOperation]):
  def labelsFor(target: MenuExportTargetPlan): Vector[String] =
    val direct =
      labelsByPropertyAndEntry.getOrElse(
        (target.key.sourcePropertyId, target.key.entry),
        rawLabelsByEntry.getOrElse(target.key.entry, Set.empty)
      )
    val buildingFallback =
      if target.key.itemKind == PatchedItemKind.Building then buildingLabelsByTarget.getOrElse(target.key.entry.target, Set.empty)
      else Set.empty
    val labels = direct ++ buildingFallback
    ExportPreviewIntentResolver.OrderedLabels.filter(labels.contains)

  private lazy val labelsByPropertyAndEntry: Map[(Int, MenuEntryRef), Set[String]] =
    val labelsByEntry = rawLabelsByEntry
    val result = mutable.Map.empty[(Int, MenuEntryRef), mutable.Set[String]]
    labelsByEntry.foreach { case (entry, labels) =>
      ExportPreviewIntentResolver.KnownSubmenuPropertyIds.foreach { propertyId =>
        val key = propertyId -> MenuExportTargetKey.normalizedEntry(entry, propertyId)
        result.getOrElseUpdate(key, mutable.Set.empty).addAll(labels)
      }
    }
    result.view.mapValues(_.toSet).toMap

  private lazy val buildingLabelsByTarget: Map[PatchTargetReference, Set[String]] =
    val result = mutable.Map.empty[PatchTargetReference, mutable.Set[String]]
    rawLabelsByEntry.foreach { case (entry, labels) =>
      if entry.itemKind == PatchedItemKind.Building then
        result.getOrElseUpdate(entry.target, mutable.Set.empty).addAll(labels)
    }
    result.view.mapValues(_.toSet).toMap

  private lazy val rawLabelsByEntry: Map[MenuEntryRef, Set[String]] =
    val result = mutable.Map.empty[MenuEntryRef, mutable.Set[String]]
    def add(entry: MenuEntryRef, label: String): Unit =
      result.getOrElseUpdate(entry, mutable.Set.empty).add(label)
    operations.foreach {
      case MenuEditOperation.Add(_, entry) =>
        add(entry, I18n.text("export.intent.add"))
      case MenuEditOperation.CopySource(_, _) =>
        ()
      case MenuEditOperation.CopyTo(_, entry) =>
        add(entry, I18n.text("export.intent.copy"))
      case MenuEditOperation.Move(_, _, entry) =>
        add(entry, I18n.text("export.intent.move"))
      case MenuEditOperation.Remove(_, entry) =>
        add(entry, I18n.text("export.intent.unassign"))
      case MenuEditOperation.Reorder(_, _, changedEntries, _, MenuReorderOrigin.Explicit) =>
        changedEntries.foreach(entry => add(entry, I18n.text("export.intent.order")))
      case MenuEditOperation.Reorder(_, _, changedEntries, _, MenuReorderOrigin.DerivedFromPlacement(_)) =>
        changedEntries.foreach(entry => add(entry, I18n.text("export.intent.derivedOrderSupport")))
      case MenuEditOperation.MoveButton(_, _, _) | MenuEditOperation.ReorderButtons(_, _, _, _) =>
        ()
    }
    result.view.mapValues(_.toSet).toMap

object ExportPreviewIntentResolver:
  def fromDraft(draft: MenuEditDraft): ExportPreviewIntentResolver =
    ExportPreviewIntentResolver(draft.operations)

  private val KnownSubmenuPropertyIds: Vector[Int] =
    Vector(Sc4SubmenuProperties.BuildingSubmenus, Sc4SubmenuProperties.ItemSubmenuParentId)

  def OrderedLabels: Vector[String] =
    Vector(
      I18n.text("export.intent.add"),
      I18n.text("export.intent.copy"),
      I18n.text("export.intent.move"),
      I18n.text("export.intent.unassign"),
      I18n.text("export.intent.order"),
      I18n.text("export.intent.derivedOrderSupport")
    )
