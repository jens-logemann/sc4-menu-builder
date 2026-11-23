package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.{ItemButtonClass, Sc4SubmenuProperties, TgiKey}

import java.nio.file.Path
import scala.collection.mutable

final case class MenuExportTargetKey(
    entry: MenuEntryRef,
    sourcePropertyId: Int
):
  def target: PatchTargetReference = entry.target
  def itemKind: PatchedItemKind = entry.itemKind
  def buttonClass: Option[Int] = entry.buttonClass

object MenuExportTargetKey:
  def forAssignment(assignment: MenuEntryAssignment): MenuExportTargetKey =
    forEntry(
      MenuEntryRef(assignment.itemKind, assignment.target, assignment.buttonClass),
      assignment.sourcePropertyId
    )

  def forEntry(entry: MenuEntryRef, sourcePropertyId: Int): MenuExportTargetKey =
    MenuExportTargetKey(normalizedEntry(entry, sourcePropertyId), sourcePropertyId)

  def normalizedEntry(entry: MenuEntryRef, sourcePropertyId: Int): MenuEntryRef =
    sourcePropertyId match
      case Sc4SubmenuProperties.BuildingSubmenus =>
        entry.copy(buttonClass = None)
      case Sc4SubmenuProperties.ItemSubmenuParentId =>
        entry.copy(buttonClass = entry.buttonClass.orElse(defaultItemButtonClass(entry.itemKind)))
      case _ =>
        entry

  private def defaultItemButtonClass(itemKind: PatchedItemKind): Option[Int] =
    itemKind match
      case PatchedItemKind.Building => Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id)
      case PatchedItemKind.Network  => Some(ItemButtonClass.NetworkItemInSubmenu.id)
      case PatchedItemKind.Flora    => Some(ItemButtonClass.FloraItemInSubmenu.id)
      case PatchedItemKind.Unknown  => None

final case class MenuExportOrderHint(
    parentId: String,
    order: Int
)

enum MenuExportGeneratedTargetKey:
  case Relationship(key: MenuExportTargetKey)
  case ItemOrder(targetTgi: TgiKey)

object MenuExportGeneratedTargetKey:
  def forAssignment(assignment: MenuEntryAssignment): MenuExportGeneratedTargetKey =
    Relationship(MenuExportTargetKey.forAssignment(assignment))

  def forOrderPatch(patch: MenuEntryOrderPatch): MenuExportGeneratedTargetKey =
    ItemOrder(patch.targetTgi)

  def forManagedOutputTarget(
      target: MenuExportTargetPlan,
      floraCycleIndex: Option[FloraCycleIndex]
  ): Vector[MenuExportGeneratedTargetKey] =
    relationshipKeys(target, floraCycleIndex) ++ itemOrderKeys(target)

  def forManagedOutputPlan(
      plan: MenuExportPlan,
      floraCycleIndex: Option[FloraCycleIndex]
  ): Set[MenuExportGeneratedTargetKey] =
    plan.targets
      .filter(_.hasManagedOutputIntent)
      .flatMap(forManagedOutputTarget(_, floraCycleIndex))
      .toSet

  def forManagedOutputButtonPlan(
      plan: MenuButtonExportPlan
  ): Set[MenuExportGeneratedTargetKey] =
    plan.targets
      .filter(_.hasManagedOutputIntent)
      .flatMap(forManagedOutputButtonTarget)
      .toSet

  private def forManagedOutputButtonTarget(target: MenuButtonExportTargetPlan): Vector[MenuExportGeneratedTargetKey] =
    buttonRelationshipKeys(target) ++ buttonItemOrderKeys(target)

  private def relationshipKeys(
      target: MenuExportTargetPlan,
      floraCycleIndex: Option[FloraCycleIndex]
  ): Vector[MenuExportGeneratedTargetKey] =
    if !target.writesRelationship then Vector.empty
    else relationshipTargetTgis(target.key, floraCycleIndex).map { tgi =>
      val entry = target.key.entry.copy(target = PatchTargetReference(tgi.gid, tgi.iid))
      Relationship(MenuExportTargetKey.forEntry(entry, target.key.sourcePropertyId))
    }

  private def itemOrderKeys(target: MenuExportTargetPlan): Vector[MenuExportGeneratedTargetKey] =
    if target.orderHints.isEmpty then Vector.empty
    else Vector(ItemOrder(target.key.target.exemplarTgi))

  private def buttonRelationshipKeys(target: MenuButtonExportTargetPlan): Vector[MenuExportGeneratedTargetKey] =
    if !target.relationshipTouched || target.desiredParentId.isEmpty then Vector.empty
    else
      val entry = MenuEntryRef(
        PatchedItemKind.Unknown,
        PatchTargetReference(target.targetTgi.gid, target.targetTgi.iid),
        Some(ItemButtonClass.SubmenuButton.id)
      )
      Vector(Relationship(MenuExportTargetKey.forEntry(entry, Sc4SubmenuProperties.ItemSubmenuParentId)))

  private def buttonItemOrderKeys(target: MenuButtonExportTargetPlan): Vector[MenuExportGeneratedTargetKey] =
    if !target.orderTouched || target.desiredItemOrder.isEmpty then Vector.empty
    else Vector(ItemOrder(target.targetTgi))

  def relationshipTargetTgis(
      key: MenuExportTargetKey,
      floraCycleIndex: Option[FloraCycleIndex]
  ): Vector[TgiKey] =
    if key.itemKind == PatchedItemKind.Flora then
      floraCycleIndex
        .flatMap(_.cycleFor(key.target.exemplarTgi))
        .map(_.members)
        .getOrElse(Vector(key.target.exemplarTgi))
        .distinct
    else Vector(key.target.exemplarTgi)

enum MenuExportIssue:
  case ClearsAllParents(key: MenuExportTargetKey)
  case UnknownItemKind(key: MenuExportTargetKey)
  case MultipleOrderHints(key: MenuExportTargetKey, hints: Vector[MenuExportOrderHint])

final case class MenuExportTargetPlan(
    key: MenuExportTargetKey,
    baseParents: Vector[String],
    desiredParents: Vector[String],
    sourcePatchFiles: Vector[Path],
    baseItemOrder: Option[Int],
    orderHints: Vector[MenuExportOrderHint],
    relationshipTouched: Boolean = false
):
  lazy val addedParents: Vector[String] =
    desiredParents.filterNot(baseParents.toSet)

  lazy val removedParents: Vector[String] =
    baseParents.filterNot(desiredParents.toSet)

  lazy val preservedParents: Vector[String] =
    desiredParents.filter(baseParents.toSet)

  def hasParentChange: Boolean =
    addedParents.nonEmpty || removedParents.nonEmpty

  def desiredItemOrder: Option[Int] =
    orderHints.headOption.map(_.order)

  def hasOrderChange: Boolean =
    desiredItemOrder.exists(order => !baseItemOrder.contains(order))

  def writesRelationship: Boolean =
    relationshipTouched && desiredParents.nonEmpty

  def writesItemOrder: Boolean =
    orderHints.nonEmpty

  def hasManagedOutputIntent: Boolean =
    relationshipTouched || writesItemOrder

  def isChanged: Boolean =
    hasParentChange || hasOrderChange

final case class MenuExportPlan(
    targets: Vector[MenuExportTargetPlan],
    issues: Vector[MenuExportIssue]
):
  def changedTargets: Vector[MenuExportTargetPlan] =
    targets.filter(_.isChanged)

  def satisfiedTargets: Vector[MenuExportTargetPlan] =
    targets.filterNot(_.isChanged)

  def addedAssignmentCount: Int =
    changedTargets.map(_.addedParents.size).sum

  def removedAssignmentCount: Int =
    changedTargets.map(_.removedParents.size).sum

  def orderChangeCount: Int =
    changedTargets.map(target => if target.hasOrderChange then target.orderHints.size else 0).sum

object MenuExportPlan:
  def fromDraft(draft: MenuEditDraft): MenuExportPlan =
    fromDraft(draft, MenuExportBaseState.fromIndex(draft.base))

  def fromDraft(draft: MenuEditDraft, baseState: MenuExportBaseState): MenuExportPlan =
    val baseOrders = baseState.itemOrders
    val base = baseState.targetMap
    val desired = mutable.LinkedHashMap.from(baseState.targets.map { case (key, value) => key -> ExportTargetState.fromBase(value) })
    val sourcePropertyIndex = SourcePropertyIndex.fromDesired(desired)
    val touchedKeys = mutable.LinkedHashSet.empty[MenuExportTargetKey]
    val relationshipTouchedKeys = mutable.LinkedHashSet.empty[MenuExportTargetKey]
    val copySourcePropertyByEntry = mutable.Map.empty[MenuEntryRef, Int]

    draft.operations.foreach {
      case MenuEditOperation.Add(parentId, entry) =>
        val key = exportKey(entry, desiredSourceProperty(sourcePropertyIndex, parentId, entry))
        touchedKeys += key
        relationshipTouchedKeys += key
        addParent(desired, sourcePropertyIndex, key, parentId)

      case MenuEditOperation.CopySource(parentId, entry) =>
        val sourceProperty = desiredSourceProperty(sourcePropertyIndex, parentId, entry)
        val key = exportKey(entry, sourceProperty)
        touchedKeys += key
        relationshipTouchedKeys += key
        addParent(desired, sourcePropertyIndex, key, parentId)
        copySourcePropertyByEntry += entry -> sourceProperty

      case MenuEditOperation.CopyTo(parentId, entry) =>
        val sourceProperty = copySourcePropertyByEntry
          .get(entry)
          .getOrElse(desiredSourceProperty(sourcePropertyIndex, parentId, entry))
        val key = exportKey(entry, sourceProperty)
        touchedKeys += key
        relationshipTouchedKeys += key
        addParent(desired, sourcePropertyIndex, key, parentId)

      case MenuEditOperation.Move(fromParentId, toParentId, entry) =>
        val sourceProperty = desiredSourceProperty(sourcePropertyIndex, fromParentId, entry)
        val key = exportKey(entry, sourceProperty)
        touchedKeys += key
        relationshipTouchedKeys += key
        removeParent(desired, sourcePropertyIndex, key, fromParentId)
        addParent(desired, sourcePropertyIndex, key, toParentId)

      case MenuEditOperation.Remove(parentId, entry) =>
        val sourceProperty = desiredSourceProperty(sourcePropertyIndex, parentId, entry)
        val key = exportKey(entry, sourceProperty)
        touchedKeys += key
        relationshipTouchedKeys += key
        removeParent(desired, sourcePropertyIndex, key, parentId)

      case MenuEditOperation.Reorder(_, _, _, _, _) =>
        ()
      case MenuEditOperation.MoveButton(_, _, _) =>
        ()
      case MenuEditOperation.ReorderButtons(_, _, _, _) =>
        ()
    }

    val orderHints = finalOrderHints(draft, desired, sourcePropertyIndex, baseOrders)
    orderHints.foreach { case (key, hint) =>
      touchedKeys += key
      val target = desired.getOrElseUpdate(key, ExportTargetState.empty(baseOrders.get(key.target.exemplarTgi)))
      target.orderHints += hint
    }

    val targets =
      (base.keySet ++ desired.keySet).toVector
        .filter(touchedKeys.contains)
        .map { key =>
          val baseTarget = base.get(key)
          val desiredTarget = desired.getOrElse(key, ExportTargetState.empty(baseOrders.get(key.target.exemplarTgi)))
          MenuExportTargetPlan(
            key = key,
            baseParents = baseTarget.map(_.parents).getOrElse(Vector.empty),
            desiredParents = desiredTarget.parents.toVector,
            sourcePatchFiles = baseTarget.map(_.sourcePatchFiles).getOrElse(Vector.empty),
            baseItemOrder = desiredTarget.baseItemOrder.orElse(baseTarget.flatMap(_.baseItemOrder)).orElse(baseOrders.get(key.target.exemplarTgi)),
            orderHints = desiredTarget.orderHints.toVector.sortBy(_.parentId),
            relationshipTouched = relationshipTouchedKeys.contains(key)
          )
        }
        .sortBy(plan =>
          (
            plan.key.sourcePropertyId,
            plan.key.itemKind.toString,
            plan.key.target.exemplarTgi.display,
            plan.key.buttonClass.getOrElse(Int.MinValue)
          )
        )

    MenuExportPlan(targets, issues(targets.filter(target => target.isChanged || target.orderHints.nonEmpty || target.relationshipTouched)))

  private def finalOrderHints(
      draft: MenuEditDraft,
      desired: mutable.LinkedHashMap[MenuExportTargetKey, ExportTargetState],
      sourcePropertyIndex: SourcePropertyIndex,
      baseOrders: Map[TgiKey, Int]
  ): Vector[(MenuExportTargetKey, MenuExportOrderHint)] =
    draft.operations
      .collect { case MenuEditOperation.Reorder(parentId, _, changedEntries, _, _) => parentId -> changedEntries }
      .flatMap { case (parentId, changedEntries) =>
        changedEntries.toVector.flatMap { entry =>
          Option.when(draft.orderChanged(parentId, entry)) {
            val sourceProperty = desiredSourceProperty(sourcePropertyIndex, parentId, entry)
            val key = exportKey(entry, sourceProperty)
            desired.getOrElseUpdate(key, ExportTargetState.empty(baseOrders.get(key.target.exemplarTgi)))
            key -> MenuExportOrderHint(parentId, draft.orderHint(parentId, entry).getOrElse(0))
          }
        }
      }
      .distinct

  private def desiredSourceProperty(
      sourcePropertyIndex: SourcePropertyIndex,
      parentId: String,
      entry: MenuEntryRef
  ): Int =
    sourcePropertyIndex
      .firstSourceProperty(parentId, entry)
      .getOrElse(defaultSourceProperty(entry.itemKind))

  private def defaultSourceProperty(itemKind: PatchedItemKind): Int =
    MenuExportSourceProperty.defaultFor(itemKind)

  private def exportKey(entry: MenuEntryRef, sourcePropertyId: Int): MenuExportTargetKey =
    MenuExportTargetKey.forEntry(entry, sourcePropertyId)

  private def normalizedEntry(entry: MenuEntryRef, sourcePropertyId: Int): MenuEntryRef =
    MenuExportTargetKey.normalizedEntry(entry, sourcePropertyId)

  private def addParent(
      desired: mutable.LinkedHashMap[MenuExportTargetKey, ExportTargetState],
      sourcePropertyIndex: SourcePropertyIndex,
      key: MenuExportTargetKey,
      parentId: String
  ): Unit =
    desired.getOrElseUpdate(key, ExportTargetState.empty()).parents += parentId
    sourcePropertyIndex.add(parentId, key)

  private def removeParent(
      desired: mutable.LinkedHashMap[MenuExportTargetKey, ExportTargetState],
      sourcePropertyIndex: SourcePropertyIndex,
      key: MenuExportTargetKey,
      parentId: String
  ): Unit =
    desired.get(key).foreach(_.parents -= parentId)
    sourcePropertyIndex.remove(parentId, key)

  private def issues(targets: Vector[MenuExportTargetPlan]): Vector[MenuExportIssue] =
    targets.flatMap { target =>
      Vector(
        Option.when(target.relationshipTouched && target.baseParents.nonEmpty && target.desiredParents.isEmpty)(
          MenuExportIssue.ClearsAllParents(target.key)
        ),
        Option.when(target.key.itemKind == PatchedItemKind.Unknown)(MenuExportIssue.UnknownItemKind(target.key)),
        Option.when(target.orderHints.map(_.order).distinct.size > 1)(MenuExportIssue.MultipleOrderHints(target.key, target.orderHints))
      ).flatten
    }

  private final case class ExportTargetState(
      parents: mutable.LinkedHashSet[String],
      sourcePatchFiles: mutable.LinkedHashSet[Path],
      baseItemOrder: Option[Int],
      orderHints: mutable.ArrayBuffer[MenuExportOrderHint]
  )

  private object ExportTargetState:
    def empty(baseItemOrder: Option[Int] = None): ExportTargetState =
      ExportTargetState(mutable.LinkedHashSet.empty, mutable.LinkedHashSet.empty, baseItemOrder, mutable.ArrayBuffer.empty)

    def fromBase(base: MenuExportBaseTargetState): ExportTargetState =
      ExportTargetState(
        mutable.LinkedHashSet.from(base.parents),
        mutable.LinkedHashSet.from(base.sourcePatchFiles),
        base.baseItemOrder,
        mutable.ArrayBuffer.empty
      )

  private final class SourcePropertyIndex(
      byParent: mutable.Map[String, ParentSourcePropertyIndex]
  ):
    def firstSourceProperty(parentId: String, entry: MenuEntryRef): Option[Int] =
      byParent.get(parentId).flatMap(_.firstSourceProperty(entry))

    def add(parentId: String, key: MenuExportTargetKey): Unit =
      byParent.getOrElseUpdate(parentId, ParentSourcePropertyIndex.empty).add(key)

    def remove(parentId: String, key: MenuExportTargetKey): Unit =
      byParent.get(parentId).foreach { index =>
        index.remove(key)
        if index.isEmpty then byParent -= parentId
      }

  private final class ParentSourcePropertyIndex private (
      keys: mutable.LinkedHashMap[MenuExportTargetKey, Unit],
      lookup: mutable.Map[SourcePropertyLookupKey, MenuExportTargetKey],
      ranks: mutable.Map[MenuExportTargetKey, Int],
      sourcePropertyIds: mutable.LinkedHashSet[Int],
      private var nextRank: Int
  ):
    def isEmpty: Boolean =
      keys.isEmpty

    def firstSourceProperty(entry: MenuEntryRef): Option[Int] =
      val candidates =
        sourcePropertyIds.iterator.flatMap { sourcePropertyId =>
          lookup.get(SourcePropertyLookupKey(sourcePropertyId, normalizedEntry(entry, sourcePropertyId)))
        }
      candidates.minByOption(key => ranks.getOrElse(key, Int.MaxValue)).map(_.sourcePropertyId)

    def add(key: MenuExportTargetKey): Unit =
      if !keys.contains(key) then
        keys += key -> ()
        lookup += SourcePropertyLookupKey.forKey(key) -> key
        ranks += key -> nextRank
        sourcePropertyIds += key.sourcePropertyId
        nextRank += 1

    def remove(key: MenuExportTargetKey): Unit =
      keys -= key
      lookup -= SourcePropertyLookupKey.forKey(key)
      ranks -= key

  private object ParentSourcePropertyIndex:
    def empty: ParentSourcePropertyIndex =
      ParentSourcePropertyIndex(
        mutable.LinkedHashMap.empty,
        mutable.Map.empty,
        mutable.Map.empty,
        mutable.LinkedHashSet.empty,
        0
      )

  private final case class SourcePropertyLookupKey(sourcePropertyId: Int, entry: MenuEntryRef)

  private object SourcePropertyLookupKey:
    def forKey(key: MenuExportTargetKey): SourcePropertyLookupKey =
      SourcePropertyLookupKey(key.sourcePropertyId, key.entry)

  private object SourcePropertyIndex:
    def fromDesired(
        desired: mutable.LinkedHashMap[MenuExportTargetKey, ExportTargetState]
    ): SourcePropertyIndex =
      val byParent = mutable.LinkedHashMap.empty[String, ParentSourcePropertyIndex]
      desired.foreach { case (key, target) =>
        target.parents.foreach { parentId =>
          byParent.getOrElseUpdate(parentId, ParentSourcePropertyIndex.empty).add(key)
        }
      }
      SourcePropertyIndex(byParent)
