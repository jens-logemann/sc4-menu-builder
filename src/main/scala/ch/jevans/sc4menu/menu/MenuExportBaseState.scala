package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.Path
import scala.collection.mutable

final case class MenuExportBaseTargetState(
    parents: Vector[String],
    sourcePatchFiles: Vector[Path],
    baseItemOrder: Option[Int]
)

final case class MenuExportBaseState(
    targets: Vector[(MenuExportTargetKey, MenuExportBaseTargetState)],
    itemOrders: Map[TgiKey, Int]
):
  lazy val targetMap: Map[MenuExportTargetKey, MenuExportBaseTargetState] =
    targets.toMap

  def withImplicitEntries(vanillaEntries: VanillaMenuEntryIndex): MenuExportBaseState =
    MenuExportBaseState.withImplicitEntries(this, vanillaEntries)

object MenuExportBaseState:
  val Empty: MenuExportBaseState =
    MenuExportBaseState(Vector.empty, Map.empty)

  def fromIndex(index: MenuAssignmentIndex): MenuExportBaseState =
    val itemOrders = index.orderPatches.map(patch => patch.targetTgi -> patch.order).toMap
    val state = mutable.LinkedHashMap.empty[MenuExportTargetKey, MutableBaseTargetState]
    index.assignments.foreach { assignment =>
      val key = MenuExportTargetKey.forAssignment(assignment)
      val target = state.getOrElseUpdate(key, MutableBaseTargetState.empty(itemOrders.get(key.target.exemplarTgi)))
      target.parents += assignment.parentId
      target.sourcePatchFiles += assignment.patchFile
    }
    fromMutableState(state, itemOrders)

  def fromIndexAndImplicitEntries(index: MenuAssignmentIndex, vanillaEntries: VanillaMenuEntryIndex): MenuExportBaseState =
    fromIndex(index).withImplicitEntries(vanillaEntries)

  private def withImplicitEntries(base: MenuExportBaseState, vanillaEntries: VanillaMenuEntryIndex): MenuExportBaseState =
    if vanillaEntries.entries.isEmpty then base
    else
      val explicitRelationshipTargets =
        MenuRelationshipSemantics.explicitRelationshipTargets(base)
      val state = mutable.LinkedHashMap.empty[MenuExportTargetKey, MutableBaseTargetState]
      base.targets.foreach { case (key, target) =>
        state += key -> MutableBaseTargetState(
          parents = mutable.LinkedHashSet.from(target.parents),
          sourcePatchFiles = mutable.LinkedHashSet.from(target.sourcePatchFiles),
          baseItemOrder = target.baseItemOrder
        )
      }
      vanillaEntries.entries.filterNot(entry => explicitRelationshipTargets.contains(MenuRelationshipSemantics.targetKey(entry))).foreach { entry =>
        val sourcePropertyId = MenuExportSourceProperty.defaultFor(entry.itemKind)
        val key =
          MenuExportTargetKey.forEntry(
            MenuEntryRef(
              itemKind = entry.itemKind,
              target = PatchTargetReference(entry.targetTgi.gid, entry.targetTgi.iid),
              buttonClass = None
            ),
            sourcePropertyId
          )
        val target = state.getOrElseUpdate(key, MutableBaseTargetState.empty(base.itemOrders.get(key.target.exemplarTgi)))
        target.parents += entry.parentId
      }
      fromMutableState(state, base.itemOrders)

  private def fromMutableState(
      state: mutable.LinkedHashMap[MenuExportTargetKey, MutableBaseTargetState],
      itemOrders: Map[TgiKey, Int]
  ): MenuExportBaseState =
    MenuExportBaseState(
      targets = state.toVector.map { case (key, target) =>
        key ->
          MenuExportBaseTargetState(
            parents = target.parents.toVector,
            sourcePatchFiles = target.sourcePatchFiles.toVector.distinct,
            baseItemOrder = target.baseItemOrder
          )
      },
      itemOrders = itemOrders
    )

  private final case class MutableBaseTargetState(
      parents: mutable.LinkedHashSet[String],
      sourcePatchFiles: mutable.LinkedHashSet[Path],
      baseItemOrder: Option[Int]
  )

  private object MutableBaseTargetState:
    def empty(baseItemOrder: Option[Int]): MutableBaseTargetState =
      MutableBaseTargetState(mutable.LinkedHashSet.empty, mutable.LinkedHashSet.empty, baseItemOrder)
