package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfCohortPatch, DbpfWritableProperty}
import ch.jevans.sc4menu.model.{GeneratedPatchIds, Hex, ItemButtonClass, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.util.StableInstanceIds

import scala.collection.mutable

object MenuButtonExportWriter:
  def validate(plan: MenuButtonExportPlan, options: MenuExportWriteOptions): Vector[MenuExportWriteIssue] =
    exportTargets(plan, options).flatMap { target =>
      val invalidParent =
        target.desiredParentId.toVector.flatMap(parentId =>
          Hex.parseU32(parentId).left.toOption.map(reason =>
            MenuExportWriteIssue.InvalidButtonParentId(target.targetTgi, parentId, reason)
          )
        )
      val missingParent =
        Option.when(target.relationshipTouched && target.desiredParentId.isEmpty)(
          MenuExportWriteIssue.MissingButtonParent(target.targetTgi)
        )
      invalidParent ++ missingParent.toVector
    }

  def buildPatches(plan: MenuButtonExportPlan, options: MenuExportWriteOptions): Vector[DbpfCohortPatch] =
    toPatches(exportTargets(plan, options), options)

  def exportTargets(plan: MenuButtonExportPlan, options: MenuExportWriteOptions): Vector[MenuButtonExportTargetPlan] =
    plan.targetsFor(options.scope)

  private def toPatches(targets: Vector[MenuButtonExportTargetPlan], options: MenuExportWriteOptions): Vector[DbpfCohortPatch] =
    val usedInstances = mutable.Set.from(
      options.reservedTgis.collect {
        case TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, iid) => iid
      }
    )
    patchBatches(targets).map { batch =>
      DbpfCohortPatch(
        entryTgi = TgiKey(
          TgiKey.CohortType,
          GeneratedPatchIds.ExemplarPatchGroupId,
          StableInstanceIds.unique(patchSeed(batch), usedInstances)
        ),
        targetPairs = batch.targetPairs,
        properties = batch.properties
      )
    }

  private def patchBatches(targets: Vector[MenuButtonExportTargetPlan]): Vector[PatchBatch] =
    val batches = mutable.LinkedHashMap.empty[Vector[DbpfWritableProperty], PatchBatchBuilder]
    targets.foreach { target =>
      val properties = patchProperties(target)
      if properties.nonEmpty then
        val batch = batches.getOrElseUpdate(properties, PatchBatchBuilder(properties))
        batch.targetPairs.add(target.targetTgi.gid -> target.targetTgi.iid)
        batch.targetTgis.addOne(target.targetTgi)
    }
    batches.valuesIterator.map(_.result()).toVector

  private def patchProperties(target: MenuButtonExportTargetPlan): Vector[DbpfWritableProperty] =
    val relationship =
      if target.relationshipTouched then
        target.desiredParentId.flatMap(Hex.parseU32(_).toOption).toVector.flatMap { parentId =>
          Vector(
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemSubmenuParentId, parentId),
            DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, ItemButtonClass.SubmenuButton.id)
          )
        }
      else Vector.empty
    val order =
      if target.orderTouched then
        target.desiredItemOrder.toVector.map(order => DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, order))
      else Vector.empty
    relationship ++ order

  private def patchSeed(batch: PatchBatch): String =
    val targets = batch.targetTgis.map(_.display).sorted.mkString(",")
    val properties = batch.properties.map(propertySeed).mkString("|")
    s"sc4-menu-builder-button|$properties|$targets"

  private def propertySeed(property: DbpfWritableProperty): String =
    property match
      case DbpfWritableProperty.U32Single(id, value) =>
        s"${Hex.u32(id)}=${Hex.u32(value)}"
      case DbpfWritableProperty.U32Multi(id, values) =>
        s"${Hex.u32(id)}=${values.map(Hex.u32).mkString(",")}"
      case DbpfWritableProperty.StringSingle(id, value) =>
        s"${Hex.u32(id)}=$value"

  private final case class PatchBatch(
      properties: Vector[DbpfWritableProperty],
      targetPairs: Vector[(Int, Int)],
      targetTgis: Vector[TgiKey]
  )

  private final class PatchBatchBuilder(val properties: Vector[DbpfWritableProperty]):
    val targetPairs: mutable.LinkedHashSet[(Int, Int)] = mutable.LinkedHashSet.empty
    val targetTgis: mutable.ArrayBuffer[TgiKey] = mutable.ArrayBuffer.empty

    def result(): PatchBatch =
      PatchBatch(properties, targetPairs.toVector, targetTgis.toVector)
