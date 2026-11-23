package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{
  DisplayResourceBinding,
  DisplayResourceEdit,
  DisplayResourceEditPlan,
  DisplayResourceConflict,
  DisplayResourceKeyPolicy,
  DisplayResourceOwnerKind,
  DisplayResourcePlan,
  DisplayResourceTarget,
  DisplayTextField
}

import java.time.Instant
import scala.collection.mutable

final case class ManagedDisplayResourceEdit(
    changeId: String,
    target: DisplayResourceTarget,
    binding: DisplayResourceBinding,
    edits: Vector[DisplayResourceEdit],
    updatedAt: Option[Instant] = None
):
  def fieldLabels: Vector[String] =
    edits.flatMap {
      case DisplayResourceEdit.Text(field, _) => Vector(field.label)
      case DisplayResourceEdit.IconPng(_)     => Vector("icon")
    }.distinct

final case class ManagedPlannedDisplayResourceEdit(
    edit: ManagedDisplayResourceEdit,
    plan: DisplayResourcePlan
):
  def outputKeys: Set[ManagedResourceOutputKey] =
    ManagedResourceOutputKey.fromPlan(plan)

object ManagedDisplayResourceEdits:
  def fromProject(project: ManagedMenuProject, exportSetId: Option[String] = None): Vector[ManagedDisplayResourceEdit] =
    project.enabledChanges(exportSetId).collect {
      case ManagedMenuChange(id, ManagedMenuOperation.EditDisplayResources(target, binding, edits), _, metadata) =>
        ManagedDisplayResourceEdit(id, target, binding, edits, Some(metadata.updatedAt))
    }

  def toPlan(
      changes: Vector[ManagedDisplayResourceEdit],
      reservedTgis: Set[TgiKey] = Set.empty,
      isReservedTgi: TgiKey => Boolean = _ => false
  ): DisplayResourcePlan =
    toPlanFromPlanned(toPlannedEdits(changes, reservedTgis, isReservedTgi))

  def toPlanFromPlanned(plannedEdits: Vector[ManagedPlannedDisplayResourceEdit]): DisplayResourcePlan =
    combinePlans(plannedEdits)

  def toPlannedEdits(
      changes: Vector[ManagedDisplayResourceEdit],
      reservedTgis: Set[TgiKey] = Set.empty,
      isReservedTgi: TgiKey => Boolean = _ => false
  ): Vector[ManagedPlannedDisplayResourceEdit] =
    if changes.isEmpty then Vector.empty
    else
      val usedTgis = mutable.Set.from(reservedTgis)

      mergedChanges(changes).map { change =>
        val plan =
          DisplayResourceEditPlan.build(
            change.binding,
            change.edits,
            usedTgis.toSet,
            keyPolicy = keyPolicyFor(change.target),
            isReservedTgi = key => usedTgis.contains(key) || isReservedTgi(key)
          )
        plan.patches.foreach { patch =>
          usedTgis += patch.entryTgi
        }
        plan.ltexts.foreach { resource =>
          usedTgis += resource.entryTgi
        }
        plan.pngs.foreach { resource =>
          usedTgis += resource.entryTgi
        }
        ManagedPlannedDisplayResourceEdit(change, plan)
      }

  private def combinePlans(plannedEdits: Vector[ManagedPlannedDisplayResourceEdit]): DisplayResourcePlan =
    if plannedEdits.isEmpty then DisplayResourcePlan.Empty
    else
      val patches = mutable.LinkedHashMap.empty[TgiKey, ch.jevans.sc4menu.dbpf.DbpfCohortPatch]
      val ltexts = mutable.LinkedHashMap.empty[TgiKey, (ch.jevans.sc4menu.dbpf.DbpfLTextResource, String)]
      val pngs = mutable.LinkedHashMap.empty[TgiKey, (ch.jevans.sc4menu.dbpf.DbpfPngResource, String)]
      val conflictOwners = mutable.LinkedHashMap.empty[(TgiKey, ch.jevans.sc4menu.model.ResourceKind), mutable.LinkedHashSet[String]]

      plannedEdits.foreach { planned =>
        val plan = planned.plan
        val owner = planned.edit.target.displayLabel
        plan.patches.foreach(patch => patches += patch.entryTgi -> patch)
        plan.ltexts.foreach { resource =>
          ltexts.get(resource.entryTgi) match
            case Some((existing, existingOwner)) if existing.text != resource.text =>
              conflictOwners
                .getOrElseUpdate(
                  resource.entryTgi -> ch.jevans.sc4menu.model.ResourceKind.LText,
                  mutable.LinkedHashSet.empty
                )
                .addAll(Vector(existingOwner, owner))
            case None =>
              ltexts += resource.entryTgi -> (resource -> owner)
            case _ => ()
        }
        plan.pngs.foreach { resource =>
          pngs.get(resource.entryTgi) match
            case Some((existing, existingOwner)) if !java.util.Arrays.equals(existing.bytes, resource.bytes) =>
              conflictOwners
                .getOrElseUpdate(
                  resource.entryTgi -> ch.jevans.sc4menu.model.ResourceKind.PngImage,
                  mutable.LinkedHashSet.empty
                )
                .addAll(Vector(existingOwner, owner))
            case None =>
              pngs += resource.entryTgi -> (resource -> owner)
            case _ => ()
        }
      }

      val conflicts = conflictOwners.iterator.map { case ((tgi, kind), owners) =>
        DisplayResourceConflict(tgi, kind, owners.toVector)
      }.toVector
      DisplayResourcePlan(
        patches.values.toVector,
        ltexts.valuesIterator.map(_._1).toVector,
        pngs.valuesIterator.map(_._1).toVector,
        conflicts
      )

  private def keyPolicyFor(target: DisplayResourceTarget): DisplayResourceKeyPolicy =
    target.ownerKind match
      case DisplayResourceOwnerKind.MenuButton => DisplayResourceKeyPolicy.GenerateAndPatchReferences
      case _                                   => DisplayResourceKeyPolicy.ReuseExistingReferences

  private def mergedChanges(changes: Vector[ManagedDisplayResourceEdit]): Vector[ManagedDisplayResourceEdit] =
    val byTarget = mutable.LinkedHashMap.empty[MergeKey, MergedDisplayResourceEdit]
    changes.foreach { change =>
      val key = MergeKey(change.target, change.binding)
      val merged = byTarget.getOrElseUpdate(key, MergedDisplayResourceEdit(change.changeId, change.target, change.binding))
      change.edits.foreach {
        case DisplayResourceEdit.Text(field, value) =>
          merged.texts += field -> value
        case DisplayResourceEdit.IconPng(bytes) =>
          merged.iconBytes = Some(bytes)
      }
    }
    byTarget.valuesIterator.map(_.result()).toVector

  private final class MergedDisplayResourceEdit(
      firstChangeId: String,
      target: DisplayResourceTarget,
      binding: DisplayResourceBinding
  ):
    val texts: mutable.LinkedHashMap[DisplayTextField, String] = mutable.LinkedHashMap.empty
    var iconBytes: Option[Vector[Byte]] = None

    def result(): ManagedDisplayResourceEdit =
      val textEdits =
        DisplayTextField.values.toVector.flatMap(field => texts.get(field).map(value => DisplayResourceEdit.Text(field, value)))
      val iconEdit = iconBytes.map(DisplayResourceEdit.IconPng.apply).toVector
      ManagedDisplayResourceEdit(firstChangeId, target, binding, textEdits ++ iconEdit)

  private final case class MergeKey(target: DisplayResourceTarget, binding: DisplayResourceBinding):
    override def equals(other: Any): Boolean =
      other match
        case MergeKey(otherTarget, otherBinding) =>
          target.sameIdentity(otherTarget) && binding == otherBinding
        case _ =>
          false

    override def hashCode(): Int =
      31 * (31 * target.ownerKind.hashCode() + target.targetTgi.hashCode()) + binding.hashCode()
