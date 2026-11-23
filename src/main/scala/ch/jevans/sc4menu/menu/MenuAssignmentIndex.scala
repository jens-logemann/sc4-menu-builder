package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.PluginLoadOrder

import java.nio.file.Path

final case class MenuEntrySourceOrder(
    packageOrdinal: Int,
    cohortOrdinal: Int,
    targetOrdinal: Int,
    assignmentOrdinal: Int
):
  def sortKey: (Int, Int, Int, Int) =
    (packageOrdinal, cohortOrdinal, targetOrdinal, assignmentOrdinal)

object MenuEntrySourceOrder:
  val Unspecified: MenuEntrySourceOrder =
    MenuEntrySourceOrder(Int.MaxValue, Int.MaxValue, Int.MaxValue, Int.MaxValue)

final case class MenuEntryAssignment(
    parentId: String,
    itemKind: PatchedItemKind,
    buttonClass: Option[Int],
    target: PatchTargetReference,
    patchTgi: TgiKey,
    patchFile: Path,
    sourcePropertyId: Int,
    sourceOrder: MenuEntrySourceOrder = MenuEntrySourceOrder.Unspecified
):
  def targetTgi: TgiKey = target.exemplarTgi

final case class InvalidMenuEntryAssignment(
    parentId: String,
    itemKind: PatchedItemKind,
    rawGroupId: String,
    rawInstanceId: String,
    patchTgi: TgiKey,
    patchFile: Path
)

final case class MenuEntryOrderPatch(
    target: PatchTargetReference,
    order: Int,
    patchTgi: TgiKey,
    patchFile: Path,
    sourceOrder: MenuEntrySourceOrder = MenuEntrySourceOrder.Unspecified
):
  def targetTgi: TgiKey = target.exemplarTgi

final case class MenuAssignmentIndex(
    assignments: Vector[MenuEntryAssignment],
    invalidAssignments: Vector[InvalidMenuEntryAssignment],
    overriddenAssignments: Vector[MenuEntryAssignment] = Vector.empty,
    orderPatches: Vector[MenuEntryOrderPatch] = Vector.empty,
    overriddenOrderPatches: Vector[MenuEntryOrderPatch] = Vector.empty
):
  def size: Int = assignments.size

  def assignmentsForParent(parentId: String): Vector[MenuEntryAssignment] =
    assignmentsByParentId.getOrElse(parentId, Vector.empty)

  def assignmentsForParentInIndexOrder(parentId: String): Vector[MenuEntryAssignment] =
    assignmentsByParentIdInIndexOrder.getOrElse(parentId, Vector.empty)

  def assignmentCount(parentId: String): Int =
    assignmentsForParent(parentId).size

  def distinctParentIds: Set[String] =
    assignmentsByParentId.keySet

  lazy val assignmentsByParentId: Map[String, Vector[MenuEntryAssignment]] =
    assignments
      .groupBy(_.parentId)
      .view
      .mapValues(_.sortBy(assignment =>
        (assignment.sourceOrder.sortKey, assignment.itemKind.toString, assignment.targetTgi.display, PluginLoadOrder.sortKey(assignment.patchFile))
      ))
      .toMap

  private lazy val assignmentsByParentIdInIndexOrder: Map[String, Vector[MenuEntryAssignment]] =
    assignments.groupBy(_.parentId)

  lazy val itemOrderByTargetTgi: Map[TgiKey, Int] =
    orderPatches.map(patch => patch.targetTgi -> patch.order).toMap

  def itemOrderFor(targetTgi: TgiKey): Option[Int] =
    itemOrderByTargetTgi.get(targetTgi)

object MenuAssignmentIndex:
  val Empty: MenuAssignmentIndex = MenuAssignmentIndex(Vector.empty, Vector.empty)

  def fromFacts(facts: Vector[SubmenuPackageFacts]): MenuAssignmentIndex =
    val candidates = Vector.newBuilder[OrderedMenuEntryAssignment]
    val orderCandidates = Vector.newBuilder[OrderedMenuEntryOrderPatch]
    val invalid = Vector.newBuilder[InvalidMenuEntryAssignment]
    val orderedFacts = facts.sortBy(fact => PluginLoadOrder.sortKey(fact.packageIndex.file.relativePath))
    val submenuButtonTgis = facts.flatMap(_.submenuButtons.map(_.entryTgi)).toSet

    orderedFacts.zipWithIndex.foreach { case (fact, factOrdinal) =>
      val patchFile = fact.packageIndex.file.relativePath
      fact.patchCohorts.zipWithIndex.foreach { case (cohort, cohortOrdinal) =>
        cohort.itemOrder.foreach { order =>
          cohort.targetPairs.zipWithIndex.foreach { case ((rawGroupId, rawInstanceId), targetOrdinal) =>
            PatchTargetReference.parse(rawGroupId, rawInstanceId).foreach { target =>
              if !isSubmenuButtonOrderPatch(cohort, target, submenuButtonTgis) then
                orderCandidates += OrderedMenuEntryOrderPatch(
                  orderPatch = MenuEntryOrderPatch(
                    target = target,
                    order = order,
                    patchTgi = cohort.entryTgi,
                    patchFile = patchFile,
                    sourceOrder = MenuEntrySourceOrder(factOrdinal, cohortOrdinal, targetOrdinal, 0)
                  ),
                  position = PatchPropertyPosition(factOrdinal, cohortOrdinal)
                )
            }
          }
        }

        cohort.assignments.zipWithIndex.foreach { case (patchAssignment, assignmentOrdinal) =>
          if !patchAssignment.patchesSubmenuButton then
            cohort.targetPairs.zipWithIndex.foreach { case ((rawGroupId, rawInstanceId), targetOrdinal) =>
              PatchTargetReference.parse(rawGroupId, rawInstanceId) match
                case Some(target) =>
                  candidates += OrderedMenuEntryAssignment(
                    assignment = MenuEntryAssignment(
                      parentId = patchAssignment.parentId,
                      itemKind = patchAssignment.itemKind,
                      buttonClass = patchAssignment.buttonClass,
                      target = target,
                      patchTgi = cohort.entryTgi,
                      patchFile = patchFile,
                      sourcePropertyId = patchAssignment.sourcePropertyId,
                      sourceOrder = MenuEntrySourceOrder(factOrdinal, cohortOrdinal, targetOrdinal, assignmentOrdinal)
                    ),
                    position = PatchPropertyPosition(factOrdinal, cohortOrdinal)
                  )
                case None =>
                  invalid += InvalidMenuEntryAssignment(
                    parentId = patchAssignment.parentId,
                    itemKind = patchAssignment.itemKind,
                    rawGroupId = rawGroupId,
                    rawInstanceId = rawInstanceId,
                    patchTgi = cohort.entryTgi,
                    patchFile = patchFile
                  )
            }
        }
      }
    }

    val (effective, overridden) = effectiveAssignments(candidates.result())
    val (effectiveOrders, overriddenOrders) = effectiveOrderPatches(orderCandidates.result())
    MenuAssignmentIndex(effective, invalid.result(), overridden, effectiveOrders, overriddenOrders)

  private def effectiveAssignments(
      candidates: Vector[OrderedMenuEntryAssignment]
  ): (Vector[MenuEntryAssignment], Vector[MenuEntryAssignment]) =
    val latestPositionByKey =
      candidates
        .groupBy(candidate => PatchPropertyKey(candidate.assignment.targetTgi, candidate.assignment.sourcePropertyId))
        .view
        .mapValues(_.map(_.position).maxBy(position => (position.factOrdinal, position.cohortOrdinal)))
        .toMap

    val (effective, overridden) =
      candidates.partition(candidate =>
        latestPositionByKey
          .get(PatchPropertyKey(candidate.assignment.targetTgi, candidate.assignment.sourcePropertyId))
          .contains(candidate.position)
      )

    effective.map(_.assignment) -> overridden.map(_.assignment)

  private def isSubmenuButtonOrderPatch(
      cohort: PatchCohortDefinition,
      target: PatchTargetReference,
      submenuButtonTgis: Set[TgiKey]
  ): Boolean =
    cohort.assignments.exists(_.patchesSubmenuButton) ||
      submenuButtonTgis.contains(target.exemplarTgi)

  private final case class OrderedMenuEntryAssignment(
      assignment: MenuEntryAssignment,
      position: PatchPropertyPosition
  )

  private def effectiveOrderPatches(
      candidates: Vector[OrderedMenuEntryOrderPatch]
  ): (Vector[MenuEntryOrderPatch], Vector[MenuEntryOrderPatch]) =
    val latestPositionByKey =
      candidates
        .groupBy(candidate => PatchPropertyKey(candidate.orderPatch.targetTgi, Sc4SubmenuProperties.ItemOrder))
        .view
        .mapValues(_.map(_.position).maxBy(position => (position.factOrdinal, position.cohortOrdinal)))
        .toMap

    val (effective, overridden) =
      candidates.partition(candidate =>
        latestPositionByKey
          .get(PatchPropertyKey(candidate.orderPatch.targetTgi, Sc4SubmenuProperties.ItemOrder))
          .contains(candidate.position)
      )

    effective.map(_.orderPatch) -> overridden.map(_.orderPatch)

  private final case class OrderedMenuEntryOrderPatch(
      orderPatch: MenuEntryOrderPatch,
      position: PatchPropertyPosition
  )

  private final case class PatchPropertyPosition(factOrdinal: Int, cohortOrdinal: Int)

  private final case class PatchPropertyKey(targetTgi: TgiKey, sourcePropertyId: Int)
