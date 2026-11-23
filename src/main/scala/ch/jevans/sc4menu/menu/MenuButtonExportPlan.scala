package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.Path
import scala.collection.mutable

final case class MenuButtonExportTargetPlan(
    button: MenuButtonRef,
    targetTgi: TgiKey,
    buttonId: Option[String],
    sourceFile: Path,
    baseParentId: Option[String],
    desiredParentId: Option[String],
    baseItemOrder: Option[Int],
    desiredItemOrder: Option[Int],
    relationshipTouched: Boolean,
    orderTouched: Boolean
):
  def hasParentChange: Boolean =
    relationshipTouched && baseParentId != desiredParentId

  def hasOrderChange: Boolean =
    orderTouched && baseItemOrder != desiredItemOrder

  def isChanged: Boolean =
    hasParentChange || hasOrderChange

  def hasManagedOutputIntent: Boolean =
    relationshipTouched || orderTouched

final case class MenuButtonExportPlan(targets: Vector[MenuButtonExportTargetPlan]):
  def targetsFor(scope: MenuExportWriteScope): Vector[MenuButtonExportTargetPlan] =
    scope match
      case MenuExportWriteScope.PendingChanges => targets.filter(_.isChanged)
      case MenuExportWriteScope.ManagedOutput  => targets.filter(_.hasManagedOutputIntent)

  def changedTargets: Vector[MenuButtonExportTargetPlan] =
    targets.filter(_.isChanged)

  def satisfiedTargets: Vector[MenuButtonExportTargetPlan] =
    targets.filter(target => target.hasManagedOutputIntent && !target.isChanged)

  def isEmpty: Boolean =
    targets.isEmpty

object MenuButtonExportPlan:
  val Empty: MenuButtonExportPlan =
    MenuButtonExportPlan(Vector.empty)

  def fromDraft(
      topology: MenuTopology,
      draft: MenuEditDraft,
      extraButtons: Vector[LocatedSubmenuButton] = Vector.empty
  ): MenuButtonExportPlan =
    val effective = MenuButtonDraftIndex.fromDraft(topology, draft, extraButtons)
    val relationshipTouched = mutable.LinkedHashSet.empty[MenuButtonRef]
    val orderTouched = mutable.LinkedHashSet.empty[MenuButtonRef]

    draft.operations.foreach {
      case MenuEditOperation.MoveButton(_, _, button) =>
        relationshipTouched += button
      case MenuEditOperation.ReorderButtons(_, _, changedButtons, _) =>
        orderTouched ++= changedButtons
      case _ =>
        ()
    }

    val touched = relationshipTouched ++ orderTouched
    val targets =
      touched.toVector
        .flatMap { buttonRef =>
          effective.baseButtons.get(buttonRef).map { button =>
            MenuButtonExportTargetPlan(
              button = buttonRef,
              targetTgi = button.definition.entryTgi,
              buttonId = button.id,
              sourceFile = button.relativePath,
              baseParentId = button.parentId,
              desiredParentId = effective.parentOf(buttonRef),
              baseItemOrder = button.definition.itemOrderValue,
              desiredItemOrder = effective.itemOrderOf(buttonRef),
              relationshipTouched = relationshipTouched.contains(buttonRef),
              orderTouched = orderTouched.contains(buttonRef)
            )
          }
        }
        .sortBy(target => (target.sourceFile.toString.toLowerCase(java.util.Locale.ROOT), target.targetTgi.display))
    MenuButtonExportPlan(targets)
