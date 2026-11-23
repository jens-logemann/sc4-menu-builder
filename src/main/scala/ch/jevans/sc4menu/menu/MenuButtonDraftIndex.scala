package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.Hex

final case class MenuButtonDraftIndex(
    baseButtons: Map[MenuButtonRef, LocatedSubmenuButton],
    parentByButton: Map[MenuButtonRef, Option[String]],
    orderByButton: Map[MenuButtonRef, Option[Int]],
    changedOrderButtons: Set[MenuButtonRef],
    movedButtons: Set[MenuButtonRef],
    childrenByParentId: Map[String, Vector[LocatedSubmenuButton]]
):
  def childrenOf(parentId: String): Vector[LocatedSubmenuButton] =
    childrenByParentId.getOrElse(parentId, Vector.empty)

  def refFor(button: LocatedSubmenuButton): MenuButtonRef =
    MenuButtonRef.from(button)

  def parentOf(button: MenuButtonRef): Option[String] =
    parentByButton.getOrElse(button, None)

  def itemOrderOf(button: MenuButtonRef): Option[Int] =
    orderByButton.getOrElse(button, None)

  def hasMove(button: MenuButtonRef): Boolean =
    movedButtons.contains(button)

  def hasOrderChange(button: MenuButtonRef): Boolean =
    changedOrderButtons.contains(button)

  def canMove(button: LocatedSubmenuButton, targetParentId: String): Either[String, Unit] =
    val ref = refFor(button)
    button.id match
      case None =>
        Left("Only submenu buttons with a resolved button ID can be moved")
      case Some(buttonId) if buttonId == targetParentId =>
        Left("A menu button cannot be moved below itself")
      case Some(buttonId) if descendantsOf(buttonId).contains(targetParentId) =>
        Left("A menu button cannot be moved below one of its child menus")
      case Some(_) if !baseButtons.contains(ref) =>
        Left("The selected tree node is not an editable submenu button")
      case Some(_) =>
        Right(())

  private def descendantsOf(parentId: String): Set[String] =
    def loop(open: Vector[String], seen: Set[String]): Set[String] =
      if open.isEmpty then seen
      else
        val current = open.head
        val rest = open.tail
        val childIds = childrenOf(current).flatMap(_.id).filterNot(seen)
        loop(rest ++ childIds, seen ++ childIds)
    loop(Vector(parentId), Set.empty)

object MenuButtonDraftIndex:
  val Empty: MenuButtonDraftIndex =
    MenuButtonDraftIndex(Map.empty, Map.empty, Map.empty, Set.empty, Set.empty, Map.empty)

  def fromDraft(
      topology: MenuTopology,
      draft: MenuEditDraft,
      extraButtons: Vector[LocatedSubmenuButton] = Vector.empty
  ): MenuButtonDraftIndex =
    val baseButtonsBuilder = scala.collection.mutable.LinkedHashMap.empty[MenuButtonRef, LocatedSubmenuButton]
    topology.buttons.foreach { button =>
      baseButtonsBuilder.update(MenuButtonRef.from(button), button)
    }
    extraButtons.foreach { button =>
      val ref = MenuButtonRef.from(button)
      if !baseButtonsBuilder.contains(ref) then baseButtonsBuilder.update(ref, button)
    }
    val baseButtons = baseButtonsBuilder.toMap
    val parentByButton =
      scala.collection.mutable.LinkedHashMap.from(
        baseButtons.map { case (ref, button) => ref -> button.parentId }
      )
    val orderByButton =
      scala.collection.mutable.LinkedHashMap.from(
        baseButtons.map { case (ref, button) => ref -> button.definition.itemOrderValue }
      )
    val movedButtons = scala.collection.mutable.LinkedHashSet.empty[MenuButtonRef]
    val changedOrderButtons = scala.collection.mutable.LinkedHashSet.empty[MenuButtonRef]

    def clearParentOrder(parentId: String): Unit =
      baseButtons.keysIterator
        .filter(ref => parentByButton.getOrElse(ref, None).contains(parentId))
        .foreach { ref =>
          orderByButton.update(ref, baseButtons(ref).definition.itemOrderValue)
          changedOrderButtons -= ref
        }

    draft.operations.foreach {
      case MenuEditOperation.MoveButton(fromParentId, toParentId, button) if baseButtons.contains(button) =>
        clearParentOrder(fromParentId)
        clearParentOrder(toParentId)
        parentByButton.update(button, Some(toParentId))
        movedButtons += button

      case MenuEditOperation.ReorderButtons(parentId, buttons, changedButtons, orderValues) =>
        clearParentOrder(parentId)
        buttons.zip(orderValues).foreach { case (button, orderValue) =>
          if baseButtons.contains(button) then orderByButton.update(button, Some(orderValue))
        }
        changedButtons.foreach { button =>
          if baseButtons.contains(button) then changedOrderButtons += button
        }

      case _ =>
        ()
    }

    val effectiveChildren =
      baseButtons.valuesIterator
        .flatMap { button =>
          val ref = MenuButtonRef.from(button)
          parentByButton.getOrElse(ref, button.parentId).map { parentId =>
            parentId -> effectiveButton(button, parentId, orderByButton.getOrElse(ref, button.definition.itemOrderValue))
          }
        }
        .toVector
        .groupBy(_._1)
        .view
        .mapValues(_.map(_._2).sortBy(MenuDisplayOrdering.buttonSortKey))
        .toMap

    MenuButtonDraftIndex(
      baseButtons = baseButtons,
      parentByButton = parentByButton.toMap,
      orderByButton = orderByButton.toMap,
      changedOrderButtons = changedOrderButtons.toSet,
      movedButtons = movedButtons.toSet,
      childrenByParentId = effectiveChildren
    )

  private def effectiveButton(
      button: LocatedSubmenuButton,
      parentId: String,
      order: Option[Int]
  ): LocatedSubmenuButton =
    button.copy(
      definition = button.definition.copy(
        parentId = Some(parentId),
        order = order.map(Hex.u32)
      )
    )
