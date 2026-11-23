package ch.jevans.sc4menu.menu

final case class MenuButtonOrderPlan(
    buttons: Vector[MenuButtonRef],
    changedButtons: Set[MenuButtonRef],
    orderValues: Vector[Int]
)

object MenuButtonOrderPlanner:
  final case class Row(button: MenuButtonRef, itemOrder: Option[Int])

  def plan(desiredRows: Vector[Row], persistentRows: Vector[Row]): MenuButtonOrderPlan =
    val desired = distinctRows(desiredRows)
    val persistentButtons = distinctRows(persistentRows).map(_.button)
    val desiredButtons = desired.map(_.button)

    firstChangedIndex(desiredButtons, persistentButtons) match
      case None =>
        MenuButtonOrderPlan(
          buttons = desiredButtons,
          changedButtons = Set.empty,
          orderValues = desired.map(effectiveItemOrder)
        )
      case Some(startIndex) =>
        val orderValues = plannedOrderValues(desired, startIndex)
        val changedButtons =
          desired.zip(orderValues).zipWithIndex.collect {
            case ((row, targetOrder), index)
                if index >= startIndex && effectiveItemOrder(row) != targetOrder =>
              row.button
          }.toSet
        MenuButtonOrderPlan(desiredButtons, changedButtons, orderValues)

  private def distinctRows(rows: Vector[Row]): Vector[Row] =
    val byButton = scala.collection.mutable.LinkedHashMap.empty[MenuButtonRef, Row]
    rows.foreach(row => byButton.getOrElseUpdate(row.button, row))
    byButton.valuesIterator.toVector

  private def firstChangedIndex(desiredButtons: Vector[MenuButtonRef], persistentButtons: Vector[MenuButtonRef]): Option[Int] =
    val max = math.max(desiredButtons.size, persistentButtons.size)
    (0 until max).find(index => desiredButtons.lift(index) != persistentButtons.lift(index))

  private def plannedOrderValues(rows: Vector[Row], startIndex: Int): Vector[Int] =
    val prefix = rows.take(startIndex).map(effectiveItemOrder)
    val startOrder =
      if startIndex > 0 then safeItemOrderValue(prefix.last, 1)
      else rows.map(effectiveItemOrder).minOption.getOrElse(MenuDisplayOrdering.DefaultCatalogItemOrder)
    val suffix =
      rows.drop(startIndex).indices.map(index => safeItemOrderValue(startOrder, index)).toVector
    prefix ++ suffix

  private def effectiveItemOrder(row: Row): Int =
    row.itemOrder.getOrElse(MenuDisplayOrdering.DefaultCatalogItemOrder)

  private def safeItemOrderValue(base: Int, offset: Int): Int =
    val value = base.toLong + offset.toLong
    if value > Int.MaxValue then Int.MaxValue
    else if value < Int.MinValue then Int.MinValue
    else value.toInt
