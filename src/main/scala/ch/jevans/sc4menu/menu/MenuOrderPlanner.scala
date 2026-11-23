package ch.jevans.sc4menu.menu

final case class MenuOrderPlan(
    entries: Vector[MenuEntryRef],
    changedEntries: Set[MenuEntryRef],
    orderValues: Vector[Int]
)

object MenuOrderPlanner:
  final case class Row(entry: MenuEntryRef, itemKind: PatchedItemKind, itemOrder: Option[Int])

  def plan(desiredRows: Vector[Row], persistentRows: Vector[Row]): MenuOrderPlan =
    val desired = distinctRows(desiredRows)
    val persistentEntries = distinctRows(persistentRows).map(_.entry)
    val desiredEntries = desired.map(_.entry)

    firstChangedIndex(desiredEntries, persistentEntries) match
      case None =>
        MenuOrderPlan(
          entries = desiredEntries,
          changedEntries = Set.empty,
          orderValues = desired.map(effectiveItemOrder)
        )
      case Some(startIndex) =>
        val orderValues = plannedOrderValues(desired, startIndex)
        val changedEntries =
          desired.zip(orderValues).zipWithIndex.collect {
            case ((row, targetOrder), index)
                if index >= startIndex && effectiveItemOrder(row) != targetOrder =>
              row.entry
          }.toSet
        MenuOrderPlan(desiredEntries, changedEntries, orderValues)

  private def distinctRows(rows: Vector[Row]): Vector[Row] =
    val byEntry = scala.collection.mutable.LinkedHashMap.empty[MenuEntryRef, Row]
    rows.foreach(row => byEntry.getOrElseUpdate(row.entry, row))
    byEntry.valuesIterator.toVector

  private def firstChangedIndex(desiredEntries: Vector[MenuEntryRef], persistentEntries: Vector[MenuEntryRef]): Option[Int] =
    val max = math.max(desiredEntries.size, persistentEntries.size)
    (0 until max).find(index => desiredEntries.lift(index) != persistentEntries.lift(index))

  private def plannedOrderValues(rows: Vector[Row], startIndex: Int): Vector[Int] =
    val prefix = rows.take(startIndex).map(effectiveItemOrder)
    val startOrder =
      if startIndex > 0 then safeItemOrderValue(prefix.last, 1)
      else rows.map(effectiveItemOrder).minOption.getOrElse(MenuDisplayOrdering.DefaultCatalogItemOrder)
    val suffix =
      rows.drop(startIndex).indices.map(index => safeItemOrderValue(startOrder, index)).toVector
    prefix ++ suffix

  private def effectiveItemOrder(row: Row): Int =
    row.itemOrder.getOrElse(MenuDisplayOrdering.itemOrderDisplayDefault(row.itemKind).toInt)

  private def safeItemOrderValue(base: Int, offset: Int): Int =
    val value = base.toLong + offset.toLong
    if value > Int.MaxValue then Int.MaxValue
    else if value < Int.MinValue then Int.MinValue
    else value.toInt
