package ch.jevans.sc4menu.ui

object EntryRowIconPreparation:
  private[ui] val MaxPreparedSelectedMenuRows = 128

  def shouldPrepare(scope: Option[String], displayedRowCount: Int): Boolean =
    scope.nonEmpty && displayedRowCount > 0

  def prepareVisibleRows(
      result: EntryTableRowsBuilder.Result,
      scope: Option[String],
      isCancelled: () => Boolean = () => false
  ): Int =
    if !shouldPrepare(scope, result.displayedRows.size) then 0
    else prepareRows(result.displayedRows, isCancelled)

  def prepareRows(
      rows: Iterable[EntryTableRow],
      isCancelled: () => Boolean = () => false
  ): Int =
    var prepared = 0
    val iterator = rows.iterator.take(MaxPreparedSelectedMenuRows)
    while iterator.hasNext && !isCancelled() do
      if iterator.next().prepareDisplayIcon() then prepared += 1
    prepared
