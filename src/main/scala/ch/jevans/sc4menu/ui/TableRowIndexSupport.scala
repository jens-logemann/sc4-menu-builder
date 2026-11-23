package ch.jevans.sc4menu.ui

import javax.swing.JTable

private[ui] object TableRowIndexSupport:
  def viewToModel(table: JTable, viewRow: Int): Option[Int] =
    if viewRow < 0 || viewRow >= table.getRowCount then None
    else
      safeIndex {
        val modelRow = table.convertRowIndexToModel(viewRow)
        Option.when(modelRow >= 0 && modelRow < table.getModel.getRowCount)(modelRow)
      }.flatten

  def modelToView(table: JTable, modelRow: Int): Option[Int] =
    if modelRow < 0 || modelRow >= table.getModel.getRowCount then None
    else
      safeIndex {
        val viewRow = table.convertRowIndexToView(modelRow)
        Option.when(viewRow >= 0 && viewRow < table.getRowCount)(viewRow)
      }.flatten

  def runSelection(action: => Unit): Boolean =
    safeIndex {
      action
      true
    }.getOrElse(false)

  private def safeIndex[A](action: => A): Option[A] =
    try Some(action)
    catch
      case _: IllegalArgumentException | _: IndexOutOfBoundsException =>
        None
