package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import javax.swing.{JMenuItem, JTable}

object TableSelectionActions:
  def nonEmptyMenuItems(table: JTable): Vector[JMenuItem] =
    if table.getRowCount > 0 then menuItems(table) else Vector.empty

  def menuItems(table: JTable): Vector[JMenuItem] =
    Vector(
      UiShortcuts.menuItem(
        I18n.text("common.selection.selectAll"),
        Some(UiShortcuts.selectAll),
        enabled = table.getRowCount > 0 && table.getSelectedRowCount < table.getRowCount
      )(selectAll(table)),
      UiShortcuts.menuItem(
        I18n.text("common.selection.deselectAll"),
        None,
        enabled = table.getSelectedRowCount > 0
      )(deselectAll(table)),
      UiShortcuts.menuItem(
        I18n.text("common.selection.invertSelection"),
        None,
        enabled = table.getRowCount > 0
      )(invertSelection(table))
    )

  def selectAll(table: JTable): Unit =
    if table.getRowCount > 0 then table.selectAll()

  def deselectAll(table: JTable): Unit =
    table.clearSelection()

  def invertSelection(table: JTable): Unit =
    val rowCount = table.getRowCount
    if rowCount > 0 then
      val selectedRows = table.getSelectedRows.toSet
      table.clearSelection()
      (0 until rowCount)
        .filterNot(selectedRows.contains)
        .foreach(row => table.addRowSelectionInterval(row, row))
