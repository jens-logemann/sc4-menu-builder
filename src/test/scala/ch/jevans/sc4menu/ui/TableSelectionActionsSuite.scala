package ch.jevans.sc4menu.ui

import javax.swing.JTable
import javax.swing.table.DefaultTableModel

class TableSelectionActionsSuite extends munit.FunSuite:
  test("selection actions select clear and invert visible rows") {
    val table = tableWithRows(4)
    table.setRowSelectionInterval(1, 2)

    TableSelectionActions.invertSelection(table)
    assertEquals(table.getSelectedRows.toVector, Vector(0, 3))

    TableSelectionActions.selectAll(table)
    assertEquals(table.getSelectedRows.toVector, Vector(0, 1, 2, 3))

    TableSelectionActions.deselectAll(table)
    assertEquals(table.getSelectedRowCount, 0)
  }

  test("menu items expose enabled states for current selection") {
    val table = tableWithRows(2)
    val items = TableSelectionActions.menuItems(table)

    assertEquals(items.map(_.getText), Vector("Select All", "Deselect All", "Invert Selection"))
    assertEquals(items.map(_.isEnabled), Vector(true, false, true))

    table.selectAll()
    val selectedItems = TableSelectionActions.menuItems(table)
    assertEquals(selectedItems.map(_.isEnabled), Vector(false, true, true))
  }

  test("empty tables do not contribute a popup group") {
    val table = tableWithRows(0)

    assertEquals(TableSelectionActions.nonEmptyMenuItems(table), Vector.empty)
  }

  private def tableWithRows(rows: Int): JTable =
    val model = DefaultTableModel(Array[AnyRef]("Name"), 0)
    (0 until rows).foreach(row => model.addRow(Array[AnyRef](s"row-$row")))
    JTable(model)
