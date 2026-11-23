package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{TableSelectionPreserver, TableSelectionState}

import javax.swing.JTable
import javax.swing.table.DefaultTableModel

class TableSelectionPreserverSuite extends munit.FunSuite:
  test("waits through empty intermediate table refreshes") {
    val state = TableSelectionState(Set("stable-row"), fallbackModelRow = 4)

    assert(!TableSelectionPreserver.canResolve(state, Vector.empty))
  }

  test("can restore when a selected row returns") {
    val state = TableSelectionState(Set("stable-row"), fallbackModelRow = 4)

    assert(TableSelectionPreserver.canResolve(state, Vector("temporary-row", "stable-row")))
  }

  test("falls back to a nearby row when selected rows disappeared") {
    val state = TableSelectionState(Set("removed-row"), fallbackModelRow = 4)

    assert(TableSelectionPreserver.canResolve(state, Vector("nearby-row")))
  }

  test("does not select stale rows after table model shrinks before restore") {
    val table = tableWithRows("first", "second")
    table.setRowSelectionInterval(1, 1)
    val state = TableSelectionPreserver.capture(table, Vector("first", "second")).get

    table.getModel.asInstanceOf[DefaultTableModel].setRowCount(0)

    TableSelectionPreserver.restoreNow(table, state, Vector("first", "second"))

    assertEquals(table.getSelectedRow, -1)
  }

  test("falls back within current table bounds when row keys are stale") {
    val table = tableWithRows("first", "second")
    table.setRowSelectionInterval(1, 1)
    val state = TableSelectionPreserver.capture(table, Vector("first", "second")).get

    table.getModel.asInstanceOf[DefaultTableModel].setRowCount(1)

    TableSelectionPreserver.restoreNow(table, state, Vector("first", "second"))

    assertEquals(table.getSelectedRow, 0)
  }

  test("captures explicit drag rows even if current table selection collapsed") {
    val table = tableWithRows("first", "second", "third", "fourth")
    table.setRowSelectionInterval(2, 2)

    val state = TableSelectionPreserver.captureViewRows(
      table,
      Vector("first", "second", "third", "fourth"),
      Vector(1, 2, 3)
    ).get

    assertEquals(state.selectedKeys, Set("second", "third", "fourth"))
  }

  private def tableWithRows(values: String*): JTable =
    val rows = values.map(value => Array[AnyRef](value)).toArray
    new JTable(new DefaultTableModel(rows, Array[AnyRef]("Name")))
end TableSelectionPreserverSuite
