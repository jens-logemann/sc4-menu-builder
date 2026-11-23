package ch.jevans.sc4menu.ui

import java.awt.Point
import java.awt.event.{InputEvent, MouseAdapter, MouseEvent}
import javax.swing.{JComponent, JTable, SwingUtilities, TransferHandler}
import javax.swing.table.DefaultTableModel

class EntryTableDragSelectionSupportSuite extends munit.FunSuite:
  test("unselected pressed row becomes the drag selection") {
    val table = tableWithRows(4)
    table.setRowSelectionInterval(0, 0)

    assertEquals(EntryTableDragSelectionSupport.dragRowsForPress(table, 2), Vector(2))
  }

  test("pressing inside an existing selection drags the whole selection") {
    val table = tableWithRows(4)
    table.addRowSelectionInterval(1, 3)

    assertEquals(EntryTableDragSelectionSupport.dragRowsForPress(table, 2), Vector(1, 2, 3))
  }

  test("restoreSelection replaces accidental drag-selection rows") {
    val table = tableWithRows(5)
    table.addRowSelectionInterval(0, 4)

    EntryTableDragSelectionSupport.restoreSelection(table, Vector(1, 3))

    assertEquals(table.getSelectedRows.toVector, Vector(1, 3))
  }

  test("armed drag ignores selection-modified presses") {
    val table = tableWithRows(3)
    val event = pressEvent(table, row = 1, modifiers = InputEvent.BUTTON1_DOWN_MASK | InputEvent.SHIFT_DOWN_MASK)

    assertEquals(EntryTableDragSelectionSupport.armedDragFor(table, event), None)
  }

  test("drag threshold accepts horizontal or vertical movement") {
    assert(!EntryTableDragSelectionSupport.crossesDragThreshold(Point(10, 10), Point(14, 14)))
    assert(EntryTableDragSelectionSupport.crossesDragThreshold(Point(10, 10), Point(15, 10)))
    assert(EntryTableDragSelectionSupport.crossesDragThreshold(Point(10, 10), Point(10, 15)))
  }

  test("installed drag handler preserves multi-selection when dragging from selected row") {
    val table = tableWithRows(5)
    installSyntheticDefaultSelection(table, selectOnDrag = true)
    val transfer = RecordingTransferHandler()
    table.setTransferHandler(transfer)
    EntryTableDragSelectionSupport.install(table)
    table.setRowSelectionInterval(1, 3)

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_PRESSED, row = 2, x = 8))
    assertEquals(table.getSelectedRows.toVector, Vector(1, 2, 3))

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_DRAGGED, row = 2, x = 18, button = MouseEvent.NOBUTTON))
    drainEventQueue()

    assertEquals(transfer.exportedRows, Vector(1, 2, 3))
    assertEquals(table.getSelectedRows.toVector, Vector(1, 2, 3))
  }

  test("installed drag handler preserves multi-selection on later drag events") {
    val table = tableWithRows(7)
    installSyntheticDefaultSelection(table, selectOnDrag = true)
    val transfer = RecordingTransferHandler()
    table.setTransferHandler(transfer)
    EntryTableDragSelectionSupport.install(table)
    table.setRowSelectionInterval(1, 5)

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_PRESSED, row = 3, x = 8))
    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_DRAGGED, row = 3, x = 18, button = MouseEvent.NOBUTTON))
    drainEventQueue()
    assertEquals(table.getSelectedRows.toVector, Vector(1, 2, 3, 4, 5))

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_DRAGGED, row = 3, x = 24, button = MouseEvent.NOBUTTON))
    drainEventQueue()

    assertEquals(transfer.exportedRows, Vector(1, 2, 3, 4, 5))
    assertEquals(table.getSelectedRows.toVector, Vector(1, 2, 3, 4, 5))
  }

  test("installed drag handler exposes active drag rows after visible selection collapse") {
    val table = tableWithRows(5)
    val transfer = RecordingTransferHandler()
    table.setTransferHandler(transfer)
    EntryTableDragSelectionSupport.install(table)
    table.setRowSelectionInterval(1, 3)

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_PRESSED, row = 2, x = 8))
    table.setRowSelectionInterval(2, 2)
    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_DRAGGED, row = 2, x = 18, button = MouseEvent.NOBUTTON))
    drainEventQueue()

    assertEquals(transfer.exportedRows, Vector(1, 2, 3))
    assertEquals(EntryTableDragSelectionSupport.activeDragRows(table), Some(Vector(1, 2, 3)))
    assertEquals(table.getSelectedRows.toVector, Vector(1, 2, 3))

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_RELEASED, row = 2, x = 18))

    assertEquals(EntryTableDragSelectionSupport.activeDragRows(table), None)
  }

  test("installed drag handler keeps plain click semantics for selected multi-selection row") {
    val table = tableWithRows(5)
    installSyntheticDefaultSelection(table)
    EntryTableDragSelectionSupport.install(table)
    table.setRowSelectionInterval(1, 3)

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_PRESSED, row = 2, x = 8))
    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_RELEASED, row = 2, x = 8))

    assertEquals(table.getSelectedRows.toVector, Vector(2))
  }

  test("installed drag handler immediately drags an unselected pressed row") {
    val table = tableWithRows(5)
    installSyntheticDefaultSelection(table)
    val transfer = RecordingTransferHandler()
    table.setTransferHandler(transfer)
    EntryTableDragSelectionSupport.install(table)
    table.setRowSelectionInterval(1, 3)

    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_PRESSED, row = 4, x = 8))
    table.dispatchEvent(mouseEvent(table, MouseEvent.MOUSE_DRAGGED, row = 4, x = 18, button = MouseEvent.NOBUTTON))
    drainEventQueue()

    assertEquals(transfer.exportedRows, Vector(4))
    assertEquals(table.getSelectedRows.toVector, Vector(4))
  }

  private def tableWithRows(rows: Int): JTable =
    val model = DefaultTableModel()
    model.addColumn("Entry")
    (0 until rows).foreach(index => model.addRow(Array[AnyRef](s"Entry $index")))
    val table = JTable(model)
    table.setSize(320, rows * table.getRowHeight)
    table.getMouseListeners.foreach(table.removeMouseListener)
    table.getMouseMotionListeners.foreach(table.removeMouseMotionListener)
    table

  private def installSyntheticDefaultSelection(table: JTable, selectOnDrag: Boolean = false): Unit =
    table.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit =
        val row = table.rowAtPoint(event.getPoint)
        if row >= 0 then table.setRowSelectionInterval(row, row)
    )
    if selectOnDrag then
      table.addMouseMotionListener(new MouseAdapter:
        override def mouseDragged(event: MouseEvent): Unit =
          val row = table.rowAtPoint(event.getPoint)
          if row >= 0 then table.setRowSelectionInterval(row, row)
      )

  private def pressEvent(table: JTable, row: Int, modifiers: Int): MouseEvent =
    new MouseEvent(
      table,
      MouseEvent.MOUSE_PRESSED,
      System.currentTimeMillis(),
      modifiers,
      8,
      row * table.getRowHeight + table.getRowHeight / 2,
      1,
      false,
      MouseEvent.BUTTON1
    )

  private def mouseEvent(
      table: JTable,
      eventType: Int,
      row: Int,
      x: Int,
      button: Int = MouseEvent.BUTTON1
  ): MouseEvent =
    new MouseEvent(
      table,
      eventType,
      System.currentTimeMillis(),
      InputEvent.BUTTON1_DOWN_MASK,
      x,
      row * table.getRowHeight + table.getRowHeight / 2,
      1,
      false,
      button
    )

  private def drainEventQueue(): Unit =
    SwingUtilities.invokeAndWait(() => ())

  private final class RecordingTransferHandler extends TransferHandler:
    var exportedRows: Vector[Int] = Vector.empty

    override def exportAsDrag(component: JComponent, event: InputEvent, action: Int): Unit =
      exportedRows = component.asInstanceOf[JTable].getSelectedRows.toVector
end EntryTableDragSelectionSupportSuite
