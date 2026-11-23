package ch.jevans.sc4menu.ui

import java.awt.Point
import java.awt.event.{InputEvent, MouseEvent}
import javax.swing.{JTable, SwingUtilities, TransferHandler}
import javax.swing.event.MouseInputAdapter

object EntryTableDragSelectionSupport:
  private val DefaultDragThreshold = 5
  private val ActiveDragRowsProperty = "ch.jevans.sc4menu.entryTable.activeDragRows"

  final case class ArmedDrag(pressPoint: Point, pressedViewRow: Int, viewRows: Vector[Int])

  def install(table: JTable, dragAction: Int = TransferHandler.MOVE): Unit =
    val threshold = DefaultDragThreshold
    var armedDrag: Option[ArmedDrag] = None
    var dragStarted = false

    val captureHandler = new MouseInputAdapter:
      override def mousePressed(event: MouseEvent): Unit =
        armedDrag = armedDragFor(table, event)
        armedDrag.foreach(drag => setActiveDragRows(table, drag.viewRows))
        dragStarted = false

    val restoreHandler = new MouseInputAdapter:
      override def mousePressed(event: MouseEvent): Unit =
        armedDrag.foreach { drag =>
          restoreSelection(table, drag.viewRows)
        }

      override def mouseDragged(event: MouseEvent): Unit =
        armedDrag match
          case Some(drag) =>
            event.consume()
            restoreSelection(table, drag.viewRows)
            if crossesDragThreshold(drag.pressPoint, event.getPoint, threshold) && !dragStarted then
              dragStarted = true
              setActiveDragRows(table, drag.viewRows)
              Option(table.getTransferHandler).foreach(_.exportAsDrag(table, event, dragAction))
              restoreSelection(table, drag.viewRows)
              SwingUtilities.invokeLater(() => restoreSelection(table, drag.viewRows))
            else if dragStarted then
              restoreSelection(table, drag.viewRows)
          case None =>
            activeDragRows(table).foreach { viewRows =>
              event.consume()
              restoreSelection(table, viewRows)
            }

      override def mouseReleased(event: MouseEvent): Unit =
        armedDrag.foreach { drag =>
          if !dragStarted then selectSingleRow(table, drag.pressedViewRow)
          else restoreSelection(table, drag.viewRows)
        }
        armedDrag = None
        dragStarted = false
        clearActiveDragRows(table)

    val existingMouseListeners = table.getMouseListeners.toVector
    val existingMotionListeners = table.getMouseMotionListeners.toVector
    existingMouseListeners.foreach(table.removeMouseListener)
    existingMotionListeners.foreach(table.removeMouseMotionListener)
    table.addMouseListener(captureHandler)
    existingMouseListeners.foreach(table.addMouseListener)
    existingMotionListeners.foreach(table.addMouseMotionListener)
    table.addMouseListener(restoreHandler)
    table.addMouseMotionListener(restoreHandler)

  def armedDragFor(table: JTable, event: MouseEvent): Option[ArmedDrag] =
    if !isPlainLeftPress(event) then return None
    val row = table.rowAtPoint(event.getPoint)
    Option.when(row >= 0)(ArmedDrag(event.getPoint, row, dragRowsForPress(table, row)))

  def dragRowsForPress(table: JTable, row: Int): Vector[Int] =
    if table.isRowSelected(row) then table.getSelectedRows.toVector
    else Vector(row)

  def restoreSelection(table: JTable, viewRows: Vector[Int]): Unit =
    table.clearSelection()
    viewRows.sorted.foreach { row =>
      if row >= 0 && row < table.getRowCount then table.addRowSelectionInterval(row, row)
    }

  def activeDragRows(table: JTable): Option[Vector[Int]] =
    table.getClientProperty(ActiveDragRowsProperty) match
      case rows: Vector[?] =>
        val viewRows = rows.collect { case row: Int => row }
        Option.when(viewRows.nonEmpty)(viewRows)
      case _ =>
        None

  def clearActiveDragRows(table: JTable): Unit =
    table.putClientProperty(ActiveDragRowsProperty, null)

  def selectSingleRow(table: JTable, viewRow: Int): Unit =
    if viewRow >= 0 && viewRow < table.getRowCount then
      table.setRowSelectionInterval(viewRow, viewRow)

  def crossesDragThreshold(start: Point, current: Point, threshold: Int = DefaultDragThreshold): Boolean =
    math.abs(current.x - start.x) >= threshold || math.abs(current.y - start.y) >= threshold

  private def isPlainLeftPress(event: MouseEvent): Boolean =
    SwingUtilities.isLeftMouseButton(event) &&
      !event.isPopupTrigger &&
      (event.getModifiersEx & (InputEvent.SHIFT_DOWN_MASK | InputEvent.CTRL_DOWN_MASK | InputEvent.META_DOWN_MASK)) == 0

  private def setActiveDragRows(table: JTable, viewRows: Vector[Int]): Unit =
    table.putClientProperty(ActiveDragRowsProperty, viewRows.distinct.sorted)
