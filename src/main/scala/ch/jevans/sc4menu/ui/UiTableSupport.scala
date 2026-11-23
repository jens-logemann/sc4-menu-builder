package ch.jevans.sc4menu.ui

import java.awt.Color
import javax.swing.{JTable, UIManager}
import javax.swing.table.DefaultTableModel

object UiTableSupport:
  private val HeaderTooltipsKey = "sc4MenuBuilder.headerTooltips"
  private val HeaderTooltipsInstalledKey = "sc4MenuBuilder.headerTooltipsInstalled"

  def readOnlyTableModel(columns: Array[AnyRef]): DefaultTableModel =
    readOnlyTableModel(columns, Array.fill(columns.length)(classOf[Object]))

  def readOnlyTableModel(columns: Array[AnyRef], columnClasses: Array[Class[?]]): DefaultTableModel =
    new DefaultTableModel(columns, 0):
      override def isCellEditable(row: Int, column: Int): Boolean = false
      override def getColumnClass(columnIndex: Int): Class[?] =
        columnClasses.lift(columnIndex).getOrElse(classOf[Object])

  def replaceRows(model: DefaultTableModel, rows: Vector[Array[AnyRef]]): Unit =
    val data = model.getDataVector.asInstanceOf[java.util.Vector[java.util.Vector[AnyRef]]]
    data.clear()
    rows.foreach { row =>
      val cells = java.util.Vector[AnyRef](row.length)
      row.foreach(cells.add)
      data.add(cells)
    }
    model.fireTableDataChanged()

  def configureDarkTable(table: JTable): Unit =
    val tableBackground = UIManager.getColor("Table.background")
    val headerBackground = UIManager.getColor("TableHeader.background")
    table.setFillsViewportHeight(true)
    table.setBackground(tableBackground)
    table.setGridColor(Color(0x2b2732))
    table.getTableHeader.setBackground(headerBackground)
    table.getTableHeader.setForeground(UIManager.getColor("TableHeader.foreground"))
    table.getTableHeader.setOpaque(true)

  def installHeaderTooltips(table: JTable, tooltips: Vector[String]): Unit =
    val header = table.getTableHeader
    header.putClientProperty(HeaderTooltipsKey, tooltips)
    if !java.lang.Boolean.TRUE.equals(header.getClientProperty(HeaderTooltipsInstalledKey)) then
      header.putClientProperty(HeaderTooltipsInstalledKey, java.lang.Boolean.TRUE)
      header.addMouseMotionListener(new java.awt.event.MouseAdapter:
        override def mouseMoved(event: java.awt.event.MouseEvent): Unit =
          val column = table.columnAtPoint(event.getPoint)
          val currentTooltips =
            header.getClientProperty(HeaderTooltipsKey) match
              case values: Vector[?] => values.collect { case text: String => text }
              case _                 => Vector.empty
          header.setToolTipText(currentTooltips.lift(column).orNull)
      )
