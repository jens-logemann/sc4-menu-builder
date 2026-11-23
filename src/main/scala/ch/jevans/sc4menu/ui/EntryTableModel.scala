package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import javax.swing.table.AbstractTableModel

final class EntryTableModel extends AbstractTableModel:
  private var rows: Vector[EntryTableRow] = Vector.empty
  private var columnNames: Vector[String] = EntryTableModel.localizedColumnNames()

  def setRows(nextRows: Vector[EntryTableRow]): Unit =
    rows = nextRows
    fireTableDataChanged()

  def clearRows(): Unit =
    setRows(Vector.empty)

  def refreshLocalizedColumnNames(): Unit =
    columnNames = EntryTableModel.localizedColumnNames()
    fireTableStructureChanged()

  override def getRowCount: Int =
    rows.size

  override def getColumnCount: Int =
    3

  override def getColumnName(column: Int): String =
    columnNames.lift(column).getOrElse("")

  override def getColumnClass(columnIndex: Int): Class[?] =
    columnIndex match
      case 0 => classOf[Object]
      case _ => classOf[String]

  override def isCellEditable(rowIndex: Int, columnIndex: Int): Boolean =
    false

  override def getValueAt(rowIndex: Int, columnIndex: Int): AnyRef =
    val row = rows(rowIndex)
    columnIndex match
      case 0 => row
      case 1 => row.kindLabel
      case 2 => row.sourceLabelForDisplay
      case _ => null

object EntryTableModel:
  private def localizedColumnNames(): Vector[String] =
    Vector(
      I18n.text("entries.column.entry"),
      I18n.text("entries.column.kind"),
      I18n.text("entries.column.source")
    )
