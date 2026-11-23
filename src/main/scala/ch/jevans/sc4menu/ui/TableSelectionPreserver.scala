package ch.jevans.sc4menu.ui

import javax.swing.{JTable, SwingUtilities}

final case class TableSelectionState[K](
    selectedKeys: Set[K],
    fallbackModelRow: Int
)

object TableSelectionPreserver:
  def canResolve[K](state: TableSelectionState[K], rowKeys: IndexedSeq[K]): Boolean =
    state.selectedKeys.exists(rowKeys.contains) || rowKeys.nonEmpty

  def capture[K](table: JTable, rowKeys: IndexedSeq[K]): Option[TableSelectionState[K]] =
    captureViewRows(table, rowKeys, table.getSelectedRows.toVector)

  def captureViewRows[K](table: JTable, rowKeys: IndexedSeq[K], viewRows: IndexedSeq[Int]): Option[TableSelectionState[K]] =
    val selectedModelRows =
      viewRows.toVector
        .distinct
        .flatMap(viewRow => TableRowIndexSupport.viewToModel(table, viewRow))
    val selectedKeys =
      selectedModelRows
        .flatMap(modelRow => rowKeys.lift(modelRow))
        .toSet
    Option.when(selectedKeys.nonEmpty) {
      val leadViewRow = table.getSelectionModel.getLeadSelectionIndex
      val leadModelRow =
        TableRowIndexSupport.viewToModel(table, leadViewRow)
          .orElse(selectedModelRows.headOption)
          .getOrElse(0)
      TableSelectionState(selectedKeys, leadModelRow.max(0))
    }

  def restoreLater[K](table: JTable, state: Option[TableSelectionState[K]], rowKeys: IndexedSeq[K]): Unit =
    state.foreach { value =>
      SwingUtilities.invokeLater(() =>
        restoreNow(table, value, rowKeys)
        SwingUtilities.invokeLater(() => restoreNow(table, value, rowKeys))
      )
    }

  private[sc4menu] def restoreNow[K](table: JTable, value: TableSelectionState[K], rowKeys: IndexedSeq[K]): Unit =
    table.clearSelection()
    val matchingRows =
      rowKeys.zipWithIndex.collect {
        case (key, modelRow) if value.selectedKeys.contains(key) => modelRow
      }
    val restoredMatching =
      matchingRows.foldLeft(false) { (restoredAny, modelRow) =>
        addModelRowSelection(table, modelRow) || restoredAny
      }
    if !restoredMatching && table.getRowCount > 0 then
      val availableModelRows = math.min(rowKeys.size, table.getModel.getRowCount)
      if availableModelRows > 0 then
        val modelRow = value.fallbackModelRow.min(availableModelRows - 1).max(0)
        setModelRowSelection(table, modelRow)

  private def addModelRowSelection(table: JTable, modelRow: Int): Boolean =
    TableRowIndexSupport.modelToView(table, modelRow).exists { viewRow =>
      TableRowIndexSupport.runSelection(table.addRowSelectionInterval(viewRow, viewRow))
    }

  private def setModelRowSelection(table: JTable, modelRow: Int): Boolean =
    TableRowIndexSupport.modelToView(table, modelRow).exists { viewRow =>
      TableRowIndexSupport.runSelection(table.setRowSelectionInterval(viewRow, viewRow))
    }
