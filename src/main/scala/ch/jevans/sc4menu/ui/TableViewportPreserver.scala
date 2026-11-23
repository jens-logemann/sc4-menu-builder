package ch.jevans.sc4menu.ui

import java.awt.Point
import javax.swing.{JTable, JViewport, SwingUtilities}

final case class TableViewportState[K](
    fallbackPosition: Point,
    anchorKey: Option[K],
    anchorOffsetY: Int
)

object TableViewportPreserver:
  def canResolve[K](state: TableViewportState[K], rowKeys: IndexedSeq[K]): Boolean =
    state.anchorKey.forall(rowKeys.contains)

  def capture[K](table: JTable, rowKeys: IndexedSeq[K]): Option[TableViewportState[K]] =
    table.getParent match
      case viewport: JViewport =>
        val position = viewport.getViewPosition
        val viewRow = table.rowAtPoint(Point(0, position.y))
        val modelRowOption = TableRowIndexSupport.viewToModel(table, viewRow)
        val modelRow = modelRowOption.getOrElse(-1)
        val anchorKey = rowKeys.lift(modelRow)
        val offset =
          if modelRowOption.isDefined then
            position.y - table.getCellRect(viewRow, 0, true).y
          else 0
        Some(TableViewportState(Point(position), anchorKey, offset.max(0)))
      case _ =>
        None

  def restoreLater[K](table: JTable, state: Option[TableViewportState[K]], rowKeys: IndexedSeq[K]): Unit =
    state.foreach { value =>
      def restoreNow(): Unit =
        table.getParent match
          case viewport: JViewport =>
            val y =
              value.anchorKey
                .flatMap(key => rowKeys.indexOf(key) match
                  case -1    => None
                  case index => Some(index)
                )
                .flatMap(modelRow => TableRowIndexSupport.modelToView(table, modelRow))
                .map(viewRow => table.getCellRect(viewRow, 0, true).y + value.anchorOffsetY)
                .getOrElse(value.fallbackPosition.y)
            viewport.setViewPosition(Point(value.fallbackPosition.x, y.max(0)))
          case _ =>
            ()

      SwingUtilities.invokeLater(() =>
        restoreNow()
        SwingUtilities.invokeLater(() => restoreNow())
      )
    }
