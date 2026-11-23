package ch.jevans.sc4menu.ui

import java.awt.event.MouseEvent
import javax.swing.{JTable, JToolTip}

/** Table-specific tooltip behavior over the window's current published rows. */
final class EntryTableView(model: EntryTableModel, rows: () => Vector[EntryTableRow]) extends JTable(model):
  override def createToolTip(): JToolTip = IconTooltips.create(this)

  override def getToolTipText(event: MouseEvent): String =
    val viewRow = rowAtPoint(event.getPoint)
    val tooltip =
      if viewRow < 0 then None
      else rows().lift(convertRowIndexToModel(viewRow)).map { row =>
        IconTooltips.Content(row.tooltipHtml, row.displayIcon.flatMap(Sc4IconFactory.naturalIcon))
      }
    IconTooltips.setIcon(this, tooltip.flatMap(_.icon))
    tooltip.map(_.html).orNull
