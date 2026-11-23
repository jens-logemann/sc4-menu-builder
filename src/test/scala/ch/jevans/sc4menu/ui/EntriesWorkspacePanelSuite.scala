package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.PatchedItemKind
import ch.jevans.sc4menu.model.TgiKey

import java.awt.{BorderLayout, Container}
import java.awt.event.{KeyEvent, MouseEvent}
import javax.swing.{JLabel, JPanel, JSplitPane, JTable, KeyStroke, ListSelectionModel}
import javax.swing.table.TableRowSorter

class EntriesWorkspacePanelSuite extends munit.FunSuite:
  test("workspace configures table and actions before registering the shared split") {
    SwingDispatch.onEdtAndWait {
      val table = JTable(EntryTableModel())
      val details = JPanel()
      val bar = SearchFilterBar("Search", "Ready", () => (), _ => ())
      var events = Vector.empty[String]
      val panel = EntriesWorkspacePanel(table, bar, { events :+= "details"; details }, () => (), () => {
        assertEquals(table.getSelectionModel.getSelectionMode, ListSelectionModel.MULTIPLE_INTERVAL_SELECTION)
        assertEquals(table.getRowHeight, 38)
        events :+= "actions"
      }, split => {
        assertEquals(split.getOrientation, JSplitPane.VERTICAL_SPLIT)
        assertEquals(split.getResizeWeight, 0.72)
        assert(split.getBottomComponent eq details)
        events :+= "split"
      })
      assertEquals(events, Vector("actions", "details", "split"))
      val layout = panel.getLayout.asInstanceOf[BorderLayout]
      assert(layout.getLayoutComponent(BorderLayout.NORTH) eq bar)
      assert(layout.getLayoutComponent(BorderLayout.CENTER) eq panel.split)
      bar.setSearchText("find me")
      val actionKey = panel.getInputMap(javax.swing.JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT)
        .get(KeyStroke.getKeyStroke(KeyEvent.VK_F, UiShortcuts.menuShortcutMask))
      assert(actionKey != null)
      panel.getActionMap.get(actionKey).actionPerformed(null)
      assertEquals(bar.searchField.getSelectedText, "find me")
    }
  }

  test("adjusting selection is suppressed; settled selection runs details before persistence") {
    SwingDispatch.onEdtAndWait {
      val model = EntryTableModel()
      model.setRows(Vector(row("One", "A"), row("Two", "B")))
      val table = JTable(model)
      var events = Vector.empty[String]
      EntriesWorkspacePanel(table, SearchFilterBar("Search", "Ready", () => (), _ => ()), JPanel(),
        () => { events :+= "details"; events :+= "persist" }, () => (), _ => ())
      table.getSelectionModel.setValueIsAdjusting(true)
      table.setRowSelectionInterval(0, 1)
      assertEquals(events, Vector.empty)
      table.getSelectionModel.setValueIsAdjusting(false)
      assertEquals(events, Vector("details", "persist"))
      assertEquals(table.getSelectedRows.toVector, Vector(0, 1))
    }
  }

  test("table tooltip maps sorted view rows and reads latest published row data") {
    SwingDispatch.onEdtAndWait {
      val model = EntryTableModel()
      var rows = Vector(row("Zulu", "Z"), row("Alpha", "A"))
      model.setRows(rows)
      val table = EntryTableView(model, () => rows)
      table.setSize(600, 120)
      table.setRowSorter(TableRowSorter(model))
      table.getRowSorter.toggleSortOrder(2)
      assertEquals(table.convertRowIndexToModel(0), 1)
      val event = mouse(table, 2)
      assertEquals(table.getToolTipText(event), rows(1).tooltipHtml)
      rows = rows.updated(1, rows(1).copy(entryLabel = "Updated"))
      assertEquals(table.getToolTipText(event), rows(1).tooltipHtml)
      assert(table.createToolTip().getComponent eq table)
    }
  }

  test("empty-space and no-longer-published rows clear tooltip text and stale icon") {
    SwingDispatch.onEdtAndWait {
      val model = EntryTableModel()
      var rows = Vector(row("One", "A"))
      model.setRows(rows)
      val table = EntryTableView(model, () => rows)
      table.setSize(600, 120)
      IconTooltips.setIcon(table, Some(EmptyIcon(44, 44)))
      assertEquals(table.getToolTipText(mouse(table, 100)), null)
      val tooltip = table.createToolTip()
      tooltip.setTipText("text")
      assert(labels(tooltip).forall(_.getIcon == null))
      rows = Vector.empty
      assertEquals(table.getToolTipText(mouse(table, 2)), null)
    }
  }

  private def mouse(table: JTable, y: Int): MouseEvent =
    MouseEvent(table, MouseEvent.MOUSE_MOVED, 0L, 0, 2, y, 0, false)

  private def labels(container: Container): Vector[JLabel] =
    container.getComponents.toVector.flatMap {
      case label: JLabel => Vector(label)
      case child: Container => labels(child)
      case _ => Vector.empty
    }

  private def row(label: String, source: String): EntryTableRow =
    EntryTableRow(
      entryLabel = label, description = None, icon = None, itemOrder = None, installed = Some(true),
      menuLabel = "Menu", parentId = "0x12345678", targetTgi = TgiKey(TgiKey.ExemplarType, 1, 2),
      itemKind = PatchedItemKind.Building, kindLabel = "Building", sourceLabel = source,
      overwritten = false, blocked = false, sourceLoadOrder = None, patchSourceOrder = None,
      nativeTieOrder = None, plopCost = None, worth = None, catalogLotSize = None,
      patchAssignment = None, vanillaEntry = None
    )
