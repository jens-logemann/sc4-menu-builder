package ch.jevans.sc4menu.ui

import java.awt.BorderLayout
import javax.swing.{JComponent, JPanel, JSplitPane, JTable, ListSelectionModel, UIManager}

/** Entries surface composition; selection effects and shared divider policies remain window-owned. */
final class EntriesWorkspacePanel(
    table: JTable,
    bar: SearchFilterBar,
    details: => JComponent,
    onSelectionSettled: () => Unit,
    installEntryActions: () => Unit,
    onSplitReady: JSplitPane => Unit
) extends JPanel(BorderLayout()):
  setBackground(UIManager.getColor("Table.background"))
  table.setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION)
  table.setRowHeight(38)
  EntryTableColumnSupport.configure(table)
  table.getSelectionModel.addListSelectionListener(event =>
    if !event.getValueIsAdjusting then onSelectionSettled()
  )
  installEntryActions()
  val split = JSplitPane(JSplitPane.VERTICAL_SPLIT, AutoHideScrollPane(table), details)
  UiSplitPaneSupport.installThinDetailDivider(split)
  split.setResizeWeight(0.72)
  onSplitReady(split)
  bar.installFindShortcut(this)
  add(bar, BorderLayout.NORTH)
  add(split, BorderLayout.CENTER)
