package ch.jevans.sc4menu.ui

import java.awt.event.ActionEvent
import javax.swing.{JComponent, JPanel}
import javax.swing.text.JTextComponent
import javax.swing.JTextField

class GlobalEditShortcutSupportSuite extends munit.FunSuite:
  test("global edit shortcuts run outside editable text fields") {
    assert(GlobalEditShortcutSupport.shouldRunGlobalEditShortcut(null))
    assert(GlobalEditShortcutSupport.shouldRunGlobalEditShortcut(JPanel()))

    val search = JTextField("seasonal")
    assert(!GlobalEditShortcutSupport.shouldRunGlobalEditShortcut(search))

    search.setEditable(false)
    assert(GlobalEditShortcutSupport.shouldRunGlobalEditShortcut(search))
  }

  test("installed shortcuts dispatch undo, redo, and select all through root pane") {
    val root = JPanel()
    var undoCount = 0
    var redoCount = 0
    var selectAllCount = 0

    GlobalEditShortcutSupport.installUndoRedo(
      root,
      undo = () => undoCount += 1,
      redo = () => redoCount += 1,
      focusOwner = () => root
    )
    GlobalEditShortcutSupport.installSelectAll(
      root,
      selectAll = () => selectAllCount += 1,
      focusOwner = () => root
    )

    val inputMap = root.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW)
    val undoActionName = inputMap.get(UiShortcuts.undo.keyStroke)
    val redoActionName = inputMap.get(UiShortcuts.redo.keyStroke)
    val selectAllActionName = inputMap.get(UiShortcuts.selectAll.keyStroke)

    root.getActionMap.get(undoActionName).actionPerformed(ActionEvent(root, ActionEvent.ACTION_PERFORMED, "undo"))
    root.getActionMap.get(redoActionName).actionPerformed(ActionEvent(root, ActionEvent.ACTION_PERFORMED, "redo"))
    root.getActionMap.get(selectAllActionName).actionPerformed(ActionEvent(root, ActionEvent.ACTION_PERFORMED, "select-all"))

    assertEquals(undoCount, 1)
    assertEquals(redoCount, 1)
    assertEquals(selectAllCount, 1)
  }

  test("installed shortcuts do not dispatch while editable text owns focus") {
    val root = JPanel()
    val text: JTextComponent = JTextField("filter")
    var undoCount = 0
    var selectAllCount = 0

    GlobalEditShortcutSupport.installUndoRedo(
      root,
      undo = () => undoCount += 1,
      redo = () => (),
      focusOwner = () => text
    )
    GlobalEditShortcutSupport.installSelectAll(
      root,
      selectAll = () => selectAllCount += 1,
      focusOwner = () => text
    )

    val inputMap = root.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW)
    val undoActionName = inputMap.get(UiShortcuts.undo.keyStroke)
    val selectAllActionName = inputMap.get(UiShortcuts.selectAll.keyStroke)
    root.getActionMap.get(undoActionName).actionPerformed(ActionEvent(root, ActionEvent.ACTION_PERFORMED, "undo"))
    root.getActionMap.get(selectAllActionName).actionPerformed(ActionEvent(root, ActionEvent.ACTION_PERFORMED, "select-all"))

    assertEquals(undoCount, 0)
    assertEquals(selectAllCount, 0)
  }
end GlobalEditShortcutSupportSuite
