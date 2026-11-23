package ch.jevans.sc4menu.ui

import java.awt.{Component, KeyboardFocusManager}
import java.awt.event.{ActionEvent, InputEvent, KeyEvent}
import javax.swing.{AbstractAction, JComponent, KeyStroke}
import javax.swing.text.JTextComponent

object GlobalEditShortcutSupport:
  private val UndoAction = "global-edit-undo"
  private val RedoAction = "global-edit-redo"
  private val RedoStandardAction = "global-edit-redo-standard"
  private val SelectAllAction = "global-edit-select-all"

  def installUndoRedo(
      rootPane: JComponent,
      undo: () => Unit,
      redo: () => Unit,
      focusOwner: () => Component | Null = () => KeyboardFocusManager.getCurrentKeyboardFocusManager.getFocusOwner
  ): Unit =
    bind(rootPane, UiShortcuts.undo.keyStroke, UndoAction, focusOwner)(undo())
    bind(rootPane, UiShortcuts.redo.keyStroke, RedoAction, focusOwner)(redo())
    val standardRedo = KeyStroke.getKeyStroke(KeyEvent.VK_Z, UiShortcuts.menuShortcutMask | InputEvent.SHIFT_DOWN_MASK)
    if standardRedo != UiShortcuts.redo.keyStroke then
      bind(rootPane, standardRedo, RedoStandardAction, focusOwner)(redo())

  def installSelectAll(
      rootPane: JComponent,
      selectAll: () => Unit,
      focusOwner: () => Component | Null = () => KeyboardFocusManager.getCurrentKeyboardFocusManager.getFocusOwner
  ): Unit =
    bind(rootPane, UiShortcuts.selectAll.keyStroke, SelectAllAction, focusOwner)(selectAll())

  private[ui] def shouldRunGlobalEditShortcut(focusOwner: Component | Null): Boolean =
    Option(focusOwner) match
      case Some(text: JTextComponent) if text.isEditable && text.isEnabled => false
      case _                                                              => true

  private def bind(
      rootPane: JComponent,
      keyStroke: KeyStroke,
      actionName: String,
      focusOwner: () => Component | Null
  )(body: => Unit): Unit =
    rootPane.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW).put(keyStroke, actionName)
    rootPane.getActionMap.put(
      actionName,
      new AbstractAction:
        override def actionPerformed(event: ActionEvent): Unit =
          if shouldRunGlobalEditShortcut(focusOwner()) then body
    )
end GlobalEditShortcutSupport
