package ch.jevans.sc4menu.ui

import java.awt.{GraphicsEnvironment, Toolkit}
import java.awt.event.{InputEvent, KeyEvent}
import javax.swing.{JMenuItem, KeyStroke}

final case class UiShortcut(keyCode: Int, modifiers: Int, label: String):
  def keyStroke: KeyStroke = KeyStroke.getKeyStroke(keyCode, modifiers)

object UiShortcuts:
  private val IsMac: Boolean =
    System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac")

  def menuShortcutMask: Int =
    if GraphicsEnvironment.isHeadless then
      if IsMac then InputEvent.META_DOWN_MASK else InputEvent.CTRL_DOWN_MASK
    else Toolkit.getDefaultToolkit.getMenuShortcutKeyMaskEx

  def cut: UiShortcut = menuShortcut(KeyEvent.VK_X, "X")
  def copy: UiShortcut = menuShortcut(KeyEvent.VK_C, "C")
  def paste: UiShortcut = menuShortcut(KeyEvent.VK_V, "V")
  def selectAll: UiShortcut = menuShortcut(KeyEvent.VK_A, "A")
  def undo: UiShortcut = menuShortcut(KeyEvent.VK_Z, "Z")

  def redo: UiShortcut =
    if IsMac then UiShortcut(KeyEvent.VK_Z, menuShortcutMask | InputEvent.SHIFT_DOWN_MASK, "Shift+Cmd+Z")
    else UiShortcut(KeyEvent.VK_Y, menuShortcutMask, "Ctrl+Y")

  def delete: UiShortcut =
    UiShortcut(KeyEvent.VK_DELETE, 0, if IsMac then "Delete" else "Del")

  def markReviewed: UiShortcut =
    UiShortcut(KeyEvent.VK_R, menuShortcutMask | InputEvent.SHIFT_DOWN_MASK, if IsMac then "Shift+Cmd+R" else "Ctrl+Shift+R")

  def menuItem(text: String, shortcut: Option[UiShortcut], enabled: Boolean, tooltip: Option[String] = None)(action: => Unit): JMenuItem =
    val item = JMenuItem(text)
    shortcut.foreach(key => item.setAccelerator(key.keyStroke))
    tooltip.foreach(item.setToolTipText)
    item.setEnabled(enabled)
    item.addActionListener(_ => action)
    item

  private def menuShortcut(keyCode: Int, suffix: String): UiShortcut =
    UiShortcut(keyCode, menuShortcutMask, if IsMac then s"Cmd+$suffix" else s"Ctrl+$suffix")
