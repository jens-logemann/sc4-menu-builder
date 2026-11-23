package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.{DisplayResourceEditRequest, DisplayResourceEditorSupport, UiDialogSupport}

import java.awt.event.{InputEvent, KeyEvent}
import javax.swing.{JButton, JComponent, JPanel, JTextField, KeyStroke}

class UiDialogInteractionSupportSuite extends munit.FunSuite:
  test("orders primary and cancel actions according to platform convention") {
    val primary = JButton("Apply")
    val cancel = JButton("Cancel")

    assertEquals(UiDialogSupport.orderedActionButtons(primary, cancel, macOs = false), Vector(primary, cancel))
    assertEquals(UiDialogSupport.orderedActionButtons(primary, cancel, macOs = true), Vector(cancel, primary))
  }

  test("adds ordered action buttons to a panel") {
    val primary = JButton("Create")
    val cancel = JButton("Cancel")
    val panel = JPanel()

    UiDialogSupport.addOrderedActionButtons(panel, primary, cancel, macOs = true)

    assertEquals(panel.getComponent(0), cancel)
    assertEquals(panel.getComponent(1), primary)
  }

  test("builds a right-aligned action row with platform button order") {
    val primary = JButton("Use")
    val cancel = JButton("Cancel")

    val row = UiDialogSupport.actionRow(primary, cancel, macOs = false)

    assertEquals(row.getComponent(0), primary)
    assertEquals(row.getComponent(1), cancel)
    assert(!row.isOpaque)
  }

  test("sets a fixed preferred field width without changing height") {
    val field = JTextField("Example")
    val height = field.getPreferredSize.height

    UiDialogSupport.setFixedPreferredWidth(field, 320)

    assertEquals(field.getPreferredSize.width, 320)
    assertEquals(field.getPreferredSize.height, height)
    assertEquals(field.getMaximumSize.width, 320)
  }

  test("label helper links label to field and sets accessible name fallback") {
    val field = JTextField()

    val label = UiDialogSupport.labelFor("Plugins", field)

    assertEquals(label.getLabelFor, field)
    assertEquals(field.getAccessibleContext.getAccessibleName, "Plugins")
  }

  test("accessible helper sets name and description") {
    val button = JButton("Run")

    UiDialogSupport.setAccessible(button, "Rebuild output", "Writes generated output again.")

    assertEquals(button.getAccessibleContext.getAccessibleName, "Rebuild output")
    assertEquals(button.getAccessibleContext.getAccessibleDescription, "Writes generated output again.")
  }

  test("context-menu helper binds Shift+F10 and context-menu key") {
    val panel = JPanel()

    UiDialogSupport.bindContextMenuKey(panel)(())

    val input = panel.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT)
    assertEquals(input.get(KeyStroke.getKeyStroke(KeyEvent.VK_F10, InputEvent.SHIFT_DOWN_MASK)), "show-context-menu")
    assertEquals(input.get(KeyStroke.getKeyStroke(KeyEvent.VK_CONTEXT_MENU, 0)), "show-context-menu")
    assert(panel.getActionMap.get("show-context-menu") != null)
  }

  test("text change helper fires for document edits") {
    val field = JTextField()
    var updates = 0

    UiDialogSupport.onTextChanged(field) {
      updates += 1
    }
    field.setText("SimFox")

    assert(updates > 0)
  }

  test("display-resource requests know when the form already matches the managed edit") {
    val target = DisplayResourceTarget(
      DisplayResourceOwnerKind.Entry,
      TgiKey(TgiKey.ExemplarType, 0x12345678, 0x87654321),
      Some("Entry")
    )
    val binding = DisplayResourceBinding(target.targetTgi)
    val edit = ManagedDisplayResourceEdit(
      changeId = "edit-1",
      target = target,
      binding = binding,
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Name"))
    )
    val sameRequest = DisplayResourceEditRequest(target, binding, edit.edits)
    val changedRequest = DisplayResourceEditRequest(
      target,
      binding,
      Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Again"))
    )

    assert(!DisplayResourceEditorSupport.requestDiffersFromManaged(sameRequest, Some(edit)))
    assert(DisplayResourceEditorSupport.requestDiffersFromManaged(changedRequest, Some(edit)))
    assert(DisplayResourceEditorSupport.requestDiffersFromManaged(changedRequest, None))
  }
end UiDialogInteractionSupportSuite
