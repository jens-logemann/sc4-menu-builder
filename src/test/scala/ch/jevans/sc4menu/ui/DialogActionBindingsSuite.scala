package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.GeneratedMenuButtonSpec
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}

import javax.swing.{JButton, SwingUtilities}

class DialogActionBindingsSuite extends munit.FunSuite:
  test("display editor Apply button dispatches display and item-order changes and completes its callback") {
    val button = JButton("Apply")
    button.setEnabled(true)
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, TgiKey(0x11111111, 0x22222222, 0x33333333))
    val request = DisplayResourceEditorApplyRequest(
      Some(DisplayResourceEditRequest(target, DisplayResourceBinding(target.targetTgi), Vector(ch.jevans.sc4menu.resource.DisplayResourceEdit.Text(DisplayTextField.Name, "Updated name")))),
      Some(-12)
    )
    var started = 0
    var dispatched = Vector.empty[DisplayResourceEditorApplyRequest]
    var closed = 0

    DisplayResourceEditorDialogActions.bindApply(
      button,
      applyRequest = () => Some(request),
      onNoChanges = () => fail("Apply should have a request"),
      onApplyStarted = () => started += 1,
      schedule = run => run(),
      onApply = (value, completed) => {
        dispatched :+= value
        completed(true)
      },
      onSuccess = () => closed += 1,
      onFailure = () => fail("Apply should have succeeded")
    )

    button.doClick()
    flushEdt()

    assertEquals(started, 1)
    assertEquals(dispatched, Vector(request))
    assertEquals(closed, 1)
  }

  test("display editor Clear button dispatches the owning button target before closing") {
    val button = JButton("Clear")
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, TgiKey(0x11111111, 0x22222222, 0x44444444))
    var cleared = Vector.empty[DisplayResourceTarget]
    var closed = 0

    DisplayResourceEditorDialogActions.bindClear(button, target, value => cleared :+= value, () => closed += 1)
    button.doClick()

    assertEquals(cleared, Vector(target))
    assertEquals(closed, 1)
  }

  test("generated button Create validates before dispatching a completed specification") {
    val button = JButton("Create")
    var status = Vector.empty[String]
    var created = Vector.empty[GeneratedMenuButtonSpec]
    var closed = 0
    var name = "  Fire  "
    var icon = Option.empty[Vector[Byte]]

    GeneratedMenuButtonCreateDialogActions.bindCreate(
      button,
      createSpec = () => GeneratedMenuButtonCreateDialogActions.validate(name, "  Safety  ", 17, -4, icon),
      onValidationError = message => status :+= message,
      onCreated = spec => created :+= spec,
      close = () => closed += 1
    )

    button.doClick()
    assertEquals(status, Vector(I18n.text("generatedButton.status.chooseIcon")))
    assertEquals(created, Vector.empty)
    assertEquals(closed, 0)

    name = "   "
    icon = Some(Vector[Byte](1, 2, 3))
    button.doClick()
    assertEquals(status, Vector(I18n.text("generatedButton.status.chooseIcon"), I18n.text("generatedButton.status.enterName")))
    assertEquals(created, Vector.empty)
    assertEquals(closed, 0)

    name = "  Fire  "
    icon = Some(Vector[Byte](1, 2, 3))
    button.doClick()

    assertEquals(created, Vector(GeneratedMenuButtonSpec("Fire", "Safety", 17, -4, Vector[Byte](1, 2, 3))))
    assertEquals(closed, 1)
  }

  private def flushEdt(): Unit =
    SwingUtilities.invokeAndWait(() => ())
end DialogActionBindingsSuite
