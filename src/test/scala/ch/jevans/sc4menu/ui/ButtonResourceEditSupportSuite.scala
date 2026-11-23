package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, ResolvedButtonIcon, ResolvedButtonText, SubmenuButtonDefinition}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceEdit, DisplayResourceOwnerKind, DisplayTextField}
import ch.jevans.sc4menu.ui.{ButtonResourceEditSupport, DisplayResourceEditorSupport}

import java.nio.file.Path

class ButtonResourceEditSupportSuite extends munit.FunSuite:
  test("builds a menu-button display resource subject from button exemplar bindings") {
    val button = menuButton(
      nameKey = Some(TgiKey(TgiKey.LTextType, 0x33333333, 0x44444444)),
      descriptionKey = Some(TgiKey(TgiKey.LTextType, 0x33333333, 0x55555555)),
      icon = Some("0x77777777")
    )

    val subject =
      ButtonResourceEditSupport.subjectFor(
        button,
        "Parks",
        ResolvedButtonText(Some("Parks"), Some("Park menu")),
        ResolvedButtonIcon(Some(0x77777777), None),
        "details"
      )

    assertEquals(subject.target.ownerKind, DisplayResourceOwnerKind.MenuButton)
    assertEquals(subject.target.targetTgi, button.definition.entryTgi)
    assertEquals(subject.binding.targetTgi, button.definition.entryTgi)
    assertEquals(subject.binding.nameKey, button.definition.nameKey)
    assertEquals(subject.binding.descriptionKey, button.definition.descriptionKey)
    assertEquals(subject.binding.iconInstanceId, Some(0x77777777))
    assert(subject.canEdit)
  }

  test("builds menu-button edit requests through the shared display-resource editor model") {
    val button = menuButton()
    val subject =
      ButtonResourceEditSupport.subjectFor(
        button,
        "Parks",
        ResolvedButtonText(Some("Parks"), Some("Park menu")),
        ResolvedButtonIcon(None, None),
        "details"
      )

    val request =
      DisplayResourceEditorSupport
        .requestFor(subject, "Green Space", "Park menu", None)
        .getOrElse(fail("expected resource edit request"))

    assertEquals(request.target.ownerKind, DisplayResourceOwnerKind.MenuButton)
    assertEquals(request.binding, ButtonResourceEditSupport.bindingFor(button))
    assertEquals(request.edits, Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Green Space")))
  }

  private def menuButton(
      nameKey: Option[TgiKey] = None,
      descriptionKey: Option[TgiKey] = None,
      icon: Option[String] = None
  ): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222),
        buttonId = Some("0x90000001"),
        parentId = Some("0x8A5971C5"),
        buttonClass = Some("0x00000001"),
        order = Some("0x00000064"),
        icon = icon,
        nameKey = nameKey,
        descriptionKey = descriptionKey
      ),
      Path.of("899-submenus/button-parks.dat")
    )
end ButtonResourceEditSupportSuite
