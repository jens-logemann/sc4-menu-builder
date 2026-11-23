package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, ResolvedButtonIcon, SubmenuButtonDefinition}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.{ButtonResourceEditSupport, DetailTextGuidance, MenuButtonDetailsModel, MenuButtonDetailsText, MenuTreeButtonState}

import java.nio.file.Path

class MenuButtonDetailsTextSuite extends munit.FunSuite:
  test("renders selected button metadata with readable state, resource bindings, and source path") {
    val text =
      MenuButtonDetailsText.render(
        MenuButtonDetailsModel(
          label = "SimFox Trees",
          originalLabel = "SimFox Trees Original",
          description = "Click to open submenu.",
          button = button,
          icon = resolvedIcon,
          managedEdit = None,
          outputState = Some(MenuTreeButtonState.ManagedSaved),
          parentLabel = Some("Trees (0x4A22EA06)"),
          overrideLines = Vector(
            I18n.text("details.fact.overrides", "899-submenus/early-button.dat"),
            I18n.text("details.fact.overwrittenBy", "899-submenus/late-button.dat")
          )
        )
      )

    assert(text.contains(I18n.text("details.fact.managedState", I18n.text("details.buttonState.savedManagedOutput"))))
    assert(text.contains(DetailTextGuidance.EditAndMoveHint))
    assert(text.contains(I18n.text("details.fact.displayEdit", I18n.text("common.none"))))
    assert(text.contains(I18n.text("details.fact.originalDisplayName", "SimFox Trees Original")))
    assert(text.contains(I18n.text("details.fact.buttonId", "0xAE352D86")))
    assert(text.contains(I18n.text("details.fact.buttonExemplarTgi", "0x6534284A-0x2A3858E4-0xAE352D86")))
    assert(text.contains(I18n.text("details.fact.parentMenu", "Trees (0x4A22EA06)")))
    assert(text.contains(I18n.text("details.fact.buttonClass", s"${I18n.text("details.buttonClass.submenuButton")} (0x00000001)")))
    assert(text.contains(I18n.text("details.fact.itemOrder", "-48 (0xFFFFFFD0)")))
    assert(text.contains(I18n.text("details.fact.sourceFile", "899-submenus/buttons.dat")))
    assert(text.contains(I18n.text("details.fact.overrides", "899-submenus/early-button.dat")))
    assert(text.contains(I18n.text("details.fact.overwrittenBy", "899-submenus/late-button.dat")))
    assert(text.contains("Name LTEXT: 0x2026960B-0x123007BB-0xAE352D86"))
    assert(text.contains("Description LTEXT: 0x2026960B-0x123006AA-0xAE352D86"))
    assert(text.contains("Icon: PngImage 0x856DDBAC-0x6A386D26-0xAE352D86, 176x44"))
    assert(text.indexOf(I18n.text("details.fact.description", "Click to open submenu.")) < text.indexOf(I18n.text("details.fact.sourceFile", "899-submenus/buttons.dat")))
    assert(text.indexOf(I18n.text("details.fact.sourceFile", "899-submenus/buttons.dat")) < text.indexOf(I18n.text("details.fact.overrides", "899-submenus/early-button.dat")))
    assert(text.indexOf(I18n.text("details.fact.overwrittenBy", "899-submenus/late-button.dat")) < text.indexOf(I18n.text("details.section.button")))
    assert(text.indexOf(I18n.text("details.section.displayResources")) < text.indexOf(I18n.text("details.section.technicalIdentifiers")))
    assert(text.indexOf(I18n.text("details.section.technicalIdentifiers")) < text.indexOf(I18n.text("details.fact.buttonExemplarTgi", "0x6534284A-0x2A3858E4-0xAE352D86")))
  }

  test("summarizes pending managed resource edit fields and keeps base icon diagnostics") {
    val edit =
      ManagedDisplayResourceEdit(
        changeId = "edit-button",
        target = DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, button.definition.entryTgi, Some("SimFox Trees")),
        binding = DisplayResourceBinding(button.definition.entryTgi),
        edits = Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, "SimFox Trees Deluxe"),
          DisplayResourceEdit.Text(DisplayTextField.Description, "Updated description"),
          DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3, 4))
        )
      )

    val text =
      MenuButtonDetailsText.render(
        MenuButtonDetailsModel(
          label = "SimFox Trees Deluxe",
          originalLabel = "SimFox Trees",
          description = "Updated description",
          button = button,
          icon = resolvedIcon,
          managedEdit = Some(edit),
          outputState = Some(MenuTreeButtonState.ManagedPending),
          parentLabel = Some("Trees (0x4A22EA06)")
        )
      )

    assert(text.contains(I18n.text("details.fact.managedState", I18n.text("details.buttonState.pendingExport"))))
    assert(text.contains(I18n.text("details.fact.displayEdit", Vector(I18n.text("display.field.name"), I18n.text("display.field.description"), I18n.text("display.field.icon")).mkString(", "))))
    assert(text.contains("Icon: managed PNG edit (4 bytes); base: PngImage 0x856DDBAC-0x6A386D26-0xAE352D86, 176x44"))
  }

  test("labels existing resource-edited buttons distinctly from generated output state") {
    val text =
      MenuButtonDetailsText.render(
        MenuButtonDetailsModel(
          label = "SimFox Trees Deluxe",
          originalLabel = "SimFox Trees",
          description = "Updated description",
          button = button,
          icon = resolvedIcon,
          managedEdit = None,
          outputState = Some(MenuTreeButtonState.DisplayEdited),
          parentLabel = Some("Trees (0x4A22EA06)")
        )
      )

    assert(text.contains(I18n.text("details.fact.managedState", I18n.text("details.buttonState.displayEdited"))))
  }

  test("resource editor subject exposes the effective button Item Order") {
    val subject =
      ButtonResourceEditSupport.subjectFor(
        button,
        "SimFox Trees",
        ch.jevans.sc4menu.menu.ResolvedButtonText(Some("SimFox Trees"), Some("Click to open submenu.")),
        resolvedIcon,
        details = ""
      )

    assertEquals(subject.itemOrder.map(_.currentValue), Some(-48))
  }

  private def button: LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0xae352d86),
        buttonId = Some("0xAE352D86"),
        parentId = Some("0x4A22EA06"),
        buttonClass = Some("0x00000001"),
        order = Some("0xFFFFFFD0"),
        icon = Some("0xAE352D86"),
        nameKey = Some(TgiKey(TgiKey.LTextType, 0x123007bb, 0xae352d86)),
        descriptionKey = Some(TgiKey(TgiKey.LTextType, 0x123006aa, 0xae352d86))
      ),
      Path.of("899-submenus", "buttons.dat")
    )

  private def resolvedIcon: ResolvedButtonIcon =
    ResolvedButtonIcon(
      iconInstanceId = Some(0xae352d86),
      resource = Some(
        ImageResourceSnapshot(
          entryTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xae352d86),
          kind = ResourceKind.PngImage,
          byteSize = 128,
          width = Some(176),
          height = Some(44),
          bytes = Array[Byte](1, 2, 3)
        )
      )
    )
end MenuButtonDetailsTextSuite
