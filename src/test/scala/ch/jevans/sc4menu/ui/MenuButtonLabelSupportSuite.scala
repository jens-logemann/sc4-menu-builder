package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedGeneratedMenuButton
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonSpec}
import ch.jevans.sc4menu.model.Hex
import ch.jevans.sc4menu.ui.MenuButtonLabelSupport

import java.nio.file.Path

class MenuButtonLabelSupportSuite extends munit.FunSuite:
  test("generated submenu buttons use the shared tree label resolver") {
    val generated = managedButton(0x34e40b3d)
    val relativePath = Path.of("zz_sc4-menu-builder/sc4-menu-builder-patches.dat")

    val labels =
      MenuButtonLabelSupport.labelsForTree(
        topologyButtons = Vector.empty,
        orphanButtons = Vector.empty,
        generatedButtons = Vector(generated),
        generatedRelativePath = relativePath
      ) { button =>
        if button.definition.entryTgi == generated.button.entryTgi then "MattB CO$$$ - edited"
        else button.definition.displayId
      }

    assertEquals(labels(generated.button.entryTgi), "MattB CO$$$ - edited")
  }

  private def managedButton(id: Int): ManagedGeneratedMenuButton =
    ManagedGeneratedMenuButton(
      changeId = s"chg-${Hex.u32(id)}",
      button = GeneratedMenuButton(
        id,
        GeneratedMenuButtonSpec(
          name = "MattB CO$$$",
          description = "Click to open submenu.",
          parentId = 0x11bf1ca9,
          itemOrder = 2,
          iconPng = Vector(1, 2, 3)
        )
      )
    )
end MenuButtonLabelSupportSuite
