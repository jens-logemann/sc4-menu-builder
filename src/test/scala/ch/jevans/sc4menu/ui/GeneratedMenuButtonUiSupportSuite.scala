package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedGeneratedMenuButton
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonSpec}
import ch.jevans.sc4menu.model.Hex
import ch.jevans.sc4menu.ui.{GeneratedMenuButtonUiSupport, MenuTreeButtonState}

import java.nio.file.Path

class GeneratedMenuButtonUiSupportSuite extends munit.FunSuite:
  test("does not duplicate managed generated buttons that are already scanned from output") {
    val generated = managedButton(0x34e40b3d)
    val relativePath = Path.of("899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")
    val scanned = generated.located(relativePath)

    val overlay =
      GeneratedMenuButtonUiSupport.treeOverlayFromEffectiveChildren(
        effectiveChildren = Map(generated.button.definition.parentId.get -> Vector(scanned)),
        scannedChildren = Map(generated.button.definition.parentId.get -> Vector(scanned)),
        generatedButtons = Vector(generated),
        relativePath = relativePath
      )

    assertEquals(overlay.childrenByParentId(generated.button.definition.parentId.get).map(_.definition.entryTgi), Vector(scanned.definition.entryTgi))
    assertEquals(overlay.buttonStates(generated.button.entryTgi), MenuTreeButtonState.ManagedSaved)
    assertEquals(overlay.pinnedParentIds, Set(generated.button.buttonIdHex))
  }

  test("adds unsaved generated buttons as pending tree children") {
    val generated = managedButton(0x44e40b3d)
    val relativePath = Path.of("899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")
    val locatedGenerated = generated.located(relativePath)

    val overlay =
      GeneratedMenuButtonUiSupport.treeOverlayFromEffectiveChildren(
        effectiveChildren = Map(generated.button.definition.parentId.get -> Vector(locatedGenerated)),
        scannedChildren = Map.empty,
        generatedButtons = Vector(generated),
        relativePath = relativePath
      )

    val children = overlay.childrenByParentId(generated.button.definition.parentId.get)
    assertEquals(children.map(_.definition.entryTgi), Vector(generated.button.entryTgi))
    assertEquals(overlay.buttonStates(generated.button.entryTgi), MenuTreeButtonState.ManagedPending)
  }

  test("keeps generated buttons pending when effective children include drafted moves") {
    val generated = managedButton(0x64e40b3d)
    val relativePath = Path.of("899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")
    val targetParent = "0x35380C75"
    val moved =
      generated
        .located(relativePath)
        .copy(definition = generated.button.definition.copy(parentId = Some(targetParent)))

    val overlay =
      GeneratedMenuButtonUiSupport.treeOverlayFromEffectiveChildren(
        effectiveChildren = Map(targetParent -> Vector(moved)),
        scannedChildren = Map.empty,
        generatedButtons = Vector(generated),
        relativePath = relativePath
      )

    assertEquals(overlay.childrenByParentId(targetParent).map(_.definition.entryTgi), Vector(generated.button.entryTgi))
    assertEquals(overlay.buttonStates(generated.button.entryTgi), MenuTreeButtonState.ManagedPending)
  }

  test("marks scanned generated-output buttons without managed intent as stale output") {
    val generated = managedButton(0x54e40b3d)
    val relativePath = Path.of("899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")
    val scanned = generated.located(relativePath)

    val overlay =
      GeneratedMenuButtonUiSupport.treeOverlayFromEffectiveChildren(
        effectiveChildren = Map(generated.button.definition.parentId.get -> Vector(scanned)),
        scannedChildren = Map(generated.button.definition.parentId.get -> Vector(scanned)),
        generatedButtons = Vector.empty,
        relativePath = relativePath
      )

    assertEquals(overlay.buttonStates(generated.button.entryTgi), MenuTreeButtonState.ManagedStaleOutput)
    assertEquals(overlay.pinnedParentIds, Set(generated.button.buttonIdHex))
  }

  private def managedButton(id: Int): ManagedGeneratedMenuButton =
    ManagedGeneratedMenuButton(
      changeId = s"chg-${Hex.u32(id)}",
      button = GeneratedMenuButton(
        id,
        GeneratedMenuButtonSpec(
          name = "SimGoober CS$",
          description = "Click to open submenu.",
          parentId = 0x11bf1ca9,
          itemOrder = 2,
          iconPng = Vector(1, 2, 3)
        )
      )
    )
end GeneratedMenuButtonUiSupportSuite
