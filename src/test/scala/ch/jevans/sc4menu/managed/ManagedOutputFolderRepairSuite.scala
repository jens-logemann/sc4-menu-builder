package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.managed.{ManagedOutputFolderRepair, ManagedProjectHealth, ManagedProjectHealthIssue, ManagedProjectHealthState}
import ch.jevans.sc4menu.menu.{MenuEntryRef, MenuExportTargetKey, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.Sc4SubmenuProperties

import java.nio.file.Path

class ManagedOutputFolderRepairSuite extends munit.FunSuite:
  private val plugins = Path.of("/plugins")
  private val legacyOutput = plugins.resolve("899-submenus/zz_sc4-menu-builder")
  private val directOutput = plugins.resolve("zz_sc4-menu-builder")
  private val outputFileName = "sc4-menu-builder-patches.dat"

  test("recommends direct default output when nested output loses to a later submenu patch") {
    val health =
      healthWithExternalOverride(
        managedFile = Path.of("899-submenus/zz_sc4-menu-builder").resolve(outputFileName),
        externalFile = Path.of("899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat")
      )

    val recommendation = ManagedOutputFolderRepair.recommend(health, plugins, legacyOutput, directOutput)

    assert(recommendation.nonEmpty)
    assertEquals(recommendation.get.recommendedOutputFolder, directOutput.toAbsolutePath.normalize())
    assertEquals(recommendation.get.recommendedOutputFiles.map(_.getFileName.toString), Vector(outputFileName))
  }

  test("does not recommend a switch when the configured output folder is already the direct default") {
    val health =
      healthWithExternalOverride(
        managedFile = Path.of("zz_sc4-menu-builder").resolve(outputFileName),
        externalFile = Path.of("899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat")
      )

    assertEquals(ManagedOutputFolderRepair.recommend(health, plugins, directOutput, directOutput), None)
  }

  test("does not recommend a switch when the direct default would still lose") {
    val health =
      healthWithExternalOverride(
        managedFile = Path.of("899-submenus/zz_sc4-menu-builder").resolve(outputFileName),
        externalFile = Path.of("zz_sc4-menu-builder/z_later-user-patch.dat")
      )

    assertEquals(ManagedOutputFolderRepair.recommend(health, plugins, legacyOutput, directOutput), None)
  }

  private def healthWithExternalOverride(managedFile: Path, externalFile: Path): ManagedProjectHealth =
    ManagedProjectHealth(
      state = ManagedProjectHealthState.ExternalOverride,
      issues = Vector(ManagedProjectHealthIssue.ExternalOverride(exportKey(), Vector(managedFile), Vector(externalFile))),
      expectedOutputFiles = Vector(legacyOutput.resolve(outputFileName)),
      managedChangeCount = 1,
      pendingTargetCount = 0
    )

  private def exportKey(): MenuExportTargetKey =
    MenuExportTargetKey.forEntry(
      MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8)),
      Sc4SubmenuProperties.BuildingSubmenus
    )
end ManagedOutputFolderRepairSuite
