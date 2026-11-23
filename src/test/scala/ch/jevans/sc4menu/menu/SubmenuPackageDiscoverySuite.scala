package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.menu.{PatchedItemKind, SubmenuDefinitions, SubmenuPackageDiscovery}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class SubmenuPackageDiscoverySuite extends munit.FunSuite:
  test("detects Misc Catalog submenu button from DLL button properties") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = submenuButtonProperties()
    )

    assert(SubmenuPackageDiscovery.isSubmenuButton(snapshot))
  }

  test("ignores class-zero submenu essentials placeholder") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x6e967dff),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = submenuButtonProperties(
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000000")
      )
    )

    assert(!SubmenuPackageDiscovery.isSubmenuButton(snapshot))
  }

  test("detects patch cohort by group and patch targets") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      isCohort = true,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector("0x00000001", "0x00000002"))
      )
    )

    assert(SubmenuPackageDiscovery.isPatchCohort(snapshot))
    val patch = SubmenuDefinitions.patchCohort(snapshot).get
    assertEquals(patch.targetPairs, Vector("0x00000001" -> "0x00000002"))
  }

  test("classifies building and flora patch assignment styles") {
    val buildingPatch = SubmenuDefinitions.patchCohort(
      ExemplarPropertySnapshot(
        entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
        isCohort = true,
        parent = TgiKey.DbdfDirectory,
        properties = Map(
          Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector("0x00000001", "0x00000002")),
          Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector("0x0825D627"))
        )
      )
    ).get

    val floraPatch = SubmenuDefinitions.patchCohort(
      ExemplarPropertySnapshot(
        entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 2),
        isCohort = true,
        parent = TgiKey.DbdfDirectory,
        properties = Map(
          Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector("0x00000003", "0x00000004")),
          Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x0825D627"),
          Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000004")
        )
      )
    ).get

    assertEquals(buildingPatch.assignments.map(_.itemKind), Vector(PatchedItemKind.Building))
    assertEquals(buildingPatch.assignments.head.buttonClass, Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id))
    assertEquals(floraPatch.assignments.map(_.itemKind), Vector(PatchedItemKind.Flora))
    assertEquals(floraPatch.assignments.head.buttonClass, Some(ItemButtonClass.FloraItemInSubmenu.id))
  }

  test("keeps button DAT composition beyond the exemplar") {
    val button = SubmenuDefinitions.button(
      ExemplarPropertySnapshot(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = submenuButtonProperties()
      )
    ).get
    val png = DbpfEntryRef(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 1), ResourceKind.PngImage, "icon")
    val ltext = DbpfEntryRef(TgiKey(TgiKey.LTextType, 0x123006aa, 1), ResourceKind.LText, "name")
    val packageIndex = DbpfPackageIndex(
      PluginFile(Path.of("button.dat"), Path.of("button.dat"), PluginFileKind.Dat, PluginFileState.Enabled, 0, 0),
      DbpfIndex(Vector(DbpfEntryRef(button.entryTgi, ResourceKind.Exemplar, "button"), ltext, png))
    )

    val composition = SubmenuDefinitions.buttonDatComposition(packageIndex, Vector(button)).get

    assert(composition.isCompleteButtonPackage)
    assertEquals(composition.ltexts, Vector(ltext))
    assertEquals(composition.pngImages, Vector(png))
  }

  test("decodes submenu button LText keys as full TGIs") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 0x0825d627),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("1"),
        Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x0825D627"),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x00000003"),
        Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(
          Vector("0x2026960B", "0x123007BB", "0x0825D627")
        ),
        Sc4SubmenuProperties.ItemDescriptionKey -> DbpfPropertyValue.Multi(
          Vector("0x2026960B", "0x123006AA", "0x0825D627")
        )
      )
    )

    val button = SubmenuDefinitions.button(snapshot).get

    assertEquals(button.nameKey, Some(TgiKey(TgiKey.LTextType, 0x123007bb, 0x0825d627)))
    assertEquals(button.descriptionKey, Some(TgiKey(TgiKey.LTextType, 0x123006aa, 0x0825d627)))
  }

  private def submenuButtonProperties(overrides: (Int, DbpfPropertyValue)*): Map[Int, DbpfPropertyValue] =
    Map(
      Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
      Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
      Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x11111111"),
      Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x00000003")
    ) ++ overrides
