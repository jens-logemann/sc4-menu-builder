package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.menu.{
  LocatedSubmenuButton,
  MenuParentRef,
  MenuParentSource,
  MenuTopology,
  OrphanedMenuEntry,
  SubmenuButtonDefinition,
  SubmenuPackageFacts,
  SubmenuPackageRole
}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class MenuTopologySuite extends munit.FunSuite:
  test("groups buttons by parent and flags orphan parent IDs") {
    val parkChild = located("0x11111111", Hex.u32(TopLevelMenuIds.Park), "park.dat")
    val orphan = located("0x22222222", "0xDEADBEEF", "orphan.dat")
    val parents = Vector(MenuParentRef(Hex.u32(TopLevelMenuIds.Park), "Park", MenuParentSource.TopLevel, None))

    val topology = MenuTopology(
      buttons = Vector(parkChild, orphan),
      childrenByParentId = Map(
        parkChild.parentId.get -> Vector(parkChild),
        orphan.parentId.get -> Vector(orphan)
      ),
      duplicateButtonIds = Map.empty,
      orphanEntries = Vector(OrphanedMenuEntry(orphan, "0xDEADBEEF", parents)),
      availableParents = parents
    )

    assertEquals(topology.childrenOf(Hex.u32(TopLevelMenuIds.Park)), Vector(parkChild))
    assertEquals(topology.orphanButtons, Vector(orphan))
    assertEquals(topology.orphanEntries.head.missingParentId, "0xDEADBEEF")
  }

  test("uses latest DBPF override for visible tree buttons while retaining duplicate diagnostics") {
    val parent = Hex.u32(TopLevelMenuIds.Rail)
    val buttonId = "0x35380C75"
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x35380c75)
    val earlyPath = "150-mods/memo.submenus-dll.2.1.0.sc4pac/submenus/rail/passenger-rail-submenu.dat"
    val latePath = "899-submenus/sebamarynissen.sc4-submenu-collection/buttons/passenger-rail_0x35380c75.dat"

    val topology = MenuTopology.fromFacts(
      Vector(
        fact(earlyPath, buttonTgi, buttonId, parent),
        fact(latePath, buttonTgi, buttonId, parent)
      )
    )

    assertEquals(topology.childrenOf(parent).map(_.relativePath.toString), Vector(latePath))
    assertEquals(topology.buttons.map(_.relativePath.toString), Vector(latePath))
    assertEquals(topology.duplicateButtonIds(buttonId).map(_.relativePath.toString), Vector(earlyPath, latePath))
  }

  test("orders submenu tree children by Item Order before path") {
    val parent = Hex.u32(TopLevelMenuIds.Park)
    val topology = MenuTopology.fromFacts(
      Vector(
        fact("z-late.dat", TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x00000030), "0x00000030", parent, itemOrder = Some(0x30)),
        fact("a-early.dat", TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x00000010), "0x00000010", parent, itemOrder = Some(0x10)),
        fact("m-middle.dat", TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x00000020), "0x00000020", parent, itemOrder = Some(0x20))
      )
    )

    assertEquals(topology.childrenOf(parent).flatMap(_.id), Vector("0x00000010", "0x00000020", "0x00000030"))
  }

  test("applies Exemplar Patch parent and order overrides to submenu buttons") {
    val sourceParent = Hex.u32(TopLevelMenuIds.Park)
    val patchedParent = "0xBBBB0002"
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x10000001)
    val topology = MenuTopology.fromFacts(
      Vector(
        fact("button.dat", buttonTgi, "0x10000001", sourceParent, itemOrder = Some(0)),
        patchFact(
          "zz-generated.dat",
          buttonTgi,
          Map(
            Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector(Hex.u32(buttonTgi.gid), Hex.u32(buttonTgi.iid))),
            Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(patchedParent),
            Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
            Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single(Hex.u32(-95))
          )
        )
      )
    )

    assertEquals(topology.childrenOf(sourceParent), Vector.empty)
    assertEquals(topology.childrenOf(patchedParent).flatMap(_.id), Vector("0x10000001"))
    assertEquals(topology.childrenOf(patchedParent).head.definition.itemOrderValue, Some(-95))
  }

  test("applies submenu button patches in SC4 load order instead of caller order") {
    val sourceParent = Hex.u32(TopLevelMenuIds.Park)
    val generatedParent = "0x10423A6D"
    val laterParent = "0xAE352D86"
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0xae352d86)
    val topology = MenuTopology.fromFacts(
      Vector(
        fact(
          "899-submenus/sebamarynissen.sc4-submenu-collection/buttons/button-simfox.dat",
          buttonTgi,
          "0xAE352D86",
          sourceParent,
          itemOrder = Some(0)
        ),
        patchFact(
          "899-submenus/z_Synthetic Submenus/patches/button-simfox.dat",
          buttonTgi,
          Map(
            Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector(Hex.u32(buttonTgi.gid), Hex.u32(buttonTgi.iid))),
            Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(laterParent),
            Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
            Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single(Hex.u32(20))
          )
        ),
        patchFact(
          "899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
          buttonTgi,
          Map(
            Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector(Hex.u32(buttonTgi.gid), Hex.u32(buttonTgi.iid))),
            Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(generatedParent),
            Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
            Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single(Hex.u32(10))
          )
        )
      )
    )

    assertEquals(topology.childrenOf(generatedParent), Vector.empty)
    assertEquals(topology.childrenOf(laterParent).flatMap(_.id), Vector("0xAE352D86"))
    assertEquals(topology.childrenOf(laterParent).head.definition.itemOrderValue, Some(20))
  }

  private def located(id: String, parent: String, path: String): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0, 0),
        buttonId = Some(id),
        parentId = Some(parent),
        buttonClass = Some("0x00000001"),
        order = None,
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of(path)
    )

  private def fact(
      path: String,
      tgi: TgiKey,
      buttonId: String,
      parentId: String,
      itemOrder: Option[Int] = None
  ): SubmenuPackageFacts =
    SubmenuPackageFacts(
      packageIndex = DbpfPackageIndex(
        PluginFile(Path.of("/plugins").resolve(path), Path.of(path), PluginFileKind.Dat, PluginFileState.Enabled, 1, 1),
        DbpfIndex(Vector.empty)
      ),
      exemplarSnapshots = Vector(
        ExemplarPropertySnapshot(
          entryTgi = tgi,
          isCohort = false,
          parent = TgiKey.DbdfDirectory,
          properties = Map(
            Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog)),
            Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
            Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single(buttonId),
            Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(parentId)
          ) ++ itemOrder.map(value => Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single(Hex.u32(value)))
        )
      ),
      role = SubmenuPackageRole.SubmenuButton,
      diagnostics = Vector.empty
    )

  private def patchFact(
      path: String,
      targetTgi: TgiKey,
      properties: Map[Int, DbpfPropertyValue]
  ): SubmenuPackageFacts =
    SubmenuPackageFacts(
      packageIndex = DbpfPackageIndex(
        PluginFile(Path.of("/plugins").resolve(path), Path.of(path), PluginFileKind.Dat, PluginFileState.Enabled, 1, 1),
        DbpfIndex(Vector.empty)
      ),
      exemplarSnapshots = Vector(
        ExemplarPropertySnapshot(
          entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, targetTgi.iid),
          isCohort = true,
          parent = TgiKey.DbdfDirectory,
          properties = properties
        )
      ),
      role = SubmenuPackageRole.ExemplarPatch,
      diagnostics = Vector.empty
    )
