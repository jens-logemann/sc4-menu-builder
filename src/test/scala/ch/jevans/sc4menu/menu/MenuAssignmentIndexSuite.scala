package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.testing.LocalTestPaths

import ch.jevans.sc4menu.dbpf.{DbpfIndex, DbpfPackageIndex, DbpfPackageIndexer, DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, SubmenuPackageDiscovery, SubmenuPackageFacts, SubmenuPackageRole}
import ch.jevans.sc4menu.model.{ExemplarTypes, ItemButtonClass, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}

class MenuAssignmentIndexSuite extends munit.FunSuite:
  test("groups patch target assignments by submenu parent id") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      isCohort = true,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(
          Vector("0x11111111", "0x22222222", "0x33333333", "0x44444444")
        ),
        Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector("0x0825D627"))
      )
    )
    val fact = SubmenuPackageFacts(
      packageIndex = DbpfPackageIndex(
        PluginFile(Path.of("patch.dat"), Path.of("patch.dat"), PluginFileKind.Dat, PluginFileState.Enabled, 0, 0),
        DbpfIndex(Vector.empty)
      ),
      exemplarSnapshots = Vector(snapshot),
      role = SubmenuPackageRole.ExemplarPatch,
      diagnostics = Vector.empty
    )

    val index = MenuAssignmentIndex.fromFacts(Vector(fact))

    assertEquals(index.assignmentCount("0x0825D627"), 2)
    assertEquals(index.assignmentsForParent("0x0825D627").map(_.targetTgi.instanceHex), Vector("0x22222222", "0x44444444"))
    assertEquals(index.invalidAssignments, Vector.empty)
  }

  test("records patch target source order for display tie breaking") {
    val snapshot = ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      isCohort = true,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(
          Vector("0xE83E0437", "0xAF447720", "0xE83E0437", "0xAF447730")
        ),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x9DFA56BB"),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000004")
      )
    )
    val fact = SubmenuPackageFacts(
      packageIndex = DbpfPackageIndex(
        PluginFile(Path.of("girafe.alders.dat"), Path.of("girafe.alders.dat"), PluginFileKind.Dat, PluginFileState.Enabled, 0, 0),
        DbpfIndex(Vector.empty)
      ),
      exemplarSnapshots = Vector(snapshot),
      role = SubmenuPackageRole.ExemplarPatch,
      diagnostics = Vector.empty
    )

    val assignments = MenuAssignmentIndex.fromFacts(Vector(fact)).assignmentsForParent("0x9DFA56BB")

    assertEquals(assignments.map(_.targetTgi.instanceHex), Vector("0xAF447720", "0xAF447730"))
    assertEquals(assignments.map(_.sourceOrder.targetOrdinal), Vector(0, 1))
  }

  test("keeps the later patch property assignment for the same target") {
    val target = Vector("0xE83E0437", "0x5F83000B")
    val earlier = patchFact(
      path = "899-submenus/sebamarynissen.sc4-submenu-collection/patches/simfox.treepack-vol02.dat",
      cohortIid = 0x4e31ca8d,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x9DFA56BB"),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000004")
      )
    )
    val later = patchFact(
      path = "899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat",
      cohortIid = 0x7ccdc6c5,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0xAE352D86"),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000004")
      )
    )

    val index = MenuAssignmentIndex.fromFacts(Vector(earlier, later))

    assertEquals(index.assignmentsForParent("0x9DFA56BB"), Vector.empty)
    assertEquals(index.assignmentsForParent("0xAE352D86").map(_.targetTgi.instanceHex), Vector("0x5F83000B"))
    assertEquals(index.overriddenAssignments.map(_.parentId), Vector("0x9DFA56BB"))
  }

  test("uses SC4 load order instead of caller order for same-target patch precedence") {
    val target = Vector("0xE83E0437", "0x5F83000B")
    val seba = patchFact(
      path = "899-submenus/sebamarynissen.sc4-submenu-collection/patches/simfox.treepack-vol02.dat",
      cohortIid = 0x4e31ca8d,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x9DFA56BB"),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000004")
      )
    )
    val generated = patchFact(
      path = "899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
      cohortIid = 0xab2a4b67,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x10423A6D"),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000004")
      )
    )
    val synthetic = patchFact(
      path = "899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat",
      cohortIid = 0x7ccdc6c5,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0xAE352D86"),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000004")
      )
    )

    val index = MenuAssignmentIndex.fromFacts(Vector(seba, synthetic, generated))

    assertEquals(index.assignmentsForParent("0x10423A6D"), Vector.empty)
    assertEquals(index.assignmentsForParent("0xAE352D86").map(_.targetTgi.instanceHex), Vector("0x5F83000B"))
    assertEquals(index.overriddenAssignments.map(_.parentId), Vector("0x9DFA56BB", "0x10423A6D"))
  }

  test("keeps every parent value from the winning multi-value patch property") {
    val target = Vector("0x11111111", "0x22222222")
    val earlier = patchFact(
      path = "a.dat",
      cohortIid = 1,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector("0xAAAAAAAA"))
      )
    )
    val later = patchFact(
      path = "z.dat",
      cohortIid = 2,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector("0xBBBBBBBB", "0xCCCCCCCC"))
      )
    )

    val index = MenuAssignmentIndex.fromFacts(Vector(earlier, later))

    assertEquals(index.assignmentCount("0xAAAAAAAA"), 0)
    assertEquals(index.assignmentCount("0xBBBBBBBB"), 1)
    assertEquals(index.assignmentCount("0xCCCCCCCC"), 1)
    assertEquals(index.overriddenAssignments.map(_.parentId), Vector("0xAAAAAAAA"))
  }

  test("keeps the later item order patch for the same target") {
    val target = Vector("0xE83E0437", "0xAF448900")
    val earlier = patchFact(
      path = "a.dat",
      cohortIid = 1,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single("0xFFFFFFA0")
      )
    )
    val later = patchFact(
      path = "z.dat",
      cohortIid = 2,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single("0xFFFFFFD0")
      )
    )

    val index = MenuAssignmentIndex.fromFacts(Vector(earlier, later))

    assertEquals(index.orderPatches.map(_.order), Vector(-48))
    assertEquals(index.orderPatches.map(_.targetTgi.instanceHex), Vector("0xAF448900"))
    assertEquals(index.overriddenOrderPatches.map(_.order), Vector(-96))
    assertEquals(index.itemOrderFor(TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)), Some(-48))
  }

  test("does not expose submenu button parent patches as entry assignments") {
    val target = Vector("0x12345678", "0x87654321")
    val patch = patchFact(
      path = "zz_sc4-menu-builder/sc4-menu-builder-patches.dat",
      cohortIid = 0x8f4c6a21,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(target),
        Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0xAAAAAAAA"),
        Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001")
      )
    )

    val index = MenuAssignmentIndex.fromFacts(Vector(patch))

    assertEquals(index.assignments, Vector.empty)
    assertEquals(index.overriddenAssignments, Vector.empty)
    assertEquals(index.invalidAssignments, Vector.empty)
  }

  test("does not expose submenu button item order patches as entry order patches") {
    val button = submenuButtonFact("buttons/button.dat", groupId = 0x12345678, instanceId = 0x87654321)
    val buttonOrder = patchFact(
      path = "zz_sc4-menu-builder/button-order.dat",
      cohortIid = 0x8f4c6a22,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector("0x12345678", "0x87654321")),
        Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single("0xFFFF1100")
      )
    )
    val entryOrder = patchFact(
      path = "zz_sc4-menu-builder/entry-order.dat",
      cohortIid = 0x8f4c6a23,
      properties = Map(
        Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector("0x12345678", "0x11111111")),
        Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single("0xFFFF2200")
      )
    )

    val index = MenuAssignmentIndex.fromFacts(Vector(buttonOrder, entryOrder, button))

    assertEquals(index.orderPatches.map(_.targetTgi.instanceHex), Vector("0x11111111"))
    assertEquals(index.itemOrderFor(TgiKey(TgiKey.ExemplarType, 0x12345678, 0x87654321)), None)
    assertEquals(index.itemOrderFor(TgiKey(TgiKey.ExemplarType, 0x12345678, 0x11111111)), Some(-56832))
  }

  test("uses the later Flora submenu patch from explicitly supplied sample files") {
    LocalTestPaths.floraPatchSamples match
      case None => println("Skipping optional Flora patch samples; configure SC4_TEST_FLORA_PATCH_SAMPLES.")
      case Some(plugins) =>
        val earlier = plugins.resolve("original.dat")
        val later = plugins.resolve("replacement.dat")
        assert(Files.isRegularFile(earlier) && Files.isRegularFile(later),
          "Configured Flora patch samples require original.dat and replacement.dat.")
        val packages = DbpfPackageIndexer().index(
          Vector(pluginFile(plugins, earlier), pluginFile(plugins, later)), includeDisabled = true
        ).packages
        val facts = packages.map(SubmenuPackageDiscovery.discover)
        val index = MenuAssignmentIndex.fromFacts(facts)
        val target = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5f83000b)

        assert(index.assignmentsForParent("0xAE352D86").exists(_.targetTgi == target))
        assert(!index.assignmentsForParent("0x9DFA56BB").exists(_.targetTgi == target))
        assert(index.overriddenAssignments.exists(assignment =>
          assignment.parentId == "0x9DFA56BB" && assignment.targetTgi == target
        ))
  }

  private def patchFact(
      path: String,
      cohortIid: Int,
      properties: Map[Int, DbpfPropertyValue]
  ): SubmenuPackageFacts =
    SubmenuPackageFacts(
      packageIndex = DbpfPackageIndex(
        PluginFile(Path.of(path), Path.of(path), PluginFileKind.Dat, PluginFileState.Enabled, 0, 0),
        DbpfIndex(Vector.empty)
      ),
      exemplarSnapshots = Vector(
        ExemplarPropertySnapshot(
          entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, cohortIid),
          isCohort = true,
          parent = TgiKey.DbdfDirectory,
          properties = properties
        )
      ),
      role = SubmenuPackageRole.ExemplarPatch,
      diagnostics = Vector.empty
    )

  private def submenuButtonFact(path: String, groupId: Int, instanceId: Int): SubmenuPackageFacts =
    SubmenuPackageFacts(
      packageIndex = DbpfPackageIndex(
        PluginFile(Path.of(path), Path.of(path), PluginFileKind.Dat, PluginFileState.Enabled, 0, 0),
        DbpfIndex(Vector.empty)
      ),
      exemplarSnapshots = Vector(
        ExemplarPropertySnapshot(
          entryTgi = TgiKey(TgiKey.ExemplarType, groupId, instanceId),
          isCohort = false,
          parent = TgiKey.DbdfDirectory,
          properties = Map(
            Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(f"0x${ExemplarTypes.MiscCatalog}%08X"),
            Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single(f"0x${ItemButtonClass.SubmenuButton.id}%08X"),
            Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x87654321"),
            Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0xAAAAAAAA")
          )
        )
      ),
      role = SubmenuPackageRole.SubmenuButton,
      diagnostics = Vector.empty
    )

  private def pluginFile(root: Path, path: Path): PluginFile =
    PluginFile(
      path = path,
      relativePath = root.relativize(path),
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = Files.size(path),
      modifiedMillis = Files.getLastModifiedTime(path).toMillis
    )
end MenuAssignmentIndexSuite
