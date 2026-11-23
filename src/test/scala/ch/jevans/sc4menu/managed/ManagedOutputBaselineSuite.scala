package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.{DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedOutputBaseline}
import ch.jevans.sc4menu.menu.{
  FloraCycle,
  FloraCycleIndex,
  LocatedSubmenuButton,
  MenuAssignmentIndex,
  MenuButtonExportPlan,
  MenuButtonExportTargetPlan,
  MenuButtonRef,
  MenuEditDraft,
  MenuEntryRef,
  MenuExportBaseState,
  MenuExportGeneratedTargetKey,
  MenuExportPlan,
  MenuExportTargetKey,
  MenuExportTargetPlan,
  PatchTargetReference,
  PatchedItemKind,
  SubmenuButtonDefinition,
  SubmenuPackageFacts,
  SubmenuPackageRole
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}
import java.time.Instant
import scala.jdk.CollectionConverters.*

class ManagedOutputBaselineSuite extends munit.FunSuite:
  test("rebuilds unmanaged assignments without generated output packages") {
    withTempPaths { (plugins, output) =>
      val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
      val sourceFact = patchFact(plugins, plugins.resolve("410-source/source.dat"), 1, "0xAAAA0001")
      val managedFact = patchFact(plugins, output.resolve("managed.dat"), 2, "0xBBBB0002")
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", entry))
        .withDefaultExportSet(outputFileName = "managed.dat")

      val unmanaged =
        ManagedOutputBaseline
          .unmanagedAssignmentIndex(Vector(sourceFact, managedFact), Some(project), output, plugins)
          .getOrElse(fail("expected unmanaged baseline"))

      assertEquals(unmanaged.assignments.map(_.parentId), Vector("0xAAAA0001"))
      assertEquals(unmanaged.assignments.head.patchFile, Path.of("410-source/source.dat"))
    }
  }

  test("does not build a second index when no managed project is loaded") {
    withTempPaths { (plugins, output) =>
      val fact = patchFact(plugins, plugins.resolve("source.dat"), 1, "0xAAAA0001")

      val unmanaged = ManagedOutputBaseline.unmanagedAssignmentIndex(Vector(fact), None, output, plugins)

      assertEquals(unmanaged, None)
    }
  }

  test("reversible chained move output is planned from the unmanaged source baseline") {
    withTempPaths { (plugins, output) =>
      val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
      val sourceFact = patchFact(plugins, plugins.resolve("410-source/source.dat"), 1, "0xAAAA0001")
      val managedFact = patchFact(plugins, output.resolve("managed.dat"), 2, "0xBBBB0002")
      val sourceIndex = MenuAssignmentIndex.fromFacts(Vector(sourceFact))
      val generatedIndex = MenuAssignmentIndex.fromFacts(Vector(managedFact))
      val previous = ManagedMenuProject
        .fromDraft(
          "project",
          MenuEditDraft(sourceIndex).move("0xAAAA0001", "0xBBBB0002", entry),
          "session-old",
          Instant.parse("2026-07-12T12:00:00Z")
        )
        .withDefaultExportSet(outputFileName = "managed.dat")
      val chained = ManagedMenuProject.replaceSessionDraft(
        "project",
        Some(previous),
        MenuEditDraft(generatedIndex).move("0xBBBB0002", "0xCCCC0003", entry),
        "session-current",
        Instant.parse("2026-07-13T12:00:00Z")
      )

      val projection = ManagedOutputPlanProjection.build(
        chained,
        Vector(sourceFact, managedFact),
        output,
        plugins
      )

      assertEquals(projection.entryPlan.targets.size, 1)
      assertEquals(projection.entryPlan.targets.head.baseParents, Vector("0xAAAA0001"))
      assertEquals(projection.entryPlan.targets.head.desiredParents, Vector("0xCCCC0003"))
    }
  }

  test("counter-move retires generated output when its original unmanaged source still exists") {
    withTempPaths { (plugins, output) =>
      val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
      val sourceFact = patchFact(plugins, plugins.resolve("410-source/source.dat"), 1, "0xAAAA0001")
      val managedFact = patchFact(plugins, output.resolve("managed.dat"), 2, "0xBBBB0002")
      val sourceIndex = MenuAssignmentIndex.fromFacts(Vector(sourceFact))
      val generatedIndex = MenuAssignmentIndex.fromFacts(Vector(managedFact))
      val previous = ManagedMenuProject
        .fromDraft(
          "project",
          MenuEditDraft(sourceIndex).move("0xAAAA0001", "0xBBBB0002", entry),
          "session-old",
          Instant.parse("2026-07-12T12:00:00Z")
        )
        .withDefaultExportSet(outputFileName = "managed.dat")
      val counterMove = ManagedMenuProject.replaceSessionDraft(
        "project",
        Some(previous),
        MenuEditDraft(generatedIndex).move("0xBBBB0002", "0xAAAA0001", entry),
        "session-current",
        Instant.parse("2026-07-13T12:00:00Z")
      )
      val displayPlan = MenuExportPlan.fromDraft(
        counterMove.toReversibleDraft(generatedIndex),
        MenuExportBaseState.fromIndex(generatedIndex)
      )

      val projection = ManagedOutputPlanProjection.build(
        project = counterMove,
        submenuFacts = Vector(sourceFact, managedFact),
        outputFolder = output,
        pluginsFolder = plugins,
        displayEntryPlan = Some(displayPlan),
        displayButtonPlan = Some(ch.jevans.sc4menu.menu.MenuButtonExportPlan.Empty)
      )

      assertEquals(projection.entryPlan.targets, Vector.empty)
      assertEquals(projection.explainedRetiredKeys.size, 1)
      assert(!projection.requiresReversibleProvenance)
    }
  }

  test("counter-move recreates a missing managed source while retaining an unrelated Flora cycle") {
    withTempPaths { (plugins, output) =>
      val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
      val historicalSource = patchFact(plugins, plugins.resolve("410-removed/source.dat"), 1, "0xAAAA0001")
      val managedFact = patchFact(plugins, output.resolve("managed.dat"), 2, "0xBBBB0002")
      val historicalIndex = MenuAssignmentIndex.fromFacts(Vector(historicalSource))
      val generatedIndex = MenuAssignmentIndex.fromFacts(Vector(managedFact))
      val previous = ManagedMenuProject
        .fromDraft(
          "project",
          MenuEditDraft(historicalIndex).move("0xAAAA0001", "0xBBBB0002", entry),
          "session-old",
          Instant.parse("2026-07-12T12:00:00Z")
        )
        .withDefaultExportSet(outputFileName = "managed.dat")
      val counterMove = ManagedMenuProject.replaceSessionDraft(
        "project",
        Some(previous),
        MenuEditDraft(generatedIndex).move("0xBBBB0002", "0xAAAA0001", entry),
        "session-current",
        Instant.parse("2026-07-13T12:00:00Z")
      )
      val waterTowerDisplayPlan = MenuExportPlan.fromDraft(
        counterMove.toReversibleDraft(generatedIndex),
        MenuExportBaseState.fromIndex(generatedIndex)
      )
      val floraMembers = (0 until 5).map(index => TgiKey(0x6534284a, 0x33333333, 0x44444440 + index)).toVector
      val floraEntry = MenuEntryRef(
        PatchedItemKind.Flora,
        PatchTargetReference(floraMembers.head.gid, floraMembers.head.iid),
        Some(4)
      )
      val floraTarget = MenuExportTargetPlan(
        key = MenuExportTargetKey.forEntry(floraEntry, Sc4SubmenuProperties.ItemSubmenuParentId),
        baseParents = Vector("0xCCCC0003"),
        desiredParents = Vector("0xCCCC0003"),
        sourcePatchFiles = Vector(output.resolve("managed.dat")),
        baseItemOrder = None,
        orderHints = Vector.empty,
        relationshipTouched = true
      )
      val floraCycleIndex = FloraCycleIndex.fromCycles(Vector(FloraCycle(floraMembers.head, floraMembers)))
      val displayPlan = waterTowerDisplayPlan.copy(targets = waterTowerDisplayPlan.targets :+ floraTarget)

      val projection = ManagedOutputPlanProjection.build(
        project = counterMove,
        submenuFacts = Vector(managedFact),
        outputFolder = output,
        pluginsFolder = plugins,
        displayEntryPlan = Some(displayPlan),
        displayButtonPlan = Some(ch.jevans.sc4menu.menu.MenuButtonExportPlan.Empty),
        floraCycleIndex = Some(floraCycleIndex)
      )
      val generatedKeys = MenuExportGeneratedTargetKey.forManagedOutputPlan(projection.entryPlan, Some(floraCycleIndex))

      assertEquals(
        projection.entryPlan.targets.find(_.key.target.exemplarTgi == entry.targetTgi).map(_.desiredParents),
        Some(Vector("0xAAAA0001"))
      )
      assert(projection.entryPlan.targets.contains(floraTarget))
      assertEquals(generatedKeys.size, 6)
      assertEquals(projection.explainedRetiredKeys, Set.empty)
      assert(projection.requiresReversibleProvenance)
    }
  }

  test("button counter-move and reorder retire only their own output targets") {
    withTempPaths { (plugins, output) =>
      val affected = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x10000001))
      val unrelated = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x10000002))
      val sourceParent = "0xAAAA0001"
      val managedParent = "0xBBBB0002"
      val sourceButton = submenuButton(affected, sourceParent, 5, Path.of("buttons/affected.dat"))
      val unrelatedButton = submenuButton(unrelated, "0xCCCC0003", 7, Path.of("buttons/unrelated.dat"))
      val previous = ManagedMenuProject.fromDraft(
        "project",
        MenuEditDraft(MenuAssignmentIndex.Empty)
          .moveButton(sourceParent, managedParent, affected)
          .reorderButtons(managedParent, Vector(affected), Set(affected), Vector(10)),
        "session-old",
        Instant.parse("2026-07-12T12:00:00Z")
      )
      val counterMove = ManagedMenuProject.replaceSessionDraft(
        "project",
        Some(previous),
        MenuEditDraft(MenuAssignmentIndex.Empty)
          .moveButton(managedParent, sourceParent, affected)
          .reorderButtons(sourceParent, Vector(affected), Set(affected), Vector(5)),
        "session-current",
        Instant.parse("2026-07-13T12:00:00Z")
      )
      val affectedDisplayTarget = MenuButtonExportTargetPlan(
        button = affected,
        targetTgi = affected.entryTgi,
        buttonId = Some("0x10000001"),
        sourceFile = Path.of("buttons/affected.dat"),
        baseParentId = Some(managedParent),
        desiredParentId = Some(sourceParent),
        baseItemOrder = Some(10),
        desiredItemOrder = Some(5),
        relationshipTouched = true,
        orderTouched = true
      )
      val unrelatedDisplayTarget = MenuButtonExportTargetPlan(
        button = unrelated,
        targetTgi = unrelated.entryTgi,
        buttonId = Some("0x10000002"),
        sourceFile = Path.of("buttons/unrelated.dat"),
        baseParentId = Some("0xCCCC0003"),
        desiredParentId = Some("0xCCCC0003"),
        baseItemOrder = Some(7),
        desiredItemOrder = Some(7),
        relationshipTouched = true,
        orderTouched = true
      )

      val projection = ManagedOutputPlanProjection.build(
        project = counterMove,
        submenuFacts = Vector.empty,
        outputFolder = output,
        pluginsFolder = plugins,
        extraButtons = Vector(sourceButton, unrelatedButton),
        displayEntryPlan = Some(MenuExportPlan(Vector.empty, Vector.empty)),
        displayButtonPlan = Some(MenuButtonExportPlan(Vector(affectedDisplayTarget, unrelatedDisplayTarget)))
      )

      assertEquals(projection.buttonPlan.targets, Vector(unrelatedDisplayTarget))
      assertEquals(projection.explainedRetiredKeys.size, 2)
      assert(!projection.requiresReversibleProvenance)
    }
  }

  private def withTempPaths(test: (Path, Path) => Unit): Unit =
    val root = Files.createTempDirectory("sc4-menu-baseline")
    try
      val plugins = root.resolve("Plugins")
      val output = plugins.resolve("899-submenus/zz_sc4-menu-builder")
      Files.createDirectories(output)
      test(plugins, output)
    finally deleteRecursively(root)

  private def patchFact(root: Path, path: Path, cohortIid: Int, parentId: String): SubmenuPackageFacts =
    val relative = root.relativize(path)
    SubmenuPackageFacts(
      packageIndex = DbpfPackageIndex(
        PluginFile(path, relative, PluginFileKind.Dat, PluginFileState.Enabled, 0, 0),
        DbpfIndex(Vector.empty)
      ),
      exemplarSnapshots = Vector(
        ExemplarPropertySnapshot(
          entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, cohortIid),
          isCohort = true,
          parent = TgiKey.DbdfDirectory,
          properties = Map(
            Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector("0x11111111", "0x22222222")),
            Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Multi(Vector(parentId))
          )
        )
      ),
      role = SubmenuPackageRole.ExemplarPatch,
      diagnostics = Vector.empty
    )

  private def submenuButton(
      ref: MenuButtonRef,
      parentId: String,
      itemOrder: Int,
      relativePath: Path
  ): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = ref.entryTgi,
        buttonId = Some(f"0x${ref.entryTgi.iid}%08X"),
        parentId = Some(parentId),
        buttonClass = Some("0x00000001"),
        order = Some(f"0x$itemOrder%08X"),
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      relativePath
    )

  private def deleteRecursively(path: Path): Unit =
    if Files.exists(path) then
      Files
        .walk(path)
        .iterator()
        .asScala
        .toVector
        .sortBy(_.getNameCount)
        .reverse
        .foreach(Files.deleteIfExists)
end ManagedOutputBaselineSuite
