package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.testing.SyntheticPng

import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfIndexReader, DbpfPackageIndex, DbpfPackageWriter, TgiIndex, TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.dbpf.{DbpfLTextResource, DbpfWritableEntry}
import ch.jevans.sc4menu.managed.{
  ManagedDisplayResourceEdits,
  ManagedExportSet,
  ManagedMenuChange,
  ManagedMenuOperation,
  ManagedMenuProject,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState,
  ManagedProjectLoad,
  ManagedProjectRepair,
  ManagedProjectStore,
  ManagedResourceOutputKey
}
import ch.jevans.sc4menu.menu.{
  FloraCycle,
  FloraCycleIndex,
  GeneratedEntryAlias,
  GeneratedEntryAliasSpec,
  GeneratedMenuButton,
  GeneratedMenuButtonReservations,
  GeneratedMenuButtonSpec,
  LocatedSubmenuButton,
  MenuAssignmentIndex,
  MenuButtonExportPlan,
  MenuButtonRef,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryOrderPatch,
  MenuEntryRef,
  MenuExportGeneratedTargetKey,
  MenuExportPlan,
  MenuTopology,
  SubmenuButtonDefinition,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Hex, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.{GeneratedAliasHealthLookup, GeneratedAliasHealthLookupSource}

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Path}
import javax.imageio.ImageIO
import scala.jdk.CollectionConverters.*

class ManagedProjectHealthSuite extends munit.FunSuite:
  test("reports current when managed intent is satisfied by the generated output") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      val output = createOutput(paths, "managed.dat")
      val base = assignmentIndex(
        assignments = Vector(assignment("0xAAAA0001", entry, paths.relativeOutput("managed.dat")))
      )
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(output.getFileName.toString, "managed.dat")
      assertEquals(health.state, ManagedProjectHealthState.Current)
      assertEquals(health.issues, Vector.empty)
      assertEquals(health.pendingTargetCount, 0)
    }
  }

  test("reports missing generated output before the first DBPF write") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      assertEquals(health.state, ManagedProjectHealthState.OutputMissing)
      assert(health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.MissingOutput]))
    }
  }

  test("reports stale generated output when pending targets remain and output exists") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "managed.dat")
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.StaleOutput(1)))
    }
  }

  test("preview-only health reports stale pending output without deep output scans") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "managed.dat")
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health =
        ManagedProjectHealth.evaluatePreviewOnly(
          Some(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(paths.outputFolder), existed = true, Vector.empty)),
          plan,
          paths.outputFolder
        )

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.StaleOutput(1)))
      assertEquals(health.pendingTargetCount, 1)
    }
  }

  test("preview-only health skips generated-output extra-target inspection") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "managed.dat")
      val generated = assignment("0xAAAA0001", entry, paths.relativeOutput("managed.dat"))
      val base = assignmentIndex(assignments = Vector(generated))
      val project = ManagedMenuProject.empty("project").withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val previewHealth =
        ManagedProjectHealth.evaluatePreviewOnly(
          Some(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(paths.outputFolder), existed = true, Vector.empty)),
          plan,
          paths.outputFolder
        )
      val deepHealth = evaluate(project, paths, base, plan)

      assert(!previewHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
      assert(deepHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
    }
  }

  test("reports external override when a later patch supersedes generated output") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "managed.dat")
      val generated = assignment("0xAAAA0001", entry, paths.relativeOutput("managed.dat"))
      val external = assignment("0xBBBB0002", entry, Path.of("999-other/override.dat"))
      val base = MenuAssignmentIndex(
        assignments = Vector(external),
        invalidAssignments = Vector.empty,
        overriddenAssignments = Vector(generated)
      )
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(health.state, ManagedProjectHealthState.ExternalOverride)
      assert(health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExternalOverride]))
    }
  }

  test("reports external override when a later patch supersedes generated item order output") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "managed.dat")
      val generated = orderPatch(entry, paths.relativeOutput("managed.dat"))
      val external = orderPatch(entry, Path.of("999-other/order-override.dat"))
      val base = MenuAssignmentIndex(
        assignments = Vector(assignment("0xAAAA0001", entry, Path.of("source/relationship.dat"))),
        invalidAssignments = Vector.empty,
        orderPatches = Vector(external),
        overriddenOrderPatches = Vector(generated)
      )
      val project = ManagedMenuProject
        .fromDraft(
          "project",
          MenuEditDraft(base).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96))
        )
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(health.state, ManagedProjectHealthState.ExternalOverride)
      assert(health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExternalOrderOverride]))
    }
  }

  test("reports conflicts between non-default export sets that target the same patch key") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "share-a.dat")
      createOutput(paths, "share-b.dat")
      val project = ManagedMenuProject(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        projectId = "project",
        changes = Vector(
          ManagedMenuChange("first", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry))
        ),
        exportSets = Vector(
          ManagedExportSet("share-a", "Share A", "share-a.dat", Vector("first")),
          ManagedExportSet("share-b", "Share B", "share-b.dat", Vector("first"))
        )
      )
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      assertEquals(health.state, ManagedProjectHealthState.ExportSetConflict)
      assert(health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExportSetConflict]))
    }
  }

  test("reports orphaned managed entry intents as attention work, not exportable output") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      val button = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x0A0B0C0D))
      val project = ManagedMenuProject(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        projectId = "project",
        changes = Vector(
          ManagedMenuChange("orphan", ManagedMenuOperation.OrphanAssignment("0x0A0B0C0D", entry, button))
        ),
        exportSets = Vector.empty
      )
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      assertEquals(plan.targets, Vector.empty)
      assertEquals(health.pendingTargetCount, 0)
      assertEquals(health.state, ManagedProjectHealthState.NeedsAttention)
      assertEquals(health.issues.collect { case ManagedProjectHealthIssue.OrphanedManagedEntries(count) => count }, Vector(1))
    }
  }

  test("ignores disabled export sets after conflict repair") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "share-a.dat")
      createOutput(paths, "share-b.dat")
      val project = ManagedMenuProject(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        projectId = "project",
        changes = Vector(
          ManagedMenuChange("first", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry))
        ),
        exportSets = Vector(
          ManagedExportSet("share-a", "Share A", "share-a.dat", Vector("first")),
          ManagedExportSet("share-b", "Share B", "share-b.dat", Vector("first"))
        )
      )
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))
      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)
      val repaired = ManagedProjectRepair.disableConflictingExportSets(project, health).project

      val nextHealth =
        evaluate(
          repaired,
          paths,
          MenuAssignmentIndex.Empty,
          MenuExportPlan.fromDraft(repaired.toDraft(MenuAssignmentIndex.Empty))
        )

      assert(!nextHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExportSetConflict]))
    }
  }

  test("sanitizes managed output filenames to the configured output folder") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      val change = ManagedMenuChange("first", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry))
      val project = ManagedMenuProject(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        projectId = "project",
        changes = Vector(change),
        exportSets = Vector(
          ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "../evil.dat", Vector("first"))
        )
      )
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      val missing = health.issues.collect { case ManagedProjectHealthIssue.MissingOutput(path) => path }
      assertEquals(missing, Vector(paths.outputFolder.resolve("evil.dat").toAbsolutePath.normalize()))
    }
  }

  test("ignores blank managed output filenames instead of failing health evaluation") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      val change = ManagedMenuChange("first", ManagedMenuOperation.AddAssignment("0xAAAA0001", entry))
      val project = ManagedMenuProject(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        projectId = "project",
        changes = Vector(change),
        exportSets = Vector(
          ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "   ", Vector("first"))
        )
      )
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      assertEquals(health.expectedOutputFiles, Vector.empty)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.MissingOutput]))
      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
    }
  }

  test("does not inspect external overrides by file name alone") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "managed.dat")
      val generatedWithAmbiguousPath = assignment("0xAAAA0001", entry, Path.of("managed.dat"))
      val externalWithSameFileName = assignment("0xAAAA0001", entry, Path.of("999-other/managed.dat"))
      val base = MenuAssignmentIndex(
        assignments = Vector(externalWithSameFileName),
        invalidAssignments = Vector.empty,
        overriddenAssignments = Vector(generatedWithAmbiguousPath)
      )
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(health.state, ManagedProjectHealthState.Current)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExternalOverride]))
    }
  }

  test("reports stale output when generated assignments are no longer tracked") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "managed.dat")
      val generated = assignment("0xAAAA0001", entry, paths.relativeOutput("managed.dat"))
      val base = assignmentIndex(Vector(generated))
      val project = ManagedMenuProject.empty("project").withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.canRebuildOutput)
      assert(health.issues.contains(ManagedProjectHealthIssue.ExtraOutputTargets(1)))
    }
  }

  test("reports extra generated targets when some managed changes remain") {
    withTempPaths { paths =>
      val tracked = buildingEntry()
      val stale = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444)
      createOutput(paths, "managed.dat")
      val base = assignmentIndex(
        Vector(
          assignment("0xAAAA0001", tracked, paths.relativeOutput("managed.dat")),
          assignment("0xBBBB0002", stale, paths.relativeOutput("managed.dat"))
        )
      )
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", tracked))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.ExtraOutputTargets(1)))
    }
  }

  test("active draft retirement is stale work while unrelated generated targets remain Health residue") {
    withTempPaths { paths =>
      val moving = buildingEntry()
      val unrelated = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444)
      createOutput(paths, "managed.dat")
      val generatedMoving = assignment("0xAAAA0001", moving, paths.relativeOutput("managed.dat"))
      val generatedUnrelated = assignment("0xCCCC0003", unrelated, paths.relativeOutput("managed.dat"))
      val base = assignmentIndex(Vector(generatedMoving, generatedUnrelated))
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", moving))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val displayPlan = MenuExportPlan.fromDraft(MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", moving))
      val explainedMovingKey = MenuExportGeneratedTargetKey.forAssignment(generatedMoving)

      val health = evaluate(
        project,
        paths,
        base,
        displayPlan,
        managedOutputPlan = Some(MenuExportPlan(Vector.empty, Vector.empty)),
        explainedRetiredKeys = Set(explainedMovingKey)
      )

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.StaleOutput(1)))
      assert(health.issues.contains(ManagedProjectHealthIssue.ExtraOutputTargets(1)))
    }
  }

  test("does not report generated Flora cycle members as extra output targets") {
    withTempPaths { paths =>
      val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
      val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448901)
      val entry = MenuEntryRef(
        PatchedItemKind.Flora,
        PatchTargetReference(root.gid, root.iid),
        Some(ItemButtonClass.FloraItemInSubmenu.id)
      )
      val memberEntry = entry.copy(target = PatchTargetReference(member.gid, member.iid))
      createOutput(paths, "managed.dat")
      val base = assignmentIndex(
        Vector(
          assignment("0xAE352D86", entry, paths.relativeOutput("managed.dat")),
          assignment("0xAE352D86", memberEntry, paths.relativeOutput("managed.dat"))
        )
      )
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAE352D86", entry))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))
      val cycleIndex = FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, member))))

      val health = evaluate(project, paths, base, plan, Some(cycleIndex))

      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(health.state, ManagedProjectHealthState.Current)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
    }
  }

  test("matches managed Flora intent without explicit button class to generated output") {
    withTempPaths { paths =>
      val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
      val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448901)
      val managedEntry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(root.gid, root.iid), None)
      val writtenEntry = managedEntry.copy(buttonClass = Some(ItemButtonClass.FloraItemInSubmenu.id))
      val writtenMemberEntry = writtenEntry.copy(target = PatchTargetReference(member.gid, member.iid))
      createOutput(paths, "managed.dat")
      val base = assignmentIndex(
        Vector(
          assignment("0xAE352D86", writtenEntry, paths.relativeOutput("managed.dat")),
          assignment("0xAE352D86", writtenMemberEntry, paths.relativeOutput("managed.dat"))
        )
      )
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAE352D86", managedEntry))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))
      val cycleIndex = FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, member))))

      val health = evaluate(project, paths, base, plan, Some(cycleIndex))

      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(plan.targets.head.key.buttonClass, Some(ItemButtonClass.FloraItemInSubmenu.id))
      assertEquals(health.state, ManagedProjectHealthState.Current)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
    }
  }

  test("reports generated order patches that are outside the current managed output plan") {
    withTempPaths { paths =>
      val tracked = buildingEntry()
      val stale = menuEntry(PatchedItemKind.Building, 0x33333333, 0x44444444)
      createOutput(paths, "managed.dat")
      val base = assignmentIndex(
        assignments = Vector(assignment("0xAAAA0001", tracked, paths.relativeOutput("managed.dat"))),
        orderPatches = Vector(orderPatch(stale, paths.relativeOutput("managed.dat")))
      )
      val project = ManagedMenuProject
        .fromDraft("project", MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", tracked))
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.ExtraOutputTargets(1)))
    }
  }

  test("does not report generated submenu button reorder patches as extra output targets") {
    withTempPaths { paths =>
      val parentId = "0xAAAA0001"
      val first = submenuButton(0x10000001, "0x10000001", parentId, Some(-96))
      val second = submenuButton(0x10000002, "0x10000002", parentId, Some(-95))
      val firstRef = MenuButtonRef.from(first)
      val secondRef = MenuButtonRef.from(second)
      createOutput(paths, "managed.dat")
      val generatedOutput = paths.relativeOutput("managed.dat")
      val base =
        assignmentIndex(
          assignments = Vector.empty,
          orderPatches = Vector(
            buttonOrderPatch(firstRef, -96, generatedOutput),
            buttonOrderPatch(secondRef, -95, generatedOutput)
          )
        )
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
        .reorderButtons(parentId, Vector(firstRef, secondRef), Set(firstRef, secondRef), Vector(-96, -95))
      val project = ManagedMenuProject.fromDraft("project", draft).withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))
      val buttonPlan = MenuButtonExportPlan.fromDraft(buttonTopology(Vector(first, second)), project.toDraft(base))

      val health = evaluate(project, paths, base, plan, buttonPlan = buttonPlan)

      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(buttonPlan.changedTargets, Vector.empty)
      assertEquals(health.state, ManagedProjectHealthState.Current)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
      assertEquals(health.pendingTargetCount, 0)
    }
  }

  test("does not report generated submenu button move and order patches as extra output targets") {
    withTempPaths { paths =>
      val sourceParentId = "0xAAAA0001"
      val targetParentId = "0xBBBB0002"
      val moved = submenuButton(0x10000001, "0x10000001", targetParentId, Some(-95))
      val movedRef = MenuButtonRef.from(moved)
      createOutput(paths, "managed.dat")
      val generatedOutput = paths.relativeOutput("managed.dat")
      val base =
        assignmentIndex(
          assignments = Vector(buttonAssignment(targetParentId, movedRef, generatedOutput)),
          orderPatches = Vector(buttonOrderPatch(movedRef, -95, generatedOutput))
        )
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
        .moveButton(sourceParentId, targetParentId, movedRef)
        .reorderButtons(targetParentId, Vector(movedRef), Set(movedRef), Vector(-95))
      val project = ManagedMenuProject.fromDraft("project", draft).withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))
      val buttonPlan = MenuButtonExportPlan.fromDraft(buttonTopology(Vector(moved)), project.toDraft(base))

      val health = evaluate(project, paths, base, plan, buttonPlan = buttonPlan)

      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(buttonPlan.changedTargets, Vector.empty)
      assertEquals(health.state, ManagedProjectHealthState.Current)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
      assertEquals(health.pendingTargetCount, 0)
    }
  }

  test("reports stale generated relationships left behind by order-only managed intent") {
    withTempPaths { paths =>
      val entry = buildingEntry()
      createOutput(paths, "managed.dat")
      val generatedOutput = paths.relativeOutput("managed.dat")
      val base = assignmentIndex(
        assignments = Vector(assignment("0xAAAA0001", entry, generatedOutput)),
        orderPatches = Vector(orderPatch(entry, generatedOutput))
      )
      val project = ManagedMenuProject
        .fromDraft(
          "project",
          MenuEditDraft(MenuAssignmentIndex.Empty).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96))
        )
        .withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(plan.changedTargets, Vector.empty)
      assertEquals(plan.targets.head.relationshipTouched, false)
      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assertEquals(health.pendingTargetCount, 0)
      assert(health.issues.contains(ManagedProjectHealthIssue.ExtraOutputTargets(1)))
    }
  }

  test("reports current when managed display resources are satisfied by generated output") {
    withTempPaths { paths =>
      val project = resourceProject("Generated Name").withDefaultExportSet(outputFileName = "managed.dat")
      val resourcePlan = ManagedDisplayResourceEdits.toPlan(ManagedDisplayResourceEdits.fromProject(project))
      writeResources(paths.outputFolder.resolve("managed.dat"), resourcePlan.writableEntries)
      val resourceIndex = TgiIndex.fromPackages(Vector(outputPackage(paths, "managed.dat")))
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan, resourceIndex = Some(resourceIndex))

      assertEquals(health.state, ManagedProjectHealthState.Current)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.StaleResourceOutput]))
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExternalResourceOverride]))
    }
  }

  test("reports conflicting edits that share one LTEXT output key as needs attention") {
    withTempPaths { paths =>
      createOutput(paths, "managed.dat")
      val sharedName = TgiKey(TgiKey.LTextType, 0x33333333, 0x44444444)
      val firstTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
      val secondTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222223)
      def change(id: String, label: String, target: TgiKey, text: String): ManagedMenuChange =
        ManagedMenuChange(
          id,
          ManagedMenuOperation.EditDisplayResources(
            DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some(label)),
            DisplayResourceBinding(target, nameKey = Some(sharedName)),
            Vector(DisplayResourceEdit.Text(DisplayTextField.Name, text))
          )
        )
      val project = ManagedMenuProject(
        schemaVersion = ManagedMenuProject.SchemaVersion,
        projectId = "project",
        changes = Vector(
          change("first", "First Building", firstTarget, "First Name"),
          change("second", "Second Building", secondTarget, "Second Name")
        ),
        exportSets = Vector(
          ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "managed.dat", Vector("first", "second"))
        )
      )
      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty)))

      assertEquals(health.state, ManagedProjectHealthState.NeedsAttention)
      val conflicts = health.issues.collect { case issue @ ManagedProjectHealthIssue.ConflictingDisplayResources(_) => issue }
      assertEquals(conflicts.size, 1)
      assert(conflicts.head.summary.contains("First Building"))
      assert(conflicts.head.summary.contains("Second Building"))
    }
  }

  test("reports current when existing menu-button display resources are satisfied by generated output") {
    withTempPaths { paths =>
      val target = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0xae352d86)
      val project =
        menuButtonResourceProject(target, "SimFox Trees Deluxe")
          .withDefaultExportSet(outputFileName = "managed.dat")
      val resourcePlan = ManagedDisplayResourceEdits.toPlan(ManagedDisplayResourceEdits.fromProject(project))
      writeResources(paths.outputFolder.resolve("managed.dat"), resourcePlan.writableEntries)
      val resourceIndex = TgiIndex.fromPackages(Vector(outputPackage(paths, "managed.dat")))
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan, resourceIndex = Some(resourceIndex))

      assertEquals(health.state, ManagedProjectHealthState.Current)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.StaleResourceOutput]))
      assertEquals(health.generatedButtonFindings.staleButtons, 0)
      assert(health.resourceKeysByChangeId.get("button-resource").exists(_.nonEmpty))
    }
  }

  test("reports current when generated submenu button output and its resource edit are both satisfied") {
    withTempPaths { paths =>
      val button = generatedButton("Created Button")
      val project =
        projectWithGeneratedButtonAndResourceEdit(button)
          .withDefaultExportSet(outputFileName = "managed.dat")
      val resourcePlan = ManagedDisplayResourceEdits.toPlan(ManagedDisplayResourceEdits.fromProject(project))
      writeResources(paths.outputFolder.resolve("managed.dat"), button.writableEntries ++ resourcePlan.writableEntries)
      val resourceIndex = TgiIndex.fromPackages(Vector(outputPackage(paths, "managed.dat")))
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan, resourceIndex = Some(resourceIndex))

      assertEquals(health.state, ManagedProjectHealthState.Current)
      assertEquals(health.generatedButtonFindings.staleButtons, 0)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.StaleGeneratedButtonOutput]))
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.StaleResourceOutput]))
      assert(health.resourceKeysByChangeId.get("button-resource").exists(_.nonEmpty))
    }
  }

  test("reports current when generated entry alias output is satisfied") {
    withTempPaths { paths =>
      val alias = generatedEntryAlias(paths)
      val project = projectWithGeneratedEntryAlias(alias).withDefaultExportSet(outputFileName = "managed.dat")
      writeResources(paths.outputFolder.resolve("managed.dat"), alias.writableEntries.fold(fail(_), identity))
      val base = assignmentIndex(Vector(assignment(alias.targetParentIdHex, alias.entryRef, paths.relativeOutput("managed.dat"))))
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(health.state, ManagedProjectHealthState.Current)
      assertEquals(health.generatedAliasFindings.staleAliases, 0)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput]))
    }
  }

  test("resolves an unavailable persisted alias source through the current TGI index") {
    withTempPaths { paths =>
      val writableAlias = generatedEntryAlias(paths)
      writeResources(paths.outputFolder.resolve("managed.dat"), writableAlias.writableEntries.fold(fail(_), identity))
      val unavailableAlias =
        writableAlias.copy(spec = writableAlias.spec.copy(sourceFile = paths.root.resolve("unavailable-source.dat")))
      val project = projectWithGeneratedEntryAlias(unavailableAlias).withDefaultExportSet(outputFileName = "managed.dat")
      val base = assignmentIndex(Vector(assignment(unavailableAlias.targetParentIdHex, unavailableAlias.entryRef, paths.relativeOutput("managed.dat"))))
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))
      val sourceTgi = writableAlias.spec.sourceEntry.targetTgi
      val sourceIndex =
        TestTgiLookup(
          Map(
            sourceTgi -> Vector(
              TgiOccurrence(
                sourceTgi,
                ResourceKind.Exemplar,
                pluginFile(writableAlias.spec.sourceFile, Path.of("source.dat")),
                packageOrdinal = 0,
                entryOrdinal = 0
              )
            )
          )
        )

      val health = evaluate(project, paths, base, plan, aliasSourceIndex = Some(sourceIndex))

      assertEquals(health.state, ManagedProjectHealthState.Current)
      assertEquals(health.generatedAliasFindings.staleAliases, 0)
      assertEquals(health.generatedAliasFindings.diagnostics, Vector.empty)
    }
  }

  test("automatic and Deep Health agree for four cross-platform aliases before metadata publication") {
    withTempPaths { paths =>
      val writableAliases = (0 until 4).map(index => generatedEntryAlias(paths, index)).toVector
      val writableEntries = writableAliases.flatMap(_.writableEntries.fold(fail(_), identity))
      writeResources(paths.outputFolder.resolve("managed.dat"), writableEntries)
      val persistedAliases =
        writableAliases.map(alias =>
          alias.copy(spec = alias.spec.copy(sourceFile = Path.of(alias.spec.sourceFile.toString.replace('/', '\\'))))
        )
      val project = projectWithGeneratedEntryAliases(persistedAliases).withDefaultExportSet(outputFileName = "managed.dat")
      val base =
        assignmentIndex(
          persistedAliases.map(alias => assignment(alias.targetParentIdHex, alias.entryRef, paths.relativeOutput("managed.dat")))
        )
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))
      val sourceIndex =
        TestTgiLookup(
          writableAliases.zipWithIndex.map { case (alias, index) =>
            val sourceTgi = alias.spec.sourceEntry.targetTgi
            sourceTgi -> Vector(
              TgiOccurrence(
                sourceTgi,
                ResourceKind.Exemplar,
                pluginFile(alias.spec.sourceFile, Path.of(s"flora/source-$index.dat")),
                packageOrdinal = index,
                entryOrdinal = 0
              )
            )
          }.toMap
        )
      val sourceTgis = writableAliases.map(_.spec.sourceEntry.targetTgi).toSet

      val withoutLookup = evaluate(project, paths, base, plan)
      val automaticLookup =
        GeneratedAliasHealthLookup.select(
          sourceTgis,
          loadedMetadata = None,
          currentPluginAnalysis = Some(sourceIndex),
          implicitExportBaseline = None,
          loadPluginGraph = () => fail("automatic Health must use the current plugin analysis")
        )
      val deepLookup =
        GeneratedAliasHealthLookup.select(
          sourceTgis,
          loadedMetadata = Some(sourceIndex),
          currentPluginAnalysis = None,
          implicitExportBaseline = None,
          loadPluginGraph = () => fail("Deep Health must use loaded metadata")
        )
      val automaticHealth = evaluate(project, paths, base, plan, aliasSourceIndex = automaticLookup.index)
      val deepHealth = evaluate(project, paths, base, plan, aliasSourceIndex = deepLookup.index)

      assertEquals(withoutLookup.generatedAliasFindings.staleAliases, 4)
      assertEquals(automaticLookup.source, GeneratedAliasHealthLookupSource.CurrentPluginAnalysis)
      assertEquals(deepLookup.source, GeneratedAliasHealthLookupSource.LoadedMetadata)
      assertEquals(automaticHealth.generatedAliasFindings.staleAliases, 0)
      assertEquals(automaticHealth.generatedAliasFindings.diagnostics, Vector.empty)
      assertEquals(automaticHealth.issues, deepHealth.issues)
      assertEquals(automaticHealth.state, deepHealth.state)
    }
  }

  test("recovers an unavailable alias source by portable path before duplicate TGI load order") {
    withTempPaths { paths =>
      val selectedAlias = generatedEntryAlias(paths)
      val laterSource = paths.root.resolve("later-source.dat")
      rewriteGeneratedAliasSource(selectedAlias.copy(spec = selectedAlias.spec.copy(sourceFile = laterSource)), floraClusterType = 0x12345678)
      writeResources(paths.outputFolder.resolve("managed.dat"), selectedAlias.writableEntries.fold(fail(_), identity))
      val unavailableSelectedPath = Path.of(selectedAlias.spec.sourceFile.toString.replace('/', '\\'))
      val persistedAlias = selectedAlias.copy(spec = selectedAlias.spec.copy(sourceFile = unavailableSelectedPath))
      val sourceTgi = selectedAlias.spec.sourceEntry.targetTgi
      val sourceIndex =
        TestTgiLookup(
          Map(
            sourceTgi -> Vector(
              TgiOccurrence(sourceTgi, ResourceKind.Exemplar, pluginFile(selectedAlias.spec.sourceFile, Path.of("flora", "selected.dat")), 0, 0),
              TgiOccurrence(sourceTgi, ResourceKind.Exemplar, pluginFile(laterSource, Path.of("flora", "later.dat")), 1, 0)
            )
          )
        )
      val resolved = persistedAlias.resolvingUnavailableSourceWith(sourceIndex)
      val project = projectWithGeneratedEntryAlias(persistedAlias).withDefaultExportSet(outputFileName = "managed.dat")
      val base = assignmentIndex(Vector(assignment(persistedAlias.targetParentIdHex, persistedAlias.entryRef, paths.relativeOutput("managed.dat"))))
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan, aliasSourceIndex = Some(sourceIndex))

      assertEquals(resolved.spec.sourceFile, selectedAlias.spec.sourceFile.toAbsolutePath.normalize())
      assertEquals(health.state, ManagedProjectHealthState.Current)
      assertEquals(health.generatedAliasFindings.staleAliases, 0)
      assertEquals(health.generatedAliasFindings.diagnostics, Vector.empty)
    }
  }

  test("does not guess between duplicate TGI sources when an unavailable path matches neither") {
    withTempPaths { paths =>
      val selectedAlias = generatedEntryAlias(paths)
      val laterSource = paths.root.resolve("later-source.dat")
      rewriteGeneratedAliasSource(selectedAlias.copy(spec = selectedAlias.spec.copy(sourceFile = laterSource)), floraClusterType = 0x12345678)
      writeResources(paths.outputFolder.resolve("managed.dat"), selectedAlias.writableEntries.fold(fail(_), identity))
      val unavailablePath = paths.root.resolve("moved-without-identity.dat")
      val persistedAlias = selectedAlias.copy(spec = selectedAlias.spec.copy(sourceFile = unavailablePath))
      val sourceTgi = selectedAlias.spec.sourceEntry.targetTgi
      val sourceIndex =
        TestTgiLookup(
          Map(
            sourceTgi -> Vector(
              TgiOccurrence(sourceTgi, ResourceKind.Exemplar, pluginFile(selectedAlias.spec.sourceFile, Path.of("flora", "selected.dat")), 0, 0),
              TgiOccurrence(sourceTgi, ResourceKind.Exemplar, pluginFile(laterSource, Path.of("flora", "later.dat")), 1, 0)
            )
          )
        )
      val resolved = persistedAlias.resolvingUnavailableSourceWith(sourceIndex)
      val project = projectWithGeneratedEntryAlias(persistedAlias).withDefaultExportSet(outputFileName = "managed.dat")
      val base = assignmentIndex(Vector(assignment(persistedAlias.targetParentIdHex, persistedAlias.entryRef, paths.relativeOutput("managed.dat"))))
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan, aliasSourceIndex = Some(sourceIndex))

      assertEquals(resolved.spec.sourceFile, unavailablePath)
      assertEquals(health.state, ManagedProjectHealthState.NeedsAttention)
      assertEquals(health.generatedAliasFindings.staleAliases, 1)
      assert(health.generatedAliasFindings.diagnostics.nonEmpty)
    }
  }

  test("reports stale output when a generated entry alias exemplar is missing") {
    withTempPaths { paths =>
      val alias = generatedEntryAlias(paths)
      createOutput(paths, "managed.dat")
      val project = projectWithGeneratedEntryAlias(alias).withDefaultExportSet(outputFileName = "managed.dat")
      val base = assignmentIndex(Vector(assignment(alias.targetParentIdHex, alias.entryRef, paths.relativeOutput("managed.dat"))))
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(1)))
      assertEquals(health.pendingTargetCount, 1)
      assert(health.canRebuildOutput)
    }
  }

  test("does not duplicate a newly pending generated alias as a separate stale-alias issue") {
    withTempPaths { paths =>
      val alias = generatedEntryAlias(paths)
      createOutput(paths, "managed.dat")
      val project = projectWithGeneratedEntryAlias(alias).withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      assertEquals(plan.changedTargets.size, 1)
      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assertEquals(health.pendingTargetCount, 1)
      assert(health.issues.contains(ManagedProjectHealthIssue.StaleOutput(1)))
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput]))
      assertEquals(health.generatedAliasFindings.staleAliases, 0)
    }
  }

  test("pending alias suppression preserves an independently stale generated alias") {
    withTempPaths { paths =>
      val pendingAlias = generatedEntryAlias(paths, index = 0)
      val staleAlias = generatedEntryAlias(paths, index = 1)
      createOutput(paths, "managed.dat")
      val project =
        projectWithGeneratedEntryAliases(Vector(pendingAlias, staleAlias))
          .withDefaultExportSet(outputFileName = "managed.dat")
      val base =
        assignmentIndex(
          Vector(assignment(staleAlias.targetParentIdHex, staleAlias.entryRef, paths.relativeOutput("managed.dat")))
        )
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(plan.changedTargets.map(_.key.entry.targetTgi).toSet, Set(pendingAlias.entryRef.targetTgi))
      assertEquals(health.generatedAliasFindings.staleAliases, 1)
      assertEquals(health.generatedAliasFindings.staleChangeIds, Set("alias-1"))
      assert(health.issues.contains(ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(1)))
    }
  }

  test("reports stale generated alias output when a preserved source exemplar property changes") {
    withTempPaths { paths =>
      val alias = generatedEntryAlias(paths)
      val project = projectWithGeneratedEntryAlias(alias).withDefaultExportSet(outputFileName = "managed.dat")
      writeResources(paths.outputFolder.resolve("managed.dat"), alias.writableEntries.fold(fail(_), identity))
      rewriteGeneratedAliasSource(alias, floraClusterType = 0x12345678)
      val base = assignmentIndex(Vector(assignment(alias.targetParentIdHex, alias.entryRef, paths.relativeOutput("managed.dat"))))
      val plan = MenuExportPlan.fromDraft(project.toDraft(base))

      val health = evaluate(project, paths, base, plan)

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(1)))
      assertEquals(health.generatedAliasFindings.staleChangeIds, Set("alias"))
    }
  }

  test("reports extra generated entry aliases outside the managed plan") {
    withTempPaths { paths =>
      val alias = generatedEntryAlias(paths)
      writeResources(paths.outputFolder.resolve("managed.dat"), alias.writableEntries.fold(fail(_), identity))
      val project = ManagedMenuProject.empty("project").withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(1)))
      assert(health.canRebuildOutput)
    }
  }

  test("reports stale generated display resources when LTEXT content differs") {
    withTempPaths { paths =>
      val project = resourceProject("New Name").withDefaultExportSet(outputFileName = "managed.dat")
      val expectedPlan = ManagedDisplayResourceEdits.toPlan(ManagedDisplayResourceEdits.fromProject(project))
      val staleLtexts = expectedPlan.ltexts.map(resource => resource.copy(text = "Old Name"))
      val staleEntries =
        expectedPlan.patches.map(DbpfWritableEntry.CohortPatch.apply) ++
          staleLtexts.map(DbpfWritableEntry.LText.apply) ++
          expectedPlan.pngs.map(DbpfWritableEntry.Png.apply)
      writeResources(paths.outputFolder.resolve("managed.dat"), staleEntries)
      val resourceIndex = TgiIndex.fromPackages(Vector(outputPackage(paths, "managed.dat")))
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan, resourceIndex = Some(resourceIndex))

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.StaleResourceOutput(1)))
      assertEquals(
        health.resourceFindings.staleKeys,
        expectedPlan.ltexts.map(resource => ManagedResourceOutputKey.LText(resource.entryTgi)).toSet
      )
      assert(health.canRebuildOutput)
    }
  }

  test("reports external override when later package supersedes generated display resource") {
    withTempPaths { paths =>
      val targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
      val resourceTgi = TgiKey(TgiKey.LTextType, 0x12345678, 0x87654321)
      val project =
        resourceProject("Generated Name", DisplayResourceBinding(targetTgi, nameKey = Some(resourceTgi)))
          .withDefaultExportSet(outputFileName = "managed.dat")
      val resourcePlan = ManagedDisplayResourceEdits.toPlan(ManagedDisplayResourceEdits.fromProject(project))
      writeResources(paths.outputFolder.resolve("managed.dat"), resourcePlan.writableEntries)
      val resourceIndex =
        TgiIndex.fromPackages(
          Vector(
            outputPackage(paths, "managed.dat"),
            packageWithResource(paths, Path.of("999-other/resource-override.dat"), resourceTgi, ResourceKind.LText)
          )
        )
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan, resourceIndex = Some(resourceIndex))

      assertEquals(health.state, ManagedProjectHealthState.ExternalOverride)
      assert(health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExternalResourceOverride]))
    }
  }

  test("reports extra generated display resources outside the managed plan") {
    withTempPaths { paths =>
      val project = ManagedMenuProject.empty("project").withDefaultExportSet(outputFileName = "managed.dat")
      val extraTgi = TgiKey(TgiKey.LTextType, 0x53434d42, 0x12345678)
      writeResources(
        paths.outputFolder.resolve("managed.dat"),
        Vector(DbpfWritableEntry.LText(DbpfLTextResource(extraTgi, "Old Generated Resource")))
      )
      val resourceIndex = TgiIndex.fromPackages(Vector(outputPackage(paths, "managed.dat")))
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan, resourceIndex = Some(resourceIndex))

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.issues.contains(ManagedProjectHealthIssue.ExtraOutputResources(1)))
      assert(health.canRebuildOutput)
    }
  }

  test("output-only health reports orphan generated resources when the expected plan is empty") {
    withTempPaths { paths =>
      val resourceTgi = TgiKey(TgiKey.LTextType, 0x53434d42, 0x55555555)
      writeResources(
        paths.outputFolder.resolve("managed.dat"),
        Vector(DbpfWritableEntry.LText(DbpfLTextResource(resourceTgi, "Old generated text")))
      )
      val project = ManagedMenuProject.empty("project").withDefaultExportSet(outputFileName = "managed.dat")
      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty)))

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assert(health.resourceOutputEvaluated)
      assert(health.issues.contains(ManagedProjectHealthIssue.ExtraOutputResources(1)))
    }
  }

  test("display resource health reserves generated TGIs through targeted lookup") {
    withTempPaths { paths =>
      val project = resourceProject("Generated Name").withDefaultExportSet(outputFileName = "managed.dat")
      val firstPlan = ManagedDisplayResourceEdits.toPlan(ManagedDisplayResourceEdits.fromProject(project))
      val firstKeys = ManagedResourceOutputKey.fromPlan(firstPlan)
      val externalOccurrences =
        firstKeys.zipWithIndex.map { case (key, index) =>
          key.tgi -> Vector(
            TgiOccurrence(
              tgi = key.tgi,
              kind = key.kind,
              file = pluginFile(paths.pluginsFolder.resolve(s"external/resource-$index.dat"), Path.of(s"external/resource-$index.dat")),
              packageOrdinal = index,
              entryOrdinal = 0
            )
          )
        }.toMap
      val lookup = TestTgiLookup(externalOccurrences)
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan, resourceIndex = Some(lookup))

      assert(health.resourceKeysByChangeId.get("resource").exists(keys => keys.nonEmpty && keys.intersect(firstKeys).isEmpty))
    }
  }

  test("reports no managed changes when no generated output exists") {
    withTempPaths { paths =>
      val project = ManagedMenuProject.empty("project").withDefaultExportSet(outputFileName = "managed.dat")
      val plan = MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty))

      val health = evaluate(project, paths, MenuAssignmentIndex.Empty, plan)

      assertEquals(health.state, ManagedProjectHealthState.NoManagedChanges)
      assert(!health.canRebuildOutput)
      assert(!health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.MissingOutput]))
    }
  }

  test("reports managed project diagnostics even when no changes are loaded") {
    withTempPaths { paths =>
      val project = ManagedMenuProject.empty("project")
      val load =
        ManagedProjectLoad(project, ManagedProjectStore.defaultPath(paths.outputFolder), existed = true, Vector("Could not read project"))

      val health =
        ManagedProjectHealth.evaluate(
          Some(load),
          MenuAssignmentIndex.Empty,
          MenuExportPlan.fromDraft(project.toDraft(MenuAssignmentIndex.Empty)),
          paths.outputFolder,
          paths.pluginsFolder
        )

      assertEquals(health.state, ManagedProjectHealthState.NeedsAttention)
      assert(health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ProjectDiagnostic]))
    }
  }

  private def evaluate(
      project: ManagedMenuProject,
      paths: TestPaths,
      base: MenuAssignmentIndex,
      plan: MenuExportPlan,
      floraCycleIndex: Option[FloraCycleIndex] = None,
      resourceIndex: Option[TgiLookup] = None,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      aliasSourceIndex: Option[TgiLookup] = None,
      managedOutputPlan: Option[MenuExportPlan] = None,
      managedOutputButtonPlan: Option[MenuButtonExportPlan] = None,
      explainedRetiredKeys: Set[MenuExportGeneratedTargetKey] = Set.empty
  ): ManagedProjectHealth =
    ManagedProjectHealth.evaluate(
      Some(ManagedProjectLoad(project, ManagedProjectStore.defaultPath(paths.outputFolder), existed = true, Vector.empty)),
      base,
      plan,
      paths.outputFolder,
      paths.pluginsFolder,
      floraCycleIndex,
      resourceIndex,
      buttonPlan,
      aliasSourceIndex,
      managedOutputPlan,
      managedOutputButtonPlan,
      explainedRetiredKeys
    )

  private final case class TestTgiLookup(occurrencesByTgi: Map[TgiKey, Vector[TgiOccurrence]]) extends TgiLookup:
    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      occurrencesByTgi.getOrElse(tgi, Vector.empty)

  private def tempPaths(): TestPaths =
    val root = Files.createTempDirectory("sc4-menu-managed-health")
    val plugins = Files.createDirectories(root.resolve("Plugins"))
    val output = Files.createDirectories(plugins.resolve("899-submenus/zz_sc4-menu-builder"))
    TestPaths(root, plugins, output)

  private def withTempPaths(test: TestPaths => Unit): Unit =
    val paths = tempPaths()
    try test(paths)
    finally deleteRecursively(paths.root)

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

  private def createOutput(paths: TestPaths, fileName: String): Path =
    val output = paths.outputFolder.resolve(fileName)
    DbpfPackageWriter.write(output, Vector.empty).fold(fail(_), _ => ())
    output

  private def writeResources(output: Path, entries: Vector[DbpfWritableEntry]): Unit =
    DbpfPackageWriter.write(output, entries).fold(fail(_), _ => ())

  private def outputPackage(paths: TestPaths, fileName: String): DbpfPackageIndex =
    val output = paths.outputFolder.resolve(fileName)
    val index = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
    DbpfPackageIndex(pluginFile(output, paths.relativeOutput(fileName)), index)

  private def packageWithResource(paths: TestPaths, relativePath: Path, tgi: TgiKey, kind: ResourceKind): DbpfPackageIndex =
    DbpfPackageIndex(
      pluginFile(paths.pluginsFolder.resolve(relativePath), relativePath),
      DbpfIndex(Vector(DbpfEntryRef(tgi, kind, tgi.display)))
    )

  private def pluginFile(path: Path, relativePath: Path): PluginFile =
    PluginFile(
      path = path,
      relativePath = relativePath,
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = 0L,
      modifiedMillis = 0L
    )

  private def resourceProject(name: String, binding: DisplayResourceBinding = DisplayResourceBinding(defaultResourceTargetTgi)): ManagedMenuProject =
    val targetTgi = binding.targetTgi
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, targetTgi, Some("Resource Target"))
    ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange(
          "resource",
          ManagedMenuOperation.EditDisplayResources(
            target,
            binding,
            Vector(DisplayResourceEdit.Text(DisplayTextField.Name, name))
          )
        )
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "managed.dat", Vector("resource")))
    )

  private def menuButtonResourceProject(target: TgiKey, name: String): ManagedMenuProject =
    ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange(
          "button-resource",
          ManagedMenuOperation.EditDisplayResources(
            DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, target, Some("SimFox Trees")),
            DisplayResourceBinding(
              target,
              nameKey = Some(TgiKey(TgiKey.LTextType, 0x123007bb, target.iid)),
              descriptionKey = Some(TgiKey(TgiKey.LTextType, 0x123006aa, target.iid)),
              iconInstanceId = Some(target.iid)
            ),
            Vector(
              DisplayResourceEdit.Text(DisplayTextField.Name, name),
              DisplayResourceEdit.IconPng(onePixelPng().toVector)
            )
          )
        )
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "managed.dat", Vector("button-resource")))
    )

  private def projectWithGeneratedButtonAndResourceEdit(button: GeneratedMenuButton): ManagedMenuProject =
    ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange("button", ManagedMenuOperation.CreateButton(button)),
        ManagedMenuChange(
          "button-resource",
          ManagedMenuOperation.EditDisplayResources(
            DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, button.entryTgi, Some(button.spec.name)),
            DisplayResourceBinding(
              button.entryTgi,
              nameKey = Some(button.nameTgi),
              descriptionKey = Some(button.descriptionTgi),
              iconInstanceId = Some(button.id)
            ),
            Vector(
              DisplayResourceEdit.Text(DisplayTextField.Name, "Created Button Deluxe"),
              DisplayResourceEdit.IconPng(onePixelPng(0xff9f7aea).toVector)
            )
          )
        )
      ),
      exportSets = Vector(ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Managed changes", "managed.dat", Vector("button", "button-resource")))
    )

  private def projectWithGeneratedEntryAlias(alias: GeneratedEntryAlias): ManagedMenuProject =
    projectWithGeneratedEntryAliases(Vector(alias))

  private def projectWithGeneratedEntryAliases(aliases: Vector[GeneratedEntryAlias]): ManagedMenuProject =
    ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = aliases.zipWithIndex.map { case (alias, index) =>
        ManagedMenuChange(if aliases.size == 1 then "alias" else s"alias-$index", ManagedMenuOperation.CreateEntryAlias(alias))
      },
      exportSets = Vector.empty
    )

  private def generatedEntryAlias(paths: TestPaths, index: Int = 0): GeneratedEntryAlias =
    val sourceTgi = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270 + index)
    val sourceFile = paths.root.resolve(s"source-$index.dat")
    writeResources(
      sourceFile,
      Vector(
        DbpfWritableEntry.Exemplar(
          ch.jevans.sc4menu.dbpf.DbpfExemplarResource(
            sourceTgi,
            TgiKey(0, 0, 0),
            isCohort = false,
            properties = Vector(
              ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarId, sourceTgi.iid),
              ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonId, sourceTgi.iid),
              ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, ItemButtonClass.FloraItemInSubmenu.id)
            )
          )
        )
      )
    )
    GeneratedEntryAlias(
      TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5a110001 + index),
      GeneratedEntryAliasSpec(
        sourceEntry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(sourceTgi.gid, sourceTgi.iid), Some(ItemButtonClass.FloraItemInSubmenu.id)),
        sourceFile = sourceFile,
        targetParentId = 0xAE352D86,
        itemOrder = Some(-96),
        labelHint = s"Alias Willow $index",
        seed = Some(s"stable-alias-$index")
      )
    )

  private def rewriteGeneratedAliasSource(alias: GeneratedEntryAlias, floraClusterType: Int): Unit =
    val sourceTgi = alias.spec.sourceEntry.targetTgi
    writeResources(
      alias.spec.sourceFile,
      Vector(
        DbpfWritableEntry.Exemplar(
          ch.jevans.sc4menu.dbpf.DbpfExemplarResource(
            sourceTgi,
            TgiKey(0, 0, 0),
            isCohort = false,
            properties = Vector(
              ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarId, sourceTgi.iid),
              ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonId, sourceTgi.iid),
              ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, ItemButtonClass.FloraItemInSubmenu.id),
              ch.jevans.sc4menu.dbpf.DbpfWritableProperty.U32Single(Sc4SubmenuProperties.FloraClusterType, floraClusterType)
            )
          )
        )
      )
    )

  private def defaultResourceTargetTgi: TgiKey =
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    targetTgi

  private def assignmentIndex(
      assignments: Vector[MenuEntryAssignment],
      orderPatches: Vector[MenuEntryOrderPatch] = Vector.empty
  ): MenuAssignmentIndex =
    MenuAssignmentIndex(assignments, Vector.empty, orderPatches = orderPatches)

  private def assignment(parentId: String, entry: MenuEntryRef, patchFile: Path): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = patchFile,
      sourcePropertyId =
        if entry.itemKind == PatchedItemKind.Building then Sc4SubmenuProperties.BuildingSubmenus
        else Sc4SubmenuProperties.ItemSubmenuParentId
    )

  private def orderPatch(entry: MenuEntryRef, patchFile: Path): MenuEntryOrderPatch =
    MenuEntryOrderPatch(
      target = entry.target,
      order = -96,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 2),
      patchFile = patchFile
    )

  private def buttonAssignment(parentId: String, button: MenuButtonRef, patchFile: Path): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = PatchedItemKind.Unknown,
      buttonClass = Some(ItemButtonClass.SubmenuButton.id),
      target = PatchTargetReference(button.entryTgi.gid, button.entryTgi.iid),
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 3),
      patchFile = patchFile,
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
    )

  private def buttonOrderPatch(button: MenuButtonRef, order: Int, patchFile: Path): MenuEntryOrderPatch =
    MenuEntryOrderPatch(
      target = PatchTargetReference(button.entryTgi.gid, button.entryTgi.iid),
      order = order,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 4),
      patchFile = patchFile
    )

  private def submenuButton(iid: Int, buttonId: String, parentId: String, itemOrder: Option[Int]): LocatedSubmenuButton =
    LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, iid),
        buttonId = Some(buttonId),
        parentId = Some(parentId),
        buttonClass = Some(Hex.u32(ItemButtonClass.SubmenuButton.id)),
        order = itemOrder.map(Hex.u32),
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of(s"button-$buttonId.dat")
    )

  private def generatedButton(name: String): GeneratedMenuButton =
    GeneratedMenuButton.allocate(
      GeneratedMenuButtonSpec(
        name = name,
        description = "Created from a unit test",
        parentId = 0x12345678,
        itemOrder = -48,
        iconPng = SyntheticPng.bytes(GeneratedMenuButton.IconStripWidth, GeneratedMenuButton.IconStripHeight).toVector,
        seed = Some(name)
      ),
      GeneratedMenuButtonReservations()
    )

  private def onePixelPng(color: Int = 0xff4b6eaf): Array[Byte] =
    val image = BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB)
    image.setRGB(0, 0, color)
    val output = ByteArrayOutputStream()
    try
      ImageIO.write(image, "png", output)
      output.toByteArray
    finally output.close()

  private def buttonTopology(buttons: Vector[LocatedSubmenuButton]): MenuTopology =
    MenuTopology(
      buttons = buttons,
      childrenByParentId = buttons.flatMap(button => button.parentId.map(_ -> button)).groupBy(_._1).view.mapValues(_.map(_._2)).toMap,
      duplicateButtonIds = Map.empty,
      orphanEntries = Vector.empty,
      availableParents = Vector.empty
    )

  private def buildingEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))

  private def menuEntry(itemKind: PatchedItemKind, groupId: Int, instanceId: Int): MenuEntryRef =
    MenuEntryRef(itemKind, PatchTargetReference(groupId, instanceId), Some(8))

  private final case class TestPaths(root: Path, pluginsFolder: Path, outputFolder: Path):
    def relativeOutput(fileName: String): Path =
      pluginsFolder.relativize(outputFolder.resolve(fileName))
end ManagedProjectHealthSuite
