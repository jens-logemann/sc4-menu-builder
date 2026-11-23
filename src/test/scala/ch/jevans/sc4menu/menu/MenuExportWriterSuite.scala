package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfExemplarResource, DbpfIndexReader, DbpfPackageWriter, DbpfPropertyValue, DbpfWritableEntry, DbpfWritableProperty}
import ch.jevans.sc4menu.menu.{
  FloraCycle,
  FloraCycleIndex,
  GeneratedEntryAlias,
  GeneratedEntryAliasSpec,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryOrderPatch,
  MenuEntryRef,
  MenuExportIssue,
  MenuExportPlan,
  MenuExportWriteOptions,
  MenuExportWriter,
  MenuExportWriteIssue,
  MenuExportWriteScope,
  PatchTargetReference,
  PatchedItemKind,
  SubmenuDefinitions,
  SubmenuPackageDiscovery
}
import ch.jevans.sc4menu.model.{GeneratedPatchIds, Hex, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceEditPlan, DisplayTextField}
import io.github.memo33.passera.unsigned.UInt
import io.github.memo33.scdbpf.compat.strategy.throwExceptions
import io.github.memo33.scdbpf.{BufferedEntry, DbpfFile, DbpfProperty, Exemplar, Tgi}

import java.nio.file.{Files, Path}

class MenuExportWriterSuite extends munit.FunSuite:
  test("writes building submenu parents as a cohort patch DAT") {
    val output = tempFile("building-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val plan = MenuExportWriter.write(
      exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)),
      output
    ).fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(plan.output, output)
    assertEquals(plan.cohortCount, 1)
    assertEquals(plan.targetCount, 1)
    assertEquals(plan.assignmentCount, 2)

    val index = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(index.count(ResourceKind.Cohort), 1)

    val patch = readPatch(output)
    assertEquals(patch.targetPairs, Vector(Hex.u32(0x11111111) -> Hex.u32(0x22222222)))
    assertEquals(patch.assignments.map(_.parentId), Vector("0xAAAA0001", "0xBBBB0002"))
    assertEquals(patch.assignments.map(_.itemKind).distinct, Vector(PatchedItemKind.Building))
    assertEquals(patch.assignments.map(_.buttonClass).distinct, Vector(Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id)))
    assertEquals(patch.assignments.map(_.sourcePropertyId).distinct, Vector(Sc4SubmenuProperties.BuildingSubmenus))

    val snapshot = readSnapshots(output).head
    assertEquals(snapshot.isCohort, true)
    assertEquals(snapshot.parent, TgiKey(0, 0, 0))
    assertEquals(
      snapshot.property(Sc4SubmenuProperties.BuildingSubmenus),
      Some(DbpfPropertyValue.Multi(Vector("0xAAAA0001", "0xBBBB0002")))
    )
  }

  test("compiled entries and direct write produce the same mixed assignment and resource output") {
    val output = tempFile("compiled-mixed-export.dat")
    val builtOutput = tempFile("built-mixed-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val plan = exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val resources = DisplayResourceEditPlan.build(
      DisplayResourceBinding(TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)),
      Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Mixed export name"))
    )
    val entries = MenuExportWriter.buildEntries(plan, resourcePlan = resources)
      .fold(issues => fail(issues.map(_.message).mkString("; ")), identity)
    DbpfPackageWriter.write(builtOutput, entries).fold(fail(_), _ => ())
    val result = MenuExportWriter.write(plan, output, resourcePlan = resources)
      .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 2)
    assertEquals(result.targetCount, 2)
    assertEquals(result.assignmentCount, 1)
    assertEquals(result.resourceCount, 1)
    assertEquals(readSnapshots(output), readSnapshots(builtOutput))
    assertEquals(DbpfIndexReader.readLTexts(output), DbpfIndexReader.readLTexts(builtOutput))
    assertEquals(entries.size, 3)
  }

  test("managed output scope writes satisfied managed assignments") {
    val output = tempFile("managed-output-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val existing = assignment("0xAAAA0001", entry, Sc4SubmenuProperties.BuildingSubmenus)
    val plan = exportPlan(MenuEditDraft(MenuAssignmentIndex(Vector(existing), Vector.empty)).add("0xAAAA0001", entry))

    assertEquals(plan.changedTargets, Vector.empty)
    assertEquals(plan.targets.size, 1)

    val pendingValidation = MenuExportWriter.validate(plan)
    assert(pendingValidation.exists {
      case MenuExportWriteIssue.NoChangedTargets => true
      case _                                     => false
    })

    val result =
      MenuExportWriter
        .write(plan, output, MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput))
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 1)
    assertEquals(result.assignmentCount, 1)

    val patch = readPatch(output)
    assertEquals(patch.targetPairs, Vector(Hex.u32(0x11111111) -> Hex.u32(0x22222222)))
    assertEquals(patch.assignments.map(_.parentId), Vector("0xAAAA0001"))
  }

  test("batches hundreds of identical building assignments into one cohort patch") {
    val output = tempFile("batched-building-export.dat")
    val parentId = "0xAAAA0001"
    val entries =
      (0 until 500).toVector.map(index =>
        MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x22220000 + index, 0x33330000 + index))
      )
    val draft = entries.foldLeft(MenuEditDraft(MenuAssignmentIndex.Empty)) { case (current, entry) =>
      current.add(parentId, entry)
    }

    val result =
      MenuExportWriter
        .write(exportPlan(draft), output)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, entries.size)
    assertEquals(result.assignmentCount, entries.size)

    val patch = readPatch(output)
    assertEquals(patch.targetPairs.size, entries.size)
    assertEquals(patch.assignments.map(_.parentId).distinct, Vector(parentId))
  }

  test("managed output scope can write an empty DBPF to clear generated patches") {
    val output = tempFile("empty-managed-output.dat")
    val plan = MenuExportPlan(Vector.empty, Vector.empty)

    assertEquals(
      MenuExportWriter.validate(plan, MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput)),
      Vector.empty
    )

    val result =
      MenuExportWriter
        .write(plan, output, MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput))
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 0)
    assertEquals(result.targetCount, 0)
    assertEquals(result.assignmentCount, 0)
    assertEquals(readPatches(output), Vector.empty)
  }

  test("writes display resource edits without menu assignment targets") {
    val output = tempFile("resource-only-export.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val resourcePlan =
      DisplayResourceEditPlan.build(
        DisplayResourceBinding(target),
        Vector(
          DisplayResourceEdit.Text(DisplayTextField.Name, "Small Fire Station Deluxe"),
          DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3))
        )
      )
    val plan = MenuExportPlan(Vector.empty, Vector.empty)

    assertEquals(MenuExportWriter.validate(plan, resourcePlan = resourcePlan), Vector.empty)

    val result =
      MenuExportWriter
        .write(plan, output, resourcePlan = resourcePlan)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 1)
    assertEquals(result.assignmentCount, 0)
    assertEquals(result.resourceCount, 2)

    val index = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(index.count(ResourceKind.Cohort), 1)
    assertEquals(index.count(ResourceKind.LText), 1)
    assertEquals(index.count(ResourceKind.PngImage), 1)
    assertEquals(DbpfIndexReader.readLTexts(output).fold(diagnostic => fail(diagnostic.message), identity).map(_.text), Vector("Small Fire Station Deluxe"))
  }

  test("batches building targets with identical desired parents into one cohort") {
    val output = tempFile("building-batch-export.dat")
    val entry1 = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val entry2 = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x33333333, 0x44444444))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", entry1)
      .add("0xAAAA0001", entry2)

    val result =
      MenuExportWriter
        .write(exportPlan(draft), output)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 2)
    assertEquals(result.assignmentCount, 2)

    val patch = readPatch(output)
    assertEquals(
      patch.targetPairs,
      Vector(
        Hex.u32(0x11111111) -> Hex.u32(0x22222222),
        Hex.u32(0x33333333) -> Hex.u32(0x44444444)
      )
    )
    assertEquals(patch.assignments.map(_.parentId), Vector("0xAAAA0001"))
    assertEquals(patch.assignments.map(_.sourcePropertyId), Vector(Sc4SubmenuProperties.BuildingSubmenus))
  }

  test("does not batch targets with different patch properties") {
    val output = tempFile("building-distinct-properties-export.dat")
    val entry1 = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val entry2 = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x33333333, 0x44444444))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAAAA0001", entry1)
      .add("0xBBBB0002", entry2)

    val result =
      MenuExportWriter
        .write(exportPlan(draft), output)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 2)
    assertEquals(readPatches(output).map(_.targetPairs.size), Vector(1, 1))
  }

  test("writes implicit Garbage removals as Water-only Building Submenus patches") {
    val output = tempFile("water-control-board-garbage-removal.dat")
    val water = "0x00000039"
    val garbage = "0x00000040"
    val v1 = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xc8dbccba, 0xf084b5fe))
    val v2 = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xc8dbccba, 0xf084b5fd))
    val base =
      MenuAssignmentIndex(
        Vector(
          assignment(water, v1, Sc4SubmenuProperties.BuildingSubmenus),
          assignment(garbage, v1, Sc4SubmenuProperties.BuildingSubmenus),
          assignment(water, v2, Sc4SubmenuProperties.BuildingSubmenus),
          assignment(garbage, v2, Sc4SubmenuProperties.BuildingSubmenus)
        ),
        Vector.empty
      )
    val plan =
      exportPlan(
        MenuEditDraft(base)
          .remove(garbage, v1)
          .remove(garbage, v2)
      )

    val result =
      MenuExportWriter
        .write(plan, output)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 2)
    assertEquals(result.assignmentCount, 2)

    val patch = readPatch(output)
    assertEquals(
      patch.targetPairs.toSet,
      Set(
        Hex.u32(0xc8dbccba) -> Hex.u32(0xf084b5fe),
        Hex.u32(0xc8dbccba) -> Hex.u32(0xf084b5fd)
      )
    )
    assertEquals(patch.assignments.map(_.parentId), Vector(water))

    val snapshot = readSnapshots(output).head
    assertEquals(snapshot.property(Sc4SubmenuProperties.BuildingSubmenus), Some(DbpfPropertyValue.Multi(Vector(water))))
    assertEquals(snapshot.property(Sc4SubmenuProperties.OccupantGroups), None)
  }

  test("writes order-only item order patches without adding explicit parents") {
    val output = tempFile("order-only-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val plan = exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96)))

    val result =
      MenuExportWriter
        .write(plan, output)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 1)
    assertEquals(result.assignmentCount, 0)

    val snapshot = readSnapshots(output).head
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemOrder), Some(DbpfPropertyValue.Single("0xFFFFFFA0")))
    assertEquals(snapshot.property(Sc4SubmenuProperties.BuildingSubmenus), None)
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemSubmenuParentId), None)
  }

  test("writes order-only item order patches without preserving existing explicit parents") {
    val output = tempFile("existing-parent-order-only-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val existing = assignment("0xAAAA0001", entry, Sc4SubmenuProperties.BuildingSubmenus)
    val plan = exportPlan(MenuEditDraft(MenuAssignmentIndex(Vector(existing), Vector.empty)).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96)))

    val result =
      MenuExportWriter
        .write(plan, output)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 1)
    assertEquals(result.assignmentCount, 0)

    val snapshot = readSnapshots(output).head
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemOrder), Some(DbpfPropertyValue.Single("0xFFFFFFA0")))
    assertEquals(snapshot.property(Sc4SubmenuProperties.BuildingSubmenus), None)
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemSubmenuParentId), None)
  }

  test("managed output scope preserves satisfied order-only intent without rewriting relationships") {
    val output = tempFile("managed-order-only-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val existing = assignment("0xAAAA0001", entry, Sc4SubmenuProperties.BuildingSubmenus)
    val base = MenuAssignmentIndex(
      assignments = Vector(existing),
      invalidAssignments = Vector.empty,
      orderPatches = Vector(orderPatch(entry, -96))
    )
    val plan = exportPlan(MenuEditDraft(base).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96)))

    assertEquals(plan.changedTargets, Vector.empty)
    assertEquals(plan.targets.head.relationshipTouched, false)

    val result =
      MenuExportWriter
        .write(plan, output, MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput))
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 1)
    assertEquals(result.assignmentCount, 0)

    val snapshot = readSnapshots(output).head
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemOrder), Some(DbpfPropertyValue.Single("0xFFFFFFA0")))
    assertEquals(snapshot.property(Sc4SubmenuProperties.BuildingSubmenus), None)
  }

  test("writes item order separately from explicit submenu parents") {
    val output = tempFile("relationship-order-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val plan = exportPlan(
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .add("0xAAAA0001", entry)
        .reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96))
    )

    val result =
      MenuExportWriter
        .write(plan, output)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 2)
    assertEquals(result.targetCount, 2)
    assertEquals(result.assignmentCount, 1)

    val snapshots = readSnapshots(output)
    val relationship = snapshots.find(_.properties.contains(Sc4SubmenuProperties.BuildingSubmenus)).getOrElse(fail("missing relationship patch"))
    val order = snapshots.find(_.properties.contains(Sc4SubmenuProperties.ItemOrder)).getOrElse(fail("missing order patch"))
    assertEquals(relationship.property(Sc4SubmenuProperties.BuildingSubmenus), Some(DbpfPropertyValue.Multi(Vector("0xAAAA0001"))))
    assertEquals(relationship.property(Sc4SubmenuProperties.ItemOrder), None)
    assertEquals(order.property(Sc4SubmenuProperties.ItemOrder), Some(DbpfPropertyValue.Single("0xFFFFFFA0")))
    assertEquals(order.property(Sc4SubmenuProperties.BuildingSubmenus), None)
  }

  test("managed output scope expands satisfied flora assignments through the cycle index") {
    val output = tempFile("managed-flora-output-export.dat")
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620271)
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(root.gid, root.iid))
    val existing = assignment("0xAE352D86", entry, Sc4SubmenuProperties.ItemSubmenuParentId)
    val plan = exportPlan(MenuEditDraft(MenuAssignmentIndex(Vector(existing), Vector.empty)).add("0xAE352D86", entry))

    assertEquals(plan.changedTargets, Vector.empty)

    val missingCycleValidation =
      MenuExportWriter.validate(plan, MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput))
    assert(missingCycleValidation.exists {
      case MenuExportWriteIssue.FloraCycleExpansionRequired(_) => true
      case _                                                   => false
    })

    val result =
      MenuExportWriter
        .write(
          plan,
          output,
          MenuExportWriteOptions(
            floraCycleIndex = Some(FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, member))))),
            scope = MenuExportWriteScope.ManagedOutput
          )
        )
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 2)
    assertEquals(result.assignmentCount, 1)

    val patch = readPatch(output)
    assertEquals(
      patch.targetPairs,
      Vector(
        Hex.u32(root.gid) -> Hex.u32(root.iid),
        Hex.u32(member.gid) -> Hex.u32(member.iid)
      )
    )
  }

  test("blocks flora copies even when the click-cycle index is available") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620271)
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(root.gid, root.iid))
    val existing = assignment("0x9DFA56BB", entry, Sc4SubmenuProperties.ItemSubmenuParentId)
    val plan =
      exportPlan(
        MenuEditDraft(MenuAssignmentIndex(Vector(existing), Vector.empty))
          .copyPreservingSource("0x9DFA56BB", "0xC3E7E858", entry)
      )

    val issues =
      MenuExportWriter.validate(
        plan,
        MenuExportWriteOptions(
          floraCycleIndex = Some(FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, member)))))
        )
      )

    assert(issues.exists {
      case MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(key, parentIds) =>
        key.itemKind == PatchedItemKind.Flora &&
          key.sourcePropertyId == Sc4SubmenuProperties.ItemSubmenuParentId &&
          parentIds == Vector("0x9DFA56BB", "0xC3E7E858")
      case _ => false
    })
    assert(!issues.exists {
      case MenuExportWriteIssue.FloraCycleExpansionRequired(_) => true
      case _                                                   => false
    })
  }

  test("batches flora targets with identical submenu parent and button class into one cohort") {
    val output = tempFile("flora-batch-export.dat")
    val root1 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val member1 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620271)
    val root2 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x4b7c0528)
    val member2 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x4b7c0529)
    val entry1 = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(root1.gid, root1.iid))
    val entry2 = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(root2.gid, root2.iid))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAE352D86", entry1)
      .add("0xAE352D86", entry2)
    val options = MenuExportWriteOptions(
      floraCycleIndex = Some(
        FloraCycleIndex.fromCycles(
          Vector(
            FloraCycle(root1, Vector(root1, member1)),
            FloraCycle(root2, Vector(root2, member2))
          )
        )
      )
    )

    val result =
      MenuExportWriter
        .write(exportPlan(draft), output, options)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 4)
    assertEquals(result.assignmentCount, 2)

    val patch = readPatch(output)
    assertEquals(
      patch.targetPairs,
      Vector(
        Hex.u32(root1.gid) -> Hex.u32(root1.iid),
        Hex.u32(member1.gid) -> Hex.u32(member1.iid),
        Hex.u32(root2.gid) -> Hex.u32(root2.iid),
        Hex.u32(member2.gid) -> Hex.u32(member2.iid)
      )
    )
    assertEquals(patch.assignments.map(_.parentId), Vector("0xAE352D86"))
    assertEquals(patch.assignments.map(_.buttonClass), Vector(Some(ItemButtonClass.FloraItemInSubmenu.id)))
  }

  test("writes network submenu parent with required item button class") {
    val output = tempFile("network-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Network, PatchTargetReference(0x33333333, 0x44444444))
    val plan = exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xCCCC0003", entry))

    MenuExportWriter.write(plan, output).fold(failure => fail(failure.messages.mkString("; ")), identity)

    val patch = readPatch(output)
    assertEquals(patch.targetPairs, Vector(Hex.u32(0x33333333) -> Hex.u32(0x44444444)))
    assertEquals(patch.assignments.map(_.parentId), Vector("0xCCCC0003"))
    assertEquals(patch.assignments.map(_.itemKind), Vector(PatchedItemKind.Network))
    assertEquals(patch.assignments.map(_.buttonClass), Vector(Some(ItemButtonClass.NetworkItemInSubmenu.id)))
    assertEquals(patch.assignments.map(_.sourcePropertyId), Vector(Sc4SubmenuProperties.ItemSubmenuParentId))
  }

  test("writes flora submenu parent for every click-cycle member") {
    val output = tempFile("flora-cycle-export.dat")
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val member1 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620271)
    val member2 = TgiKey(TgiKey.ExemplarType, 0x19620272, 0x19620272)
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(root.gid, root.iid))
    val options = MenuExportWriteOptions(
      floraCycleIndex = Some(FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, member1, member2)))))
    )

    val result =
      MenuExportWriter
        .write(exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAE352D86", entry)), output, options)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 1)
    assertEquals(result.targetCount, 3)
    assertEquals(result.assignmentCount, 1)

    val patch = readPatch(output)
    assertEquals(
      patch.targetPairs,
      Vector(
        Hex.u32(root.gid) -> Hex.u32(root.iid),
        Hex.u32(member1.gid) -> Hex.u32(member1.iid),
        Hex.u32(member2.gid) -> Hex.u32(member2.iid)
      )
    )
    assertEquals(patch.assignments.map(_.parentId), Vector("0xAE352D86"))
    assertEquals(patch.assignments.map(_.itemKind), Vector(PatchedItemKind.Flora))
    assertEquals(patch.assignments.map(_.buttonClass), Vector(Some(ItemButtonClass.FloraItemInSubmenu.id)))
    assertEquals(patch.assignments.map(_.sourcePropertyId), Vector(Sc4SubmenuProperties.ItemSubmenuParentId))
  }

  test("writes flora item order only for the visible representative") {
    val output = tempFile("flora-cycle-order-export.dat")
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448901)
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(root.gid, root.iid))
    val options = MenuExportWriteOptions(
      floraCycleIndex = Some(FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, member)))))
    )
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      .add("0xAE352D86", entry)
      .reorder("0xAE352D86", Vector(entry), Set(entry), Vector(-96))

    val result =
      MenuExportWriter
        .write(exportPlan(draft), output, options)
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.cohortCount, 2)
    assertEquals(result.targetCount, 3)
    assertEquals(result.assignmentCount, 1)

    val snapshots = readSnapshots(output)
    val relationship = snapshots.find(_.properties.contains(Sc4SubmenuProperties.ItemSubmenuParentId)).getOrElse(fail("missing relationship patch"))
    val order = snapshots.find(_.properties.contains(Sc4SubmenuProperties.ItemOrder)).getOrElse(fail("missing order patch"))
    assertEquals(
      SubmenuDefinitions.patchCohort(relationship).map(_.targetPairs),
      Some(Vector(Hex.u32(root.gid) -> Hex.u32(root.iid), Hex.u32(member.gid) -> Hex.u32(member.iid)))
    )
    assertEquals(SubmenuDefinitions.patchCohort(order).map(_.targetPairs), Some(Vector(Hex.u32(root.gid) -> Hex.u32(root.iid))))
    assertEquals(relationship.property(Sc4SubmenuProperties.ItemOrder), None)
    assertEquals(order.property(Sc4SubmenuProperties.ItemOrder), Some(DbpfPropertyValue.Single("0xFFFFFFA0")))
  }

  test("writes single-member flora when a cycle index is available but no cycle is known") {
    val output = tempFile("flora-single-export.dat")
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x55555555, 0x66666666))
    val plan = exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAE352D86", entry))

    val validation = MenuExportWriter.validate(plan, MenuExportWriteOptions(floraCycleIndex = Some(FloraCycleIndex.Empty)))
    assert(!validation.exists {
      case MenuExportWriteIssue.FloraCycleExpansionRequired(_) => true
      case _                                                   => false
    })

    val result =
      MenuExportWriter
        .write(plan, output, MenuExportWriteOptions(floraCycleIndex = Some(FloraCycleIndex.Empty)))
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.targetCount, 1)
    val patch = readPatch(output)
    assertEquals(patch.targetPairs, Vector(Hex.u32(0x55555555) -> Hex.u32(0x66666666)))
    assertEquals(patch.assignments.map(_.buttonClass), Vector(Some(ItemButtonClass.FloraItemInSubmenu.id)))
  }

  test("writes generated entry aliases as native exemplars") {
    val source = tempFile("alias-source.dat")
    val output = tempFile("alias-export.dat")
    val sourceTgi = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val aliasTgi = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5a110001)
    val parentId = 0xAE352D86
    val sourceEntry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(sourceTgi.gid, sourceTgi.iid), Some(4))
    DbpfPackageWriter
      .write(
        source,
        Vector(
          DbpfWritableEntry.Exemplar(
            DbpfExemplarResource(
              sourceTgi,
              TgiKey(0, 0, 0),
              isCohort = false,
              properties = Vector(
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarId, sourceTgi.iid),
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonId, sourceTgi.iid),
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, ItemButtonClass.FloraItemInSubmenu.id),
                DbpfWritableProperty.U32Single(Sc4SubmenuProperties.FloraClusterType, 0x12345678)
              )
            )
          )
        )
      )
      .fold(fail(_), _ => ())
    val alias =
      GeneratedEntryAlias(
        aliasTgi,
        GeneratedEntryAliasSpec(
          sourceEntry = sourceEntry,
          sourceFile = source,
          targetParentId = parentId,
          itemOrder = Some(-96),
          labelHint = "Alias Willow",
          seed = Some("stable-alias")
        )
      )

    val result =
      MenuExportWriter
        .write(MenuExportPlan(Vector.empty, Vector.empty), output, generatedAliases = Vector(alias))
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.resourceCount, 1)
    assertEquals(result.generatedButtonCount, 0)
    assertEquals(result.generatedAliasCount, 1)
    val snapshot =
      DbpfIndexReader
        .readExemplarSnapshots(
          output,
          Set(
            Sc4SubmenuProperties.ExemplarId,
            Sc4SubmenuProperties.ExemplarName,
            Sc4SubmenuProperties.ItemSubmenuParentId,
            Sc4SubmenuProperties.ItemButtonId,
            Sc4SubmenuProperties.ItemButtonClass,
            Sc4SubmenuProperties.ItemOrder,
            Sc4SubmenuProperties.FloraClusterType
          )
        )
        .fold(diagnostic => fail(diagnostic.message), identity)
        .find(_.entryTgi == aliasTgi)
        .getOrElse(fail("missing generated alias exemplar"))
    assertEquals(snapshot.isCohort, false)
    assertEquals(snapshot.property(Sc4SubmenuProperties.ExemplarId), Some(DbpfPropertyValue.Single(aliasTgi.instanceHex)))
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemButtonId), Some(DbpfPropertyValue.Single(aliasTgi.instanceHex)))
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemButtonClass), Some(DbpfPropertyValue.Single("0x00000004")))
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemSubmenuParentId), Some(DbpfPropertyValue.Single(Hex.u32(parentId))))
    assertEquals(snapshot.property(Sc4SubmenuProperties.ItemOrder), Some(DbpfPropertyValue.Single("0xFFFFFFA0")))
    assertEquals(snapshot.property(Sc4SubmenuProperties.FloraClusterType), Some(DbpfPropertyValue.Single("0x12345678")))
  }

  test("preserves a selected duplicate occurrence inside one source DBPF") {
    val source = tempFile("alias-duplicate-source.dat")
    val sourceTgi = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val sourceEntry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(sourceTgi.gid, sourceTgi.iid), Some(4))

    def exemplar(clusterType: Int): Exemplar =
      Exemplar(
        Tgi(0, 0, 0),
        isCohort = false,
        props = Map(
          UInt(Sc4SubmenuProperties.ExemplarId) -> DbpfProperty(UInt(sourceTgi.iid))(using DbpfProperty.ValueType.Uint32),
          UInt(Sc4SubmenuProperties.FloraClusterType) -> DbpfProperty(UInt(clusterType))(using DbpfProperty.ValueType.Uint32)
        )
      )

    DbpfFile.write(
      Vector(
        BufferedEntry(Tgi(sourceTgi.tid, sourceTgi.gid, sourceTgi.iid), exemplar(0x11111111), compressed = false),
        BufferedEntry(Tgi(sourceTgi.tid, sourceTgi.gid, sourceTgi.iid), exemplar(0x22222222), compressed = false)
      ),
      source.toFile
    )

    def generatedClusterType(sourceEntryOrdinal: Option[Int]): DbpfProperty.PropertyList[?] =
      val alias =
        GeneratedEntryAlias(
          TgiKey(TgiKey.ExemplarType, sourceTgi.gid, 0x5a110001),
          GeneratedEntryAliasSpec(
            sourceEntry = sourceEntry,
            sourceFile = source,
            targetParentId = 0xAE352D86,
            itemOrder = Some(-96),
            labelHint = "Alias Willow",
            seed = Some("duplicate-source"),
            sourceEntryOrdinal = sourceEntryOrdinal
          )
        )
      alias.writableEntries.fold(fail(_), identity).collectFirst {
        case DbpfWritableEntry.NativeExemplar(_, generated) => generated.properties(UInt(Sc4SubmenuProperties.FloraClusterType))
      }.getOrElse(fail("missing generated alias exemplar"))

    assertEquals(
      generatedClusterType(Some(0)),
      DbpfProperty(UInt(0x11111111))(using DbpfProperty.ValueType.Uint32)
    )
    assertEquals(
      generatedClusterType(None),
      DbpfProperty(UInt(0x22222222))(using DbpfProperty.ValueType.Uint32)
    )
  }

  test("blocks write-unsafe draft operations") {
    val flora = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x55555555, 0x66666666), Some(4))
    val network = MenuEntryRef(PatchedItemKind.Network, PatchTargetReference(0x77777777, 0x88888888))
    val existing = assignment("0xAAAA0001", flora, Sc4SubmenuProperties.ItemSubmenuParentId)

    val floraIssues = MenuExportWriter.validate(exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", flora)))
    assert(floraIssues.exists {
      case MenuExportWriteIssue.FloraCycleExpansionRequired(_) => true
      case _                                                   => false
    })

    val clearIssues = MenuExportWriter.validate(exportPlan(MenuEditDraft(MenuAssignmentIndex(Vector(existing), Vector.empty)).remove("0xAAAA0001", flora)))
    assert(clearIssues.exists {
      case MenuExportWriteIssue.ClearAllParentsUnsupported(_) => true
      case _                                                  => false
    })

    val networkCopyIssues =
      MenuExportWriter.validate(exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0xAAAA0001", "0xBBBB0002", network)))
    assert(networkCopyIssues.exists {
      case MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(_, _) => true
      case _                                                               => false
    })
    assert(networkCopyIssues.map(_.message).exists(_.contains("single parent")))

    val orderIssues =
      MenuExportWriter.validate(exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).reorder("0xAAAA0001", Vector(network), Set(network))))
    assertEquals(orderIssues, Vector.empty)
  }

  test("blocks conflicting order hints for the same exemplar") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val filler = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x33333333, 0x44444444))
    val base = MenuAssignmentIndex(
      Vector(
        assignment("0xAAAA0001", entry, Sc4SubmenuProperties.BuildingSubmenus),
        assignment("0xBBBB0002", entry, Sc4SubmenuProperties.BuildingSubmenus)
      ),
      Vector.empty
    )
    val plan = exportPlan(
      MenuEditDraft(base)
        .reorder("0xAAAA0001", Vector(entry), Set(entry))
        .reorder("0xBBBB0002", Vector(filler, entry), Set(entry))
    )

    assert(MenuExportWriter.validate(plan).exists {
      case MenuExportWriteIssue.PlanIssue(MenuExportIssue.MultipleOrderHints(_, _)) => true
      case _                                                                       => false
    })
  }

  test("uses fixed exemplar patch group id and avoids reserved cohort instance ids") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222))
    val plan = exportPlan(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val firstPatch =
      MenuExportWriter.buildPatches(plan).fold(issues => fail(issues.map(_.message).mkString("; ")), _.head)
    val secondPatch =
      MenuExportWriter
        .buildPatches(plan, MenuExportWriteOptions(reservedTgis = Set(firstPatch.entryTgi)))
        .fold(issues => fail(issues.map(_.message).mkString("; ")), _.head)

    assertEquals(firstPatch.entryTgi.gid, GeneratedPatchIds.ExemplarPatchGroupId)
    assertEquals(secondPatch.entryTgi.gid, GeneratedPatchIds.ExemplarPatchGroupId)
    assertNotEquals(firstPatch.entryTgi, secondPatch.entryTgi)
  }

  private def readPatch(output: Path) =
    readPatches(output).headOption.getOrElse(fail("expected patch cohort"))

  private def readPatches(output: Path) =
    readSnapshots(output).flatMap(SubmenuDefinitions.patchCohort)

  private def readSnapshots(output: Path) =
    DbpfIndexReader
      .readExemplarSnapshots(output, SubmenuPackageDiscovery.InterestingProperties)
      .fold(diagnostic => fail(diagnostic.message), identity)

  private def tempFile(name: String): Path =
    Files.createTempDirectory("sc4-menu-export-writer").resolve(name)

  private def assignment(parentId: String, entry: MenuEntryRef, sourcePropertyId: Int): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = sourcePropertyId
    )

  private def orderPatch(entry: MenuEntryRef, order: Int): MenuEntryOrderPatch =
    MenuEntryOrderPatch(
      target = entry.target,
      order = order,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 2),
      patchFile = Path.of("source.dat")
    )

  private def exportPlan(draft: MenuEditDraft): MenuExportPlan =
    MenuExportPlan.fromDraft(draft)
end MenuExportWriterSuite
