package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.menu.{
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEditOperation,
  MenuEntryAssignment,
  MenuEntryOrderPatch,
  MenuEntryRef,
  MenuExportBaseState,
  MenuExportIssue,
  MenuExportOrderHint,
  MenuExportPlan,
  PatchTargetReference,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuEntryIndex,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.PluginFileState

import java.nio.file.Path

class MenuExportPlanSuite extends munit.FunSuite:
  test("plans an added implicit building relationship with submenu patch property defaults") {
    val entry = buildingEntry()
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))

    assertEquals(plan.changedTargets.size, 1)
    assertEquals(plan.addedAssignmentCount, 1)
    assertEquals(plan.removedAssignmentCount, 0)
    assertEquals(plan.changedTargets.head.key.entry, entry)
    assertEquals(plan.changedTargets.head.key.sourcePropertyId, Sc4SubmenuProperties.BuildingSubmenus)
    assertEquals(plan.changedTargets.head.baseParents, Vector.empty)
    assertEquals(plan.changedTargets.head.desiredParents, Vector("0xAAAA0001"))
    assertEquals(plan.changedTargets.head.relationshipTouched, true)
    assertEquals(plan.issues, Vector.empty)
  }

  test("plans copy from an implicit source as two explicit desired parents") {
    val entry = buildingEntry()
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)
    val plan = MenuExportPlan.fromDraft(draft)

    assertEquals(plan.changedTargets.size, 1)
    assertEquals(plan.changedTargets.head.addedParents, Vector("0xAAAA0001", "0xBBBB0002"))
    assertEquals(plan.changedTargets.head.desiredParents, Vector("0xAAAA0001", "0xBBBB0002"))
    assertEquals(plan.changedTargets.head.relationshipTouched, true)
  }

  test("copy from one implicit building parent preserves other implicit parents in the explicit patch") {
    val entry = buildingEntry()
    val vanillaEntries =
      VanillaMenuEntryIndex(
        entries = Vector(
          vanillaEntry("0xAAAA0001", entry),
          vanillaEntry("0xCCCC0003", entry)
        ),
        overwrittenEntries = Vector.empty,
        blockedEntries = Vector.empty,
        diagnostics = Vector.empty
      )
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)
    val plan = MenuExportPlan.fromDraft(
      draft,
      MenuExportBaseState.fromIndexAndImplicitEntries(MenuAssignmentIndex.Empty, vanillaEntries)
    )
    val target = plan.changedTargets.head

    assertEquals(target.key.sourcePropertyId, Sc4SubmenuProperties.BuildingSubmenus)
    assertEquals(target.baseParents, Vector("0xAAAA0001", "0xCCCC0003"))
    assertEquals(target.addedParents, Vector("0xBBBB0002"))
    assertEquals(target.desiredParents, Vector("0xAAAA0001", "0xCCCC0003", "0xBBBB0002"))
    assertEquals(target.relationshipTouched, true)
  }

  test("removing one implicit building parent preserves the remaining implicit parents in the explicit patch") {
    val entry = buildingEntry()
    val water = "0x00000039"
    val garbage = "0x00000040"
    val vanillaEntries =
      VanillaMenuEntryIndex(
        entries = Vector(
          vanillaEntry(water, entry),
          vanillaEntry(garbage, entry)
        ),
        overwrittenEntries = Vector.empty,
        blockedEntries = Vector.empty,
        diagnostics = Vector.empty
      )
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).remove(garbage, entry)
    val plan = MenuExportPlan.fromDraft(
      draft,
      MenuExportBaseState.fromIndexAndImplicitEntries(MenuAssignmentIndex.Empty, vanillaEntries)
    )
    val target = plan.changedTargets.head

    assertEquals(target.key.sourcePropertyId, Sc4SubmenuProperties.BuildingSubmenus)
    assertEquals(target.baseParents, Vector(water, garbage))
    assertEquals(target.removedParents, Vector(garbage))
    assertEquals(target.addedParents, Vector.empty)
    assertEquals(target.desiredParents, Vector(water))
    assertEquals(target.relationshipTouched, true)
    assertEquals(plan.issues, Vector.empty)
  }

  test("implicit parents do not override an existing explicit relationship baseline") {
    val entry = buildingEntry()
    val base = assignmentIndex(assignment("0xBBBB0002", entry))
    val vanillaEntries =
      VanillaMenuEntryIndex(
        entries = Vector(
          vanillaEntry("0xAAAA0001", entry),
          vanillaEntry("0xCCCC0003", entry)
        ),
        overwrittenEntries = Vector.empty,
        blockedEntries = Vector.empty,
        diagnostics = Vector.empty
      )
    val draft = MenuEditDraft(base).move("0xBBBB0002", "0xDDDD0004", entry)
    val plan = MenuExportPlan.fromDraft(draft, MenuExportBaseState.fromIndexAndImplicitEntries(base, vanillaEntries))
    val target = plan.changedTargets.head

    assertEquals(target.baseParents, Vector("0xBBBB0002"))
    assertEquals(target.removedParents, Vector("0xBBBB0002"))
    assertEquals(target.addedParents, Vector("0xDDDD0004"))
    assertEquals(target.desiredParents, Vector("0xDDDD0004"))
  }

  test("plans copy source removal as a single remaining target parent") {
    val entry = buildingEntry(buttonClass = Some(8))
    val base = assignmentIndex(assignment("0xAAAA0001", entry))
    val draft = MenuEditDraft(base)
      .copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)
      .remove("0xAAAA0001", entry)
    val target = MenuExportPlan.fromDraft(draft).changedTargets.head

    assertEquals(target.baseParents, Vector("0xAAAA0001"))
    assertEquals(target.removedParents, Vector("0xAAAA0001"))
    assertEquals(target.addedParents, Vector("0xBBBB0002"))
    assertEquals(target.desiredParents, Vector("0xBBBB0002"))
  }

  test("plans moving an existing assignment by preserving the original patched property") {
    val entry = buildingEntry(buttonClass = Some(8))
    val base = assignmentIndex(
      assignment("0xAAAA0001", entry, sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId)
    )
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", entry))
    val target = plan.changedTargets.head

    assertEquals(target.key.sourcePropertyId, Sc4SubmenuProperties.ItemSubmenuParentId)
    assertEquals(target.sourcePatchFiles, Vector(Path.of("source.dat")))
    assertEquals(target.removedParents, Vector("0xAAAA0001"))
    assertEquals(target.addedParents, Vector("0xBBBB0002"))
    assertEquals(target.desiredParents, Vector("0xBBBB0002"))
    assertEquals(target.relationshipTouched, true)
  }

  test("ignores building button class when comparing Building Submenus export state") {
    val legacyEntry = buildingEntry(buttonClass = None)
    val scannedEntry = buildingEntry(buttonClass = Some(8))
    val base = assignmentIndex(assignment("0xBBBB0002", scannedEntry, sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", legacyEntry))
    val target = plan.targets.head

    assertEquals(plan.targets.size, 1)
    assertEquals(plan.changedTargets, Vector.empty)
    assertEquals(plan.satisfiedTargets, Vector(target))
    assertEquals(target.baseParents, Vector("0xBBBB0002"))
    assertEquals(target.desiredParents, Vector("0xBBBB0002"))
  }

  test("can move legacy building entries whose scanned Building Submenus assignment has a button class") {
    val legacyEntry = buildingEntry(buttonClass = None)
    val scannedEntry = buildingEntry(buttonClass = Some(8))
    val base = assignmentIndex(assignment("0xAAAA0001", scannedEntry, sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", legacyEntry))
    val target = plan.changedTargets.head

    assertEquals(target.key.entry, legacyEntry)
    assertEquals(target.removedParents, Vector("0xAAAA0001"))
    assertEquals(target.addedParents, Vector("0xBBBB0002"))
    assertEquals(target.desiredParents, Vector("0xBBBB0002"))
  }

  test("plans removal of the last existing assignment and flags writer-clear semantics") {
    val entry = floraEntry()
    val base = assignmentIndex(assignment("0xAAAA0001", entry, sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).remove("0xAAAA0001", entry))
    val target = plan.changedTargets.head

    assertEquals(target.baseParents, Vector("0xAAAA0001"))
    assertEquals(target.desiredParents, Vector.empty)
    assertEquals(target.removedParents, Vector("0xAAAA0001"))
    assert(plan.issues.exists {
      case MenuExportIssue.ClearsAllParents(key) => key == target.key
      case _                                     => false
    })
  }

  test("plans order hints for existing relationships without parent changes") {
    val entry = buildingEntry()
    val base = assignmentIndex(assignment("0xAAAA0001", entry))
    val draft = MenuEditDraft(base).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96))
    val target = MenuExportPlan.fromDraft(draft).changedTargets.head

    assertEquals(target.addedParents, Vector.empty)
    assertEquals(target.removedParents, Vector.empty)
    assertEquals(target.baseItemOrder, None)
    assertEquals(target.orderHints, Vector(MenuExportOrderHint("0xAAAA0001", -96)))
    assertEquals(target.relationshipTouched, false)
    assertEquals(target.writesRelationship, false)
  }

  test("plans order-only vanilla entries without inventing submenu parents") {
    val entry = buildingEntry()
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96))
    val target = MenuExportPlan.fromDraft(draft).changedTargets.head

    assertEquals(target.baseParents, Vector.empty)
    assertEquals(target.desiredParents, Vector.empty)
    assertEquals(target.orderHints, Vector(MenuExportOrderHint("0xAAAA0001", -96)))
    assertEquals(target.relationshipTouched, false)
  }

  test("treats scanned item order patches as satisfying managed reorder intent") {
    val entry = floraEntry()
    val base = MenuAssignmentIndex(
      assignments = Vector.empty,
      invalidAssignments = Vector.empty,
      orderPatches = Vector(orderPatch(entry, -96))
    )
    val draft = MenuEditDraft(base).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96))
    val plan = MenuExportPlan.fromDraft(draft)
    val target = plan.targets.head

    assertEquals(plan.changedTargets, Vector.empty)
    assertEquals(plan.satisfiedTargets, Vector(target))
    assertEquals(target.baseItemOrder, Some(-96))
    assertEquals(target.orderHints, Vector(MenuExportOrderHint("0xAAAA0001", -96)))
  }

  test("reports conflicting order hints even when one value matches scanned base order") {
    val entry = floraEntry()
    val filler = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x55555555, 0x66666666), Some(4))
    val base = MenuAssignmentIndex(
      assignments = Vector.empty,
      invalidAssignments = Vector.empty,
      orderPatches = Vector(orderPatch(entry, -96))
    )
    val draft = MenuEditDraft(base)
      .reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96))
      .reorder("0xBBBB0002", Vector(filler, entry), Set(entry), Vector(-96, -95))
    val plan = MenuExportPlan.fromDraft(draft)

    assertEquals(plan.changedTargets, Vector.empty)
    assert(plan.issues.exists {
      case MenuExportIssue.MultipleOrderHints(_, _) => true
      case _                                        => false
    })
  }

  test("cached export base state matches uncached planning for parent and source-file order") {
    val entry = buildingEntry()
    val base = assignmentIndex(
      assignment("0xBBBB0002", entry, sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus, file = "first.dat"),
      assignment("0xAAAA0001", entry, sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus, file = "second.dat"),
      assignment("0xCCCC0003", entry, sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus, file = "first.dat")
    )
    val draft = MenuEditDraft(base).reorder("0xAAAA0001", Vector(entry), Set(entry), Vector(-96))

    val uncached = MenuExportPlan.fromDraft(draft)
    val cached = MenuExportPlan.fromDraft(draft, MenuExportBaseState.fromIndex(base))

    assertEquals(cached, uncached)
    assertEquals(cached.targets.head.baseParents, Vector("0xBBBB0002", "0xAAAA0001", "0xCCCC0003"))
    assertEquals(cached.targets.head.sourcePatchFiles, Vector(Path.of("first.dat"), Path.of("second.dat")))
  }

  test("cached export base state preserves source-property selection order") {
    val entry = buildingEntry(buttonClass = Some(8))
    val base = assignmentIndex(
      assignment("0xAAAA0001", entry, sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId, file = "item-submenu.dat"),
      assignment("0xAAAA0001", entry, sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus, file = "building-submenus.dat")
    )
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", entry)

    val uncached = MenuExportPlan.fromDraft(draft)
    val cached = MenuExportPlan.fromDraft(draft, MenuExportBaseState.fromIndex(base))

    assertEquals(cached, uncached)
    assertEquals(cached.changedTargets.head.key.sourcePropertyId, Sc4SubmenuProperties.ItemSubmenuParentId)
    assertEquals(cached.changedTargets.head.sourcePatchFiles, Vector(Path.of("item-submenu.dat")))
  }

  test("plans many satisfied copy intents without scanning the whole parent bucket per operation") {
    val sourceParent = "0xAAAA0001"
    val targetParent = "0xBBBB0002"
    val entryCount = 5000
    val scannedEntries =
      (0 until entryCount).toVector.map { index =>
        buildingEntry(buttonClass = Some(8)).copy(target = PatchTargetReference(0x11110000 + index, 0x22220000 + index))
      }
    val draftEntries = scannedEntries.map(_.copy(buttonClass = None))
    val baseAssignments =
      scannedEntries.flatMap(entry => Vector(assignment(sourceParent, entry), assignment(targetParent, entry)))
    val base = MenuAssignmentIndex(baseAssignments, Vector.empty)
    val operations =
      draftEntries.flatMap(entry => Vector(MenuEditOperation.CopySource(sourceParent, entry), MenuEditOperation.CopyTo(targetParent, entry)))
    val draft = MenuEditDraft(base, operations)
    val baseState = MenuExportBaseState.fromIndex(base)

    val started = System.nanoTime()
    val plan = MenuExportPlan.fromDraft(draft, baseState)
    val elapsedMillis = (System.nanoTime() - started) / 1000000L

    assertEquals(plan.targets.size, entryCount)
    assertEquals(plan.changedTargets, Vector.empty)
    assertEquals(plan.issues, Vector.empty)
    assert(plan.targets.forall(_.desiredParents == Vector(sourceParent, targetParent)))
    assert(
      elapsedMillis < 3000,
      s"expected large satisfied export plan to stay below 3s, took ${elapsedMillis}ms"
    )
  }

  test("cached export base state preserves order-patch and issue generation") {
    val unknown = MenuEntryRef(PatchedItemKind.Unknown, PatchTargetReference(0x77777777, 0x88888888), Some(4))
    val base = MenuAssignmentIndex(
      assignments = Vector(assignment("0xAAAA0001", unknown, sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId)),
      invalidAssignments = Vector.empty,
      orderPatches = Vector(orderPatch(unknown, -96))
    )
    val draft = MenuEditDraft(base)
      .remove("0xAAAA0001", unknown)
      .reorder("0xAAAA0001", Vector(unknown), Set(unknown), Vector(-95))
      .reorder("0xBBBB0002", Vector(unknown), Set(unknown), Vector(-94))

    val uncached = MenuExportPlan.fromDraft(draft)
    val cached = MenuExportPlan.fromDraft(draft, MenuExportBaseState.fromIndex(base))

    assertEquals(cached, uncached)
    assert(cached.issues.exists {
      case MenuExportIssue.ClearsAllParents(_) => true
      case _                                   => false
    })
    assert(cached.issues.exists {
      case MenuExportIssue.UnknownItemKind(_) => true
      case _                                  => false
    })
    assert(cached.issues.exists {
      case MenuExportIssue.MultipleOrderHints(_, _) => true
      case _                                        => false
    })
  }

  private def assignmentIndex(assignments: MenuEntryAssignment*): MenuAssignmentIndex =
    MenuAssignmentIndex(assignments.toVector, Vector.empty)

  private def assignment(
      parentId: String,
      entry: MenuEntryRef,
      sourcePropertyId: Int = Sc4SubmenuProperties.BuildingSubmenus,
      file: String = "source.dat"
  ): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of(file),
      sourcePropertyId = sourcePropertyId
    )

  private def orderPatch(entry: MenuEntryRef, order: Int): MenuEntryOrderPatch =
    MenuEntryOrderPatch(
      target = entry.target,
      order = order,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 2),
      patchFile = Path.of("orders.dat")
    )

  private def vanillaEntry(parentId: String, entry: MenuEntryRef): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = parentId,
      itemKind = entry.itemKind,
      placement = VanillaMenuPlacement(
        menuId = parentId,
        menuLabel = parentId,
        source = VanillaMenuPlacementSource.OccupantGroups,
        sourceValue = parentId
      ),
      targetTgi = entry.targetTgi,
      sourcePath = Path.of("plugin.dat"),
      sourceFile = Path.of("plugin.dat"),
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = Sc4SubmenuProperties.OccupantGroups,
      displayProperties = Map.empty,
      entryOrdinal = 0
    )

  private def buildingEntry(buttonClass: Option[Int] = None): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), buttonClass)

  private def floraEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x33333333, 0x44444444), Some(4))
end MenuExportPlanSuite
