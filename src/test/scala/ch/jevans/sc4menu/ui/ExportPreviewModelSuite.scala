package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{
  EntryDisplay,
  EntryDisplayKey,
  EntryDisplayResolution,
  MenuAssignmentIndex,
  MenuButtonExportPlan,
  MenuButtonExportTargetPlan,
  MenuButtonRef,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryOrderPatch,
  MenuEntryRef,
  MenuExportPlan,
  PatchTargetReference,
  PatchedItemKind,
  GeneratedMenuButton,
  GeneratedMenuButtonSpec
}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.managed.{
  ManagedDisplayResourceEdit,
  ManagedGeneratedMenuButton,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState,
  ManagedResourceOutputFindings,
  ManagedResourceOutputKey
}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceConflict, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.{
  ExportPreviewDisplayResolution,
  ExportPreviewGeneratedButtonState,
  ExportPreviewIntentResolver,
  ExportPreviewModel,
  ExportPreviewResourceState
}

import java.nio.file.Path
import java.time.Instant

class ExportPreviewModelSuite extends munit.FunSuite:
  override def beforeEach(context: BeforeEach): Unit =
    I18n.setLanguageTag("en")

  test("summarizes move plan with readable menu labels and searchable target details") {
    val entry = buildingEntry()
    val base = assignmentIndex(assignment("0xAAAA0001", entry))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", entry))
    val preview = ExportPreviewModel.fromPlan(plan, _ => "Small Fire Station", parentLabel)
    val row = preview.rows.head

    assertEquals(preview.stats.changedTargets, 1)
    assertEquals(preview.stats.addedAssignments, 1)
    assertEquals(preview.stats.removedAssignments, 1)
    assertEquals(row.changeLabel, "Move")
    assertEquals(row.currentMenuLabel, "Fire")
    assertEquals(row.plannedMenuLabel, "Fire Large")
    assert(row.searchText.contains("small fire station"))
    assert(row.searchText.contains("0x6534284a-0x11111111-0x22222222"))
  }

  test("refreshes entry labels without changing preview stats or non-entry rows") {
    val entry = buildingEntry()
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry))
    val preview = ExportPreviewModel.fromPlan(plan, _ => entry.targetTgi.display, parentLabel)

    val relabeled = preview.withEntryLabels(_ => "Small Fire Station")

    assertEquals(relabeled.stats, preview.stats)
    assertEquals(relabeled.rows.map(_.entryLabel), Vector("Small Fire Station"))
    assertEquals(preview.rows.map(_.entryLabel), Vector(entry.targetTgi.display))
    assertEquals(relabeled.buttonRows, preview.buttonRows)
    assertEquals(relabeled.generatedButtonRows, preview.generatedButtonRows)
    assertEquals(relabeled.resourceRows, preview.resourceRows)
  }

  test("marks removal of final parent as a preview issue") {
    val entry = floraEntry()
    val base = assignmentIndex(assignment("0xAAAA0001", entry, Sc4SubmenuProperties.ItemSubmenuParentId))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).remove("0xAAAA0001", entry))
    val preview = ExportPreviewModel.fromPlan(plan, _ => "Poplars evergreen", parentLabel)
    val row = preview.rows.head

    assertEquals(preview.stats.issues, 1)
    assertEquals(row.changeLabel, "Unassign")
    assertEquals(row.issueLabels, Vector("clears all explicit menu parents; implicit placement may still apply"))
  }

  test("renders order-only draft as reorder without invented menu parents") {
    val entry = buildingEntry()
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).reorder("0xAAAA0001", Vector(entry), Set(entry)))
    val row = ExportPreviewModel.fromPlan(plan, _ => "Dirty Alley 1x1", parentLabel).rows.head

    assertEquals(row.changeLabel, "Reorder")
    assertEquals(row.currentMenuLabel, "No explicit assignment")
    assertEquals(row.plannedMenuLabel, "No explicit assignment")
    assertEquals(row.orderLabel, "1 in Fire")
  }

  test("renders button order changes with the same position and menu label style") {
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x9007891e)
    val buttonTarget =
      MenuButtonExportTargetPlan(
        button = MenuButtonRef(buttonTgi),
        targetTgi = buttonTgi,
        buttonId = Some("0x9007891E"),
        sourceFile = Path.of("buttons.dat"),
        baseParentId = Some("0xAAAA0001"),
        desiredParentId = Some("0x9007891E"),
        baseItemOrder = Some(0),
        desiredItemOrder = Some(3),
        relationshipTouched = false,
        orderTouched = true
      )
    val preview =
      ExportPreviewModel.fromPlan(
        MenuExportPlan(Vector.empty, Vector.empty),
        _ => "unused",
        parentLabel,
        buttonPlan = MenuButtonExportPlan(Vector(buttonTarget)),
        buttonLabel = _ => "Gas & Service Stations"
      )

    assertEquals(preview.buttonRows.head.notesLabel, "4 in JasonCW CS$")
  }

  test("does not duplicate parent ID when menu label already includes it") {
    val entry = buildingEntry()
    val base = assignmentIndex(assignment("0x9007891E", entry))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).copyPreservingSource("0x9007891E", "0xBBBB0002", entry))
    val row = ExportPreviewModel.fromPlan(plan, _ => "JasonCW CS$", parentLabel).rows.head

    assertEquals(row.currentMenus.head.display, "JasonCW CS$")
    assertEquals(row.currentMenus.head.detail, "JasonCW CS$ (0x9007891E)")
  }

  test("managed row metric collapses multi-parent copy rows while assignment count stays exact") {
    val entry = buildingEntry()
    val plan =
      MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry))
    val preview = ExportPreviewModel.fromPlan(plan, _ => "Small Fire Station", parentLabel)

    assertEquals(preview.rows.size, 1)
    assertEquals(preview.stats.changedTargets, 1)
    assertEquals(preview.stats.managedRows, 1)
    assertEquals(preview.stats.addedAssignments, 2)
  }

  test("uses resolved display labels for restored managed draft targets") {
    val entry = buildingEntry()
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val displays = EntryDisplayResolution(
      Map(EntryDisplayKey(entry.itemKind, entry.targetTgi) -> entryDisplay(entry, "Small Fire Station")),
      Vector.empty
    )

    val resolution = ExportPreviewDisplayResolution.fromDisplays(plan, displays)
    val row =
      ExportPreviewModel
        .fromPlan(plan, entry => resolution.labelFor(entry).getOrElse(entry.targetTgi.display), parentLabel)
        .rows
        .head

    assertEquals(row.entryLabel, "Small Fire Station")
    assert(row.searchText.contains("small fire station"))
  }

  test("includes satisfied managed targets for optional inspection") {
    val entry = buildingEntry()
    val base = assignmentIndex(assignment("0xBBBB0002", entry))
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", entry)
    val plan = MenuExportPlan.fromDraft(draft)
    val intentResolver = ExportPreviewIntentResolver.fromDraft(draft)
    val preview = ExportPreviewModel.fromPlan(plan, _ => "Small Fire Station", parentLabel, intentResolver.labelsFor)
    val row = preview.rows.head

    assertEquals(preview.stats.changedTargets, 0)
    assertEquals(preview.stats.satisfiedTargets, 1)
    assert(row.isSatisfied)
    assertEquals(row.stateLabel, "Satisfied")
    assertEquals(row.changeLabel, "Move")
    assertEquals(row.unmanagedMenuLabel, "Fire Large")
    assertEquals(row.currentMenuLabel, "Fire Large")
    assertEquals(row.plannedMenuLabel, "Fire Large")
    assert(row.searchText.contains("satisfied"))
    assert(row.searchText.contains("move"))
  }

  test("shows unmanaged source location for satisfied managed moves") {
    val entry = buildingEntry()
    val installed = assignmentIndex(assignment("0xBBBB0002", entry, patchFile = Path.of("zz_sc4-menu-builder", "managed.dat")))
    val unmanaged = assignmentIndex(assignment("0xAAAA0001", entry, patchFile = Path.of("source.dat")))
    val draft = MenuEditDraft(installed).move("0xAAAA0001", "0xBBBB0002", entry)
    val plan = MenuExportPlan.fromDraft(draft)
    val intentResolver = ExportPreviewIntentResolver.fromDraft(draft)
    val row =
      ExportPreviewModel
        .fromPlan(plan, _ => "Small Fire Station", parentLabel, intentResolver.labelsFor, Some(unmanaged))
        .rows
        .head

    assert(row.isSatisfied)
    assertEquals(row.intentLabel, "Move")
    assertEquals(row.unmanagedMenuLabel, "Fire")
    assertEquals(row.currentMenuLabel, "Fire Large")
    assertEquals(row.plannedMenuLabel, "Fire Large")
    assert(row.searchText.contains("fire"))
  }

  test("summarizes satisfied move and order intent from draft operations") {
    val first = buildingEntry()
    val base = MenuAssignmentIndex(
      assignments = Vector(assignment("0xBBBB0002", first)),
      invalidAssignments = Vector.empty,
      orderPatches = Vector(orderPatch(first, -96))
    )
    val draft = MenuEditDraft(base)
      .move("0xAAAA0001", "0xBBBB0002", first)
      .reorder("0xBBBB0002", Vector(first), Set(first), Vector(-96))
    val plan = MenuExportPlan.fromDraft(draft)
    val intentResolver = ExportPreviewIntentResolver.fromDraft(draft)
    val row = ExportPreviewModel.fromPlan(plan, _ => "Small Fire Station", parentLabel, intentResolver.labelsFor).rows.head

    assert(row.isSatisfied)
    assertEquals(row.intentLabel, "Move + Order")
  }

  test("shows unknown menu IDs only in details when no display label is available") {
    val entry = buildingEntry()
    val base = assignmentIndex(assignment("0xCCCC0003", entry))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).move("0xCCCC0003", "0xBBBB0002", entry))
    val row = ExportPreviewModel.fromPlan(plan, _ => "Small Fire Station", parentLabel).rows.head

    assertEquals(row.currentMenuLabel, "Unknown Menu")
    assertEquals(row.currentMenus.head.detail, "Unknown Menu (0xCCCC0003)")
  }

  test("includes display resource edits as export preview rows") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val resourceEdit = ManagedDisplayResourceEdit(
      changeId = "resource",
      target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Small Fire Station")),
      binding = DisplayResourceBinding(target),
      edits = Vector(
        DisplayResourceEdit.Text(DisplayTextField.Name, "Small Fire Station Deluxe"),
        DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3))
      )
    )

    val preview =
      ExportPreviewModel.fromPlan(
        MenuExportPlan(Vector.empty, Vector.empty),
        _ => "unused",
        parentLabel,
        resourceEdits = Vector(resourceEdit)
      )
    val row = preview.resourceRows.head

    assertEquals(preview.stats.resourceEdits, 1)
    assertEquals(preview.isEmpty, false)
    assertEquals(row.stateLabel, "Pending")
    assertEquals(row.intentLabel, "Edit Resources")
    assertEquals(row.entryLabel, "Small Fire Station")
    assertEquals(row.notesLabel, "Name, Icon")
    assert(row.searchText.contains("small fire station deluxe"))
    assert(row.searchText.contains(target.display.toLowerCase(java.util.Locale.ROOT)))
  }

  test("marks display resource preview rows as satisfied when managed output is current") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val resourceEdit = ManagedDisplayResourceEdit(
      changeId = "resource",
      target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Small Fire Station")),
      binding = DisplayResourceBinding(target),
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Small Fire Station Deluxe"))
    )
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.Current,
        Vector.empty,
        Vector.empty,
        managedChangeCount = 1,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true
      )

    val preview =
      ExportPreviewModel.fromPlan(
        MenuExportPlan(Vector.empty, Vector.empty),
        _ => "unused",
        parentLabel,
        resourceEdits = Vector(resourceEdit),
        managedHealth = health
      )
    val row = preview.resourceRows.head

    assertEquals(preview.stats.resourceEdits, 0)
    assertEquals(preview.stats.satisfiedTargets, 1)
    assertEquals(row.stateLabel, "Satisfied")
    assertEquals(row.isSatisfied, true)
  }

  test("keeps unrelated project diagnostics on dedicated health rows") {
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.NeedsAttention,
        Vector(ManagedProjectHealthIssue.ProjectDiagnostic("Generated alias source is unavailable")),
        Vector.empty,
        managedChangeCount = 2,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true
      )

    assertEquals(
      ExportPreviewGeneratedButtonState.fromHealth(health, changeId = "button", buttonTgi = TgiKey(TgiKey.ExemplarType, 1, 2), updatedAt = None),
      ExportPreviewGeneratedButtonState.Satisfied
    )
    assertEquals(
      ExportPreviewResourceState.fromHealth(health, expectedKeys = Set.empty, editUpdatedAt = None),
      ExportPreviewResourceState.Satisfied
    )
  }

  test("does not fan unrelated resource findings into a row without planned output keys") {
    val unrelatedKey = ManagedResourceOutputKey.LText(TgiKey(TgiKey.LTextType, 0x53434d42, 0x10000001))
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.NeedsAttention,
        Vector(
          ManagedProjectHealthIssue.StaleResourceOutput(1),
          ManagedProjectHealthIssue.ExternalResourceOverride(unrelatedKey, Vector(Path.of("managed.dat")), Vector(Path.of("override.dat")))
        ),
        Vector.empty,
        managedChangeCount = 2,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true,
        resourceFindings = ManagedResourceOutputFindings(
          staleResources = 1,
          extraResources = 0,
          externalOverrides = Vector.empty,
          diagnostics = Vector.empty,
          staleKeys = Set(unrelatedKey)
        )
      )

    assertEquals(
      ExportPreviewResourceState.fromHealth(health, expectedKeys = Set.empty, editUpdatedAt = None),
      ExportPreviewResourceState.Satisfied
    )
  }

  test("maps display-resource conflicts only to rows that own the conflicting key") {
    val conflictingTgi = TgiKey(TgiKey.LTextType, 0x53434d42, 0x10000001)
    val conflictingKey = ManagedResourceOutputKey.LText(conflictingTgi)
    val unrelatedKey = ManagedResourceOutputKey.Png(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x10000002))
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.NeedsAttention,
        Vector(ManagedProjectHealthIssue.ConflictingDisplayResources(Vector(DisplayResourceConflict(conflictingTgi, ResourceKind.LText, Vector("First", "Second"))))),
        Vector.empty,
        managedChangeCount = 2,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true
      )

    assertEquals(
      ExportPreviewResourceState.fromHealth(health, Set(conflictingKey), editUpdatedAt = None),
      ExportPreviewResourceState.NeedsReview
    )
    assertEquals(
      ExportPreviewResourceState.fromHealth(health, Set(unrelatedKey), editUpdatedAt = None),
      ExportPreviewResourceState.Satisfied
    )
  }

  test("maps an invalid generated-button icon only to its own row") {
    val invalidTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x10000001)
    val otherTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x10000002)
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.NeedsAttention,
        Vector(ManagedProjectHealthIssue.InvalidGeneratedButtonIcon(invalidTgi, "wrong dimensions")),
        Vector.empty,
        managedChangeCount = 2,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true
      )

    assertEquals(
      ExportPreviewGeneratedButtonState.fromHealth(health, "invalid", invalidTgi, updatedAt = None),
      ExportPreviewGeneratedButtonState.NeedsReview
    )
    assertEquals(
      ExportPreviewGeneratedButtonState.fromHealth(health, "other", otherTgi, updatedAt = None),
      ExportPreviewGeneratedButtonState.Satisfied
    )
  }

  test("keeps satisfied display resource preview rows hidden when a different resource edit is stale") {
    val firstTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val secondTarget = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val firstKey = ManagedResourceOutputKey.LText(TgiKey(TgiKey.LTextType, 0x53434d42, 0x10000001))
    val secondKey = ManagedResourceOutputKey.Png(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x10000002))
    val firstEdit = ManagedDisplayResourceEdit(
      changeId = "first",
      target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, firstTarget, Some("Already Written")),
      binding = DisplayResourceBinding(firstTarget),
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Already Written Deluxe"))
    )
    val secondEdit = ManagedDisplayResourceEdit(
      changeId = "second",
      target = DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, secondTarget, Some("Fresh Button Icon")),
      binding = DisplayResourceBinding(secondTarget),
      edits = Vector(DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3)))
    )
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.OutputStale,
        Vector(ManagedProjectHealthIssue.StaleResourceOutput(1)),
        Vector.empty,
        managedChangeCount = 2,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true,
        resourceFindings = ManagedResourceOutputFindings(
          staleResources = 1,
          extraResources = 0,
          externalOverrides = Vector.empty,
          diagnostics = Vector.empty,
          staleKeys = Set(secondKey)
        ),
        resourceKeysByChangeId = Map("first" -> Set(firstKey), "second" -> Set(secondKey))
      )

    val preview =
      ExportPreviewModel.fromPlan(
        MenuExportPlan(Vector.empty, Vector.empty),
        _ => "unused",
        parentLabel,
        resourceEdits = Vector(firstEdit, secondEdit),
        managedHealth = health
      )

    assertEquals(
      preview.resourceRows.map(row => row.entryLabel -> row.stateLabel),
      Vector("Already Written" -> "Satisfied", "Fresh Button Icon" -> "Pending")
    )
    assertEquals(preview.stats.resourceEdits, 1)
    assertEquals(preview.stats.satisfiedTargets, 1)
  }

  test("keeps newer resource edits pending when preview-only health has not evaluated generated resources") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val resourceEdit = ManagedDisplayResourceEdit(
      changeId = "resource",
      target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("SimFox Willow Trees")),
      binding = DisplayResourceBinding(target),
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "SimFox Willow Trees - edited")),
      updatedAt = Some(Instant.parse("2026-05-29T08:25:46Z"))
    )
    val previewOnlyHealth =
      ManagedProjectHealth(
        ManagedProjectHealthState.Current,
        Vector.empty,
        Vector.empty,
        managedChangeCount = 1,
        pendingTargetCount = 0,
        latestOutputModifiedAt = Some(Instant.parse("2026-05-23T17:11:00Z"))
      )

    val preview =
      ExportPreviewModel.fromPlan(
        MenuExportPlan(Vector.empty, Vector.empty),
        _ => "unused",
        parentLabel,
        resourceEdits = Vector(resourceEdit),
        managedHealth = previewOnlyHealth
      )

    assertEquals(preview.resourceRows.head.stateLabel, "Pending")
    assertEquals(preview.stats.resourceEdits, 1)
    assertEquals(preview.stats.satisfiedTargets, 0)
  }

  test("keeps older resource edits hidden during preview-only health until deep health proves them stale") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val resourceEdit = ManagedDisplayResourceEdit(
      changeId = "resource",
      target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Already Written")),
      binding = DisplayResourceBinding(target),
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Already Written Deluxe")),
      updatedAt = Some(Instant.parse("2026-05-20T08:02:00Z"))
    )
    val previewOnlyHealth =
      ManagedProjectHealth(
        ManagedProjectHealthState.Current,
        Vector.empty,
        Vector.empty,
        managedChangeCount = 1,
        pendingTargetCount = 0,
        latestOutputModifiedAt = Some(Instant.parse("2026-05-23T17:11:00Z"))
      )

    val preview =
      ExportPreviewModel.fromPlan(
        MenuExportPlan(Vector.empty, Vector.empty),
        _ => "unused",
        parentLabel,
        resourceEdits = Vector(resourceEdit),
        managedHealth = previewOnlyHealth
      )

    assertEquals(preview.resourceRows.head.stateLabel, "Satisfied")
    assertEquals(preview.stats.resourceEdits, 0)
    assertEquals(preview.stats.satisfiedTargets, 1)
  }

  test("keeps newer generated submenu buttons pending when preview-only health has not evaluated output") {
    val generatedButton =
      ManagedGeneratedMenuButton(
        changeId = "button",
        button = generatedMenuButton(),
        updatedAt = Some(Instant.parse("2026-06-10T18:24:00Z"))
      )
    val previewOnlyHealth =
      ManagedProjectHealth(
        ManagedProjectHealthState.Current,
        Vector.empty,
        Vector.empty,
        managedChangeCount = 1,
        pendingTargetCount = 0,
        latestOutputModifiedAt = Some(Instant.parse("2026-06-10T18:20:00Z"))
      )

    val preview =
      ExportPreviewModel.fromPlan(
        MenuExportPlan(Vector.empty, Vector.empty),
        _ => "unused",
        parentLabel,
        generatedButtons = Vector(generatedButton),
        managedHealth = previewOnlyHealth
      )

    assertEquals(preview.generatedButtonRows.head.stateLabel, "Pending")
    assertEquals(preview.stats.changedTargets, 1)
    assertEquals(preview.stats.addedAssignments, 1)
    assertEquals(preview.stats.satisfiedTargets, 0)
  }

  test("keeps older generated submenu buttons satisfied during preview-only health until deep health proves them stale") {
    val generatedButton =
      ManagedGeneratedMenuButton(
        changeId = "button",
        button = generatedMenuButton(),
        updatedAt = Some(Instant.parse("2026-06-10T18:10:00Z"))
      )
    val previewOnlyHealth =
      ManagedProjectHealth(
        ManagedProjectHealthState.Current,
        Vector.empty,
        Vector.empty,
        managedChangeCount = 1,
        pendingTargetCount = 0,
        latestOutputModifiedAt = Some(Instant.parse("2026-06-10T18:20:00Z"))
      )

    val preview =
      ExportPreviewModel.fromPlan(
        MenuExportPlan(Vector.empty, Vector.empty),
        _ => "unused",
        parentLabel,
        generatedButtons = Vector(generatedButton),
        managedHealth = previewOnlyHealth
      )

    assertEquals(preview.generatedButtonRows.head.stateLabel, "Satisfied")
    assertEquals(preview.stats.changedTargets, 0)
    assertEquals(preview.stats.addedAssignments, 0)
    assertEquals(preview.stats.satisfiedTargets, 1)
  }

  private def parentLabel(parentId: String): String =
    parentId match
      case "0xAAAA0001" => "Fire"
      case "0xBBBB0002" => "Fire Large"
      case "0x9007891E" => "JasonCW CS$ (0x9007891E)"
      case "0xCCCC0003" => "0xCCCC0003"
      case other        => other

  private def assignmentIndex(assignments: MenuEntryAssignment*): MenuAssignmentIndex =
    MenuAssignmentIndex(assignments.toVector, Vector.empty)

  private def generatedMenuButton(): GeneratedMenuButton =
    GeneratedMenuButton(
      0x12345678,
      GeneratedMenuButtonSpec(
        name = "SimFox Trees",
        description = "Click to open submenu.",
        parentId = 0xCA188B41,
        itemOrder = 120,
        iconPng = Vector(1, 2, 3)
      )
    )

  private def assignment(
      parentId: String,
      entry: MenuEntryRef,
      sourcePropertyId: Int = Sc4SubmenuProperties.BuildingSubmenus,
      patchFile: Path = Path.of("source.dat")
  ): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = patchFile,
      sourcePropertyId = sourcePropertyId
    )

  private def orderPatch(entry: MenuEntryRef, order: Int): MenuEntryOrderPatch =
    MenuEntryOrderPatch(
      target = entry.target,
      order = order,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 2),
      patchFile = Path.of("source.dat")
    )

  private def buildingEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))

  private def floraEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x33333333, 0x44444444), Some(4))

  private def entryDisplay(entry: MenuEntryRef, label: String): EntryDisplay =
    EntryDisplay(
      key = EntryDisplayKey(entry.itemKind, entry.targetTgi),
      name = Some(label),
      description = None,
      icon = None,
      itemOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      sourcePath = None,
      sourceLoadOrder = None,
      binding = ch.jevans.sc4menu.resource.DisplayResourceBinding(entry.targetTgi),
      blocked = false,
      installed = true
    )
end ExportPreviewModelSuite
