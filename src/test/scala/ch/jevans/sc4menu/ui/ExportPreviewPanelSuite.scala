package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{
  ManagedChangeKind,
  ManagedChangeRemoval,
  ManagedChangeRemovalPreview,
  ManagedChangeScope,
  ManagedDisplayResourceEdit,
  ManagedGeneratedMenuButton,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState,
  ManagedResourceOutputFindings,
  ManagedResourceOutputKey
}
import ch.jevans.sc4menu.menu.{
  GeneratedMenuButton,
  GeneratedMenuButtonSpec,
  MenuAssignmentIndex,
  MenuButtonExportPlan,
  MenuButtonExportTargetPlan,
  MenuButtonRef,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuExportOrderHint,
  MenuExportPlan,
  MenuExportTargetKey,
  MenuExportTargetPlan,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.i18n.I18n

import java.nio.file.Path
import javax.swing.SwingUtilities

class ExportPreviewPanelSuite extends munit.FunSuite:
  test("constructor does not query peer divider alignment while hidden") {
    var alignmentCalls = 0

    ExportPreviewPanel(
      detailsDividerAlignment = _ =>
        alignmentCalls += 1
        Some(240)
    )
    SwingUtilities.invokeAndWait(() => ())

    assertEquals(alignmentCalls, 0)
  }

  test("Write DBPF button dispatches the exact displayed export plan") {
    var requested = Vector.empty[MenuExportPlan]
    val panel = ExportPreviewPanel(onWriteRequested = plan => requested :+= plan)
    val building = buildingEntry(0x22222222)
    val plan = MenuExportPlan.fromDraft(
      MenuEditDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", building)
    )

    panel.setPlan(plan, entryLabel = _ => "Small Fire Station", parentLabel = parentLabel)
    panel.triggerWriteActionForTests()

    assertEquals(requested, Vector(plan))
  }

  test("metric chips are logically ordered and trigger export filters") {
    val panel = ExportPreviewPanel()
    val building = buildingEntry(0x22222222)
    val flora = floraEntry(0x44444444)
    val base = assignmentIndex(
      assignment("0xBBBB0002", building),
      assignment("0xAAAA0001", flora, Sc4SubmenuProperties.ItemSubmenuParentId)
    )
    val draft = MenuEditDraft(base)
      .move("0xAAAA0001", "0xBBBB0002", building)
      .remove("0xAAAA0001", flora)
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.NeedsAttention,
        issues = Vector(ManagedProjectHealthIssue.ProjectDiagnostic("resource output needs review")),
        expectedOutputFiles = Vector.empty,
        managedChangeCount = 3,
        pendingTargetCount = 1
      )

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = entry => if entry == building then "Small Fire Station" else "Poplars evergreen",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      resourceEdits = Vector(resourceEdit()),
      managedChangeCount = 3,
      managedHealth = health
    )

    assertEquals(
      panel.metricTexts.map(_.takeWhile(_ != ' ')),
      Vector("Pending", "Managed", "Satisfied", "State:", "Adds", "Unassigns", "Order", "Resources", "Issues")
    )
    assert(panel.metricFilterEnabled(ExportMetricFilter.Satisfied))
    assert(panel.metricFilterEnabled(ExportMetricFilter.Issues))

    panel.activateMetricFilter(ExportMetricFilter.Satisfied)
    assertEquals(panel.visibleRowCount, 1)
    assertEquals(panel.currentPreferences._1.showSatisfied, true)
    assertEquals(panel.currentPreferences._1.showAdditions, false)

    panel.activateMetricFilter(ExportMetricFilter.ResourceEdits)
    assertEquals(panel.visibleRowCount, 1)
    assertEquals(panel.currentPreferences._1.showResourceEdits, true)
    assertEquals(panel.currentPreferences._1.showSatisfied, false)

    panel.activateMetricFilter(ExportMetricFilter.Issues)
    assertEquals(panel.visibleRowCount, 2)
    assert(panel.visibleEntryLabels.contains("Project Health"))
    assertEquals(panel.currentPreferences._1.showIssues, true)
    assertEquals(panel.currentPreferences._1.showResourceEdits, false)
  }

  test("unscoped project and generated-alias findings use dedicated Health rows") {
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.NeedsAttention,
        issues = Vector(
          ManagedProjectHealthIssue.ProjectDiagnostic("Alias source is ambiguous"),
          ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(1)
        ),
        expectedOutputFiles = Vector(Path.of("managed.dat")),
        managedChangeCount = 1,
        pendingTargetCount = 1,
        resourceOutputEvaluated = true
      )

    val rows = ExportPreviewHealthIssueRow.fromHealth(health)

    assertEquals(rows.map(_.issue), health.issues)
    assert(rows.head.notesLabel.contains("Project Health"))
    assert(rows(1).notesLabel.contains("Rebuild generated output"))
  }

  test("managed metric uses preview rows when copy assignments collapse into one row") {
    val panel = ExportPreviewPanel()
    val building = buildingEntry(0x22222222)
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0xAAAA0001", "0xBBBB0002", building)

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      managedChangeCount = 2
    )

    assertEquals(panel.metricTexts.take(2), Vector("Pending 1", "Managed 1"))
  }

  test("entry-label refresh updates visible rows without rebuilding filter state") {
    val panel = ExportPreviewPanel()
    val building = buildingEntry(0x22222222)
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource("0xAAAA0001", "0xBBBB0002", building)

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => building.targetTgi.display,
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      managedChangeCount = 1
    )

    assertEquals(panel.visibleEntryLabels, Vector(building.targetTgi.display))

    panel.refreshEntryLabels(_ => "Small Fire Station")

    assertEquals(panel.visibleEntryLabels, Vector("Small Fire Station"))
    assertEquals(panel.visibleRowCount, 1)
    assertEquals(panel.currentPreferences._1.showAdditions, true)
    assertEquals(panel.currentPreferences._1.showSatisfied, false)
  }

  test("pending generated button reports pending export work") {
    val panel = ExportPreviewPanel()

    panel.setPlan(
      MenuExportPlan(Vector.empty, Vector.empty),
      entryLabel = _.targetTgi.display,
      parentLabel = parentLabel,
      generatedButtons = Vector(generatedButton())
    )

    assertEquals(panel.metricTexts.head, "Pending 1")
    assert(panel.hasPendingWork)
  }

  test("stale state metric explains output and opens project health") {
    var healthOpened = 0
    val panel = ExportPreviewPanel(openProjectHealth = () => healthOpened += 1)
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.OutputStale,
        issues = Vector(ManagedProjectHealthIssue.StaleOutput(1)),
        expectedOutputFiles = Vector(Path.of("managed.dat")),
        managedChangeCount = 1,
        pendingTargetCount = 1
      )

    panel.setPlan(
      MenuExportPlan(Vector.empty, Vector.empty),
      entryLabel = _.targetTgi.display,
      parentLabel = parentLabel,
      managedHealth = health
    )

    val tooltip = HtmlTooltips.plainText(panel.stateMetricTooltipText)
    assert(tooltip.contains("Output stale"))
    assert(tooltip.contains("Generated DBPF output no longer matches the managed project"))
    assert(tooltip.contains("Click to open Project Health"))

    panel.activateStateMetric()
    assertEquals(healthOpened, 1)
  }

  test("pending draft stale state does not add an independent Project Health row") {
    val panel = ExportPreviewPanel()
    val building = buildingEntry(0x22222222)
    val base = assignmentIndex(assignment("0xAAAA0001", building))
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", building)
    val health = ManagedProjectHealth(
      state = ManagedProjectHealthState.OutputStale,
      issues = Vector(ManagedProjectHealthIssue.StaleOutput(1)),
      expectedOutputFiles = Vector(Path.of("managed.dat")),
      managedChangeCount = 1,
      pendingTargetCount = 1
    )

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      managedHealth = health
    )

    assertEquals(panel.visibleEntryLabels, Vector("Small Fire Station"))
    assert(!panel.visibleEntryLabels.contains("Project Health"))
    assertEquals(ExportPreviewHealthIssueRow.fromHealth(health), Vector.empty)
  }

  test("deep health-only stale output is visible as export issue row") {
    val panel = ExportPreviewPanel()
    val staleKey = ManagedResourceOutputKey.LText(TgiKey(TgiKey.LTextType, 0x53434d42, 0x10000001))
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.OutputStale,
        issues = Vector(
          ManagedProjectHealthIssue.ExtraOutputTargets(1),
          ManagedProjectHealthIssue.StaleResourceOutput(1)
        ),
        expectedOutputFiles = Vector(Path.of("managed.dat")),
        managedChangeCount = 1,
        pendingTargetCount = 0,
        resourceOutputEvaluated = true,
        resourceFindings = ManagedResourceOutputFindings(
          staleResources = 1,
          extraResources = 0,
          externalOverrides = Vector.empty,
          diagnostics = Vector.empty,
          staleKeys = Set(staleKey)
        ),
        resourceKeysByChangeId = Map("resource" -> Set(staleKey))
      )

    panel.setPlan(
      MenuExportPlan(Vector.empty, Vector.empty),
      entryLabel = _.targetTgi.display,
      parentLabel = parentLabel,
      resourceEdits = Vector(resourceEdit()),
      managedHealth = health
    )

    assert(panel.hasPendingWork)
    assertEquals(panel.visibleEntryLabels, Vector("Display Resource", "Project Health"))
    assertEquals(
      panel.currentFilterCounts,
      ExportFilterCounts(
        additions = 0,
        removals = 0,
        orderChanges = 0,
        resourceEdits = 1,
        issues = 1,
        satisfied = 0
      )
    )
    assert(panel.metricTexts.contains("Resources 1"))
    assert(panel.metricTexts.contains("Issues 1"))
    assert(ExportPreviewHealthIssueRow.fromHealth(health).head.notesLabel.contains("no longer tracked by the managed project"))
    assert(ExportPreviewHealthIssueRow.fromHealth(health).head.notesLabel.contains("Rebuild generated output from the current managed plan"))

    panel.activateMetricFilter(ExportMetricFilter.Issues)
    assertEquals(panel.visibleEntryLabels, Vector("Project Health"))
  }

  test("current state metric stays passive") {
    var healthOpened = 0
    val panel = ExportPreviewPanel(openProjectHealth = () => healthOpened += 1)

    panel.setPlan(
      MenuExportPlan(Vector.empty, Vector.empty),
      entryLabel = _.targetTgi.display,
      parentLabel = parentLabel,
      managedHealth = ManagedProjectHealth.Empty.copy(state = ManagedProjectHealthState.Current)
    )

    val tooltip = HtmlTooltips.plainText(panel.stateMetricTooltipText)
    assert(tooltip.contains("Current"))
    assert(!tooltip.contains("Click to open Project Health"))

    panel.activateStateMetric()
    assertEquals(healthOpened, 0)
  }

  test("filter counts ignore satisfied managed intent categories") {
    val panel = ExportPreviewPanel()
    val building = buildingEntry(0x22222222)
    val satisfiedMoveAndOrder =
      MenuExportTargetPlan(
        key = MenuExportTargetKey.forEntry(building, Sc4SubmenuProperties.BuildingSubmenus),
        baseParents = Vector("0xBBBB0002"),
        desiredParents = Vector("0xBBBB0002"),
        sourcePatchFiles = Vector(Path.of("generated-output.dat")),
        baseItemOrder = Some(12),
        orderHints = Vector(MenuExportOrderHint("0xBBBB0002", 12)),
        relationshipTouched = true
      )

    panel.setPlan(
      MenuExportPlan(Vector(satisfiedMoveAndOrder), Vector.empty),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      generatedButtons = Vector(generatedButton()),
      managedHealth = ManagedProjectHealth.Empty.copy(
        state = ManagedProjectHealthState.Current,
        resourceOutputEvaluated = true
      )
    )

    assert(!panel.hasPendingWork)
    assertEquals(panel.visibleRowCount, 0)
    assertEquals(panel.currentFilterButtonText, I18n.text("common.filters"))
    assertEquals(
      panel.currentFilterCounts,
      ExportFilterCounts(
        additions = 0,
        removals = 0,
        orderChanges = 0,
        resourceEdits = 0,
        issues = 0,
        satisfied = 2
      )
    )
  }

  test("clear filters differs from reset by showing satisfied export rows") {
    val panel = ExportPreviewPanel()
    val building = buildingEntry(0x22222222)
    val satisfied =
      MenuExportTargetPlan(
        key = MenuExportTargetKey.forEntry(building, Sc4SubmenuProperties.BuildingSubmenus),
        baseParents = Vector("0xBBBB0002"),
        desiredParents = Vector("0xBBBB0002"),
        sourcePatchFiles = Vector(Path.of("generated-output.dat")),
        baseItemOrder = None,
        orderHints = Vector.empty,
        relationshipTouched = true
      )

    panel.setPlan(
      MenuExportPlan(Vector(satisfied), Vector.empty),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      managedHealth = ManagedProjectHealth.Empty.copy(state = ManagedProjectHealthState.Current)
    )

    assertEquals(panel.visibleRowCount, 0)

    panel.clearFiltersForTest()

    assertEquals(panel.visibleRowCount, 1)
    assertEquals(panel.currentPreferences._1.showSatisfied, true)

    panel.resetFiltersForTest()

    assertEquals(panel.visibleRowCount, 0)
    assertEquals(panel.currentPreferences._1.showSatisfied, false)
  }

  test("localized column refresh keeps state renderer instead of raw preview rows") {
    val panel = ExportPreviewPanel()
    val building = buildingEntry(0x22222222)
    val base = assignmentIndex(assignment("0xAAAA0001", building))
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", building)

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      unmanagedBase = Some(base)
    )
    assertEquals(panel.firstStateCellRenderedText, Some("Pending"))

    panel.refreshLocalizedTexts()
    assertEquals(panel.firstStateCellRenderedText, Some("Pending"))
  }

  test("visible export rows expose entry focus targets for context navigation") {
    val panel = ExportPreviewPanel()
    val building = buildingEntry(0x22222222)
    val editedEntry = buildingEntry(0x99999999)
    val base = assignmentIndex(
      assignment("0xAAAA0001", building),
      assignment("0xCCCC0003", editedEntry)
    )
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", building)

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      resourceEdits = Vector(resourceEdit()),
      unmanagedBase = Some(base)
    )

    val targets = panel.visibleEntryFocusTargets
    val normalizedBuilding = building.copy(buttonClass = None)
    assert(targets.exists(target =>
      target.entry.contains(normalizedBuilding) &&
        target.targetTgi == building.targetTgi &&
        target.preferredParentIds == Vector("0xBBBB0002", "0xAAAA0001")
    ))
    assert(targets.exists(target =>
      target.entry.isEmpty &&
        target.targetTgi == TgiKey(TgiKey.ExemplarType, 0x11111111, 0x99999999) &&
        target.label == "Display Resource" &&
        target.preferredParentIds == Vector("0xCCCC0003")
    ))
  }

  test("visible export rows expose menu button focus targets for tree navigation") {
    val panel = ExportPreviewPanel()
    val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x77777777)
    val buttonPlan = MenuButtonExportPlan(Vector(
      MenuButtonExportTargetPlan(
        button = MenuButtonRef(buttonTgi),
        targetTgi = buttonTgi,
        buttonId = Some("0x12345678"),
        sourceFile = Path.of("buttons.dat"),
        baseParentId = Some("0xAAAA0001"),
        desiredParentId = Some("0xBBBB0002"),
        baseItemOrder = Some(100),
        desiredItemOrder = Some(90),
        relationshipTouched = true,
        orderTouched = true
      )
    ))

    panel.setPlan(
      MenuExportPlan(Vector.empty, Vector.empty),
      entryLabel = _.targetTgi.display,
      parentLabel = parentLabel,
      resourceEdits = Vector(buttonResourceEdit()),
      buttonPlan = buttonPlan,
      buttonLabel = _ => "Parks Button"
    )

    val targets = panel.visibleButtonFocusTargets
    assert(targets.exists(target =>
      target.buttonTgi == buttonTgi &&
        target.label == "Parks Button" &&
        target.preferredParentIds == Vector("0xBBBB0002", "0xAAAA0001") &&
        target.buttonId.contains("0x12345678")
    ))
    assert(targets.exists(target =>
      target.buttonTgi == TgiKey(TgiKey.ExemplarType, 0x11111111, 0x88888888) &&
        target.label == "Display Button"
    ))
  }

  test("context menu hides whole-game removal when it duplicates selected row scope") {
    val building = buildingEntry(0x22222222)
    val base = assignmentIndex(assignment("0xAAAA0001", building))
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", building)
    val panel = ExportPreviewPanel(
      previewManagedChangeRemoval = {
        case ManagedChangeRemoval(ManagedChangeScope.Entry(entry), kinds)
            if sameEntryTarget(entry, building) && kinds == Set(ManagedChangeKind.Move) =>
          removalPreview(1)
        case ManagedChangeRemoval(ManagedChangeScope.WholeGame, kinds)
            if kinds == Set(ManagedChangeKind.Move) =>
          removalPreview(1)
        case _ =>
          ManagedChangeRemovalPreview.Empty
      }
    )

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      unmanagedBase = Some(base),
      managedChangeCount = 1
    )

    val labels = panel.contextMenuTopLevelTextsForVisibleRow(0)
    assertEquals(labels.count(_ == "Remove Moves (1)"), 1)
  }

  test("context menu places table selection actions before source folder navigation") {
    val building = buildingEntry(0x22222222)
    val base = assignmentIndex(assignment("0xAAAA0001", building))
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", building)
    val panel = ExportPreviewPanel(
      previewManagedChangeRemoval = {
        case ManagedChangeRemoval(ManagedChangeScope.Entry(entry), kinds)
            if sameEntryTarget(entry, building) && kinds == Set(ManagedChangeKind.Move) =>
          removalPreview(1)
        case _ =>
          ManagedChangeRemovalPreview.Empty
      }
    )

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      unmanagedBase = Some(base),
      managedChangeCount = 1
    )

    val labels = panel.contextMenuTopLevelTextsForVisibleRow(0)
    val selectIndex = labels.indexOf("Select All")
    val openSourceIndex = labels.indexOf("Open Source Folder")
    assert(selectIndex >= 0)
    assert(openSourceIndex >= 0)
    assert(selectIndex < openSourceIndex)
    assert(labels.contains("Deselect All"))
    assert(labels.contains("Invert Selection"))
  }

  test("context menu offers alias conversion for staged scalar copy rows") {
    val flora = floraEntry(0x44444444)
    val base = assignmentIndex(assignment("0xAAAA0001", flora, Sc4SubmenuProperties.ItemSubmenuParentId))
    val draft = MenuEditDraft(base).copyPreservingSource("0xAAAA0001", "0xBBBB0002", flora)
    var aliasRows = Vector.empty[ExportPreviewRow]
    val panel = ExportPreviewPanel(onTurnEntriesIntoAliases = rows => aliasRows = rows)

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Poplars evergreen",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      unmanagedBase = Some(base),
      managedChangeCount = 1
    )

    val labels = panel.contextMenuTopLevelTextsForVisibleRow(0)
    assert(labels.contains("Turn Copy into Alias"))
  }

  test("context menu keeps whole-game removal when it affects additional changes") {
    val building = buildingEntry(0x22222222)
    val base = assignmentIndex(assignment("0xAAAA0001", building))
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", building)
    val panel = ExportPreviewPanel(
      previewManagedChangeRemoval = {
        case ManagedChangeRemoval(ManagedChangeScope.Entry(entry), kinds)
            if sameEntryTarget(entry, building) && kinds == Set(ManagedChangeKind.Move) =>
          removalPreview(1)
        case ManagedChangeRemoval(ManagedChangeScope.WholeGame, kinds)
            if kinds == Set(ManagedChangeKind.Move) =>
          removalPreview(2)
        case _ =>
          ManagedChangeRemovalPreview.Empty
      }
    )

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      unmanagedBase = Some(base),
      managedChangeCount = 2
    )

    val labels = panel.contextMenuTopLevelTextsForVisibleRow(0)
    assert(labels.contains("Remove Moves (1)"))
    assert(labels.contains("Remove Moves (2)"))
  }

  test("delete shortcut removes the selected export row through scoped managed removal") {
    val building = buildingEntry(0x22222222)
    val base = assignmentIndex(assignment("0xAAAA0001", building))
    val draft = MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", building)
    var removed = Vector.empty[ManagedChangeRemoval]
    var removedScopeLabels = Vector.empty[String]
    val panel = ExportPreviewPanel(
      previewManagedChangeRemoval = {
        case ManagedChangeRemoval(ManagedChangeScope.Entry(entry), kinds)
            if sameEntryTarget(entry, building) && kinds == Set(ManagedChangeKind.Move) =>
          removalPreview(1)
        case _ =>
          ManagedChangeRemovalPreview.Empty
      },
      onRemoveManagedChanges = (removal, scopeLabel) => {
        removed :+= removal
        removedScopeLabels :+= scopeLabel
      }
    )

    panel.setPlan(
      MenuExportPlan.fromDraft(draft),
      entryLabel = _ => "Small Fire Station",
      parentLabel = parentLabel,
      intentLabels = ExportPreviewIntentResolver.fromDraft(draft).labelsFor,
      unmanagedBase = Some(base),
      managedChangeCount = 1
    )
    panel.selectVisibleRowForTests(0)

    assert(panel.hasDeleteKeyBindingForTests)
    panel.triggerDeleteActionForTests()

    val normalizedBuilding = building.copy(buttonClass = None)
    assertEquals(
      removed,
      Vector(ManagedChangeRemoval(ManagedChangeScope.Entry(normalizedBuilding), Set(ManagedChangeKind.Move)))
    )
    assertEquals(removedScopeLabels, Vector("Small Fire Station"))
  }

  private def parentLabel(parentId: String): String =
    parentId match
      case "0xAAAA0001" => "Fire"
      case "0xBBBB0002" => "Fire Large"
      case other        => other

  private def assignmentIndex(assignments: MenuEntryAssignment*): MenuAssignmentIndex =
    MenuAssignmentIndex(assignments.toVector, Vector.empty)

  private def assignment(
      parentId: String,
      entry: MenuEntryRef,
      sourcePropertyId: Int = Sc4SubmenuProperties.BuildingSubmenus
  ): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = entry.itemKind,
      buttonClass = entry.buttonClass,
      target = entry.target,
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("source.dat"),
      sourcePropertyId = sourcePropertyId
    )

  private def removalPreview(affected: Int): ManagedChangeRemovalPreview =
    ManagedChangeRemovalPreview(matchingChanges = affected, removedChanges = affected, updatedChanges = 0)

  private def sameEntryTarget(left: MenuEntryRef, right: MenuEntryRef): Boolean =
    left.itemKind == right.itemKind && left.target == right.target

  private def buildingEntry(instance: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, instance), Some(8))

  private def floraEntry(instance: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x33333333, instance), Some(4))

  private def generatedButton(): ManagedGeneratedMenuButton =
    ManagedGeneratedMenuButton(
      "created-button",
      GeneratedMenuButton(
        0x12345678,
        GeneratedMenuButtonSpec(
          name = "Created Button",
          description = "Click to open submenu.",
          parentId = 0x1bbb0002,
          itemOrder = 10,
          iconPng = Vector(1, 2, 3)
        )
      )
    )

  private def resourceEdit(): ManagedDisplayResourceEdit =
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x99999999)
    ManagedDisplayResourceEdit(
      changeId = "resource",
      target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Display Resource")),
      binding = DisplayResourceBinding(target),
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Display Resource Edited"))
    )

  private def buttonResourceEdit(): ManagedDisplayResourceEdit =
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x88888888)
    ManagedDisplayResourceEdit(
      changeId = "button-resource",
      target = DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, target, Some("Display Button")),
      binding = DisplayResourceBinding(target),
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Display Button Edited"))
    )
