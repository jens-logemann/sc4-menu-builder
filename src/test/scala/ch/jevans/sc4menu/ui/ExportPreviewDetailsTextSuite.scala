package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{
  ManagedDisplayResourceEdit,
  ManagedExportSet,
  ManagedMenuProject,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState
}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryAssignment, MenuEntryRef, MenuExportPlan, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.{ExportPreviewDetailsText, ExportPreviewModel, ManagedHealthDetailsText}

import java.nio.file.Path

class ExportPreviewDetailsTextSuite extends munit.FunSuite:
  test("export row details start the first section immediately after the title") {
    val entry = buildingEntry()
    val base = assignmentIndex(assignment("0xAAAA0001", entry, patchFile = Path.of("source/menu.dat")))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", entry))
    val preview = ExportPreviewModel.fromPlan(plan, _ => "Small Fire Station", parentLabel)
    val row = preview.rows.head

    assertFirstSectionFollowsTitle(ExportPreviewDetailsText.menu(row, ManagedProjectHealth.Empty), I18n.text("details.section.exportSummary"))
  }

  test("menu export details keep locations and source before technical identifiers") {
    val entry = buildingEntry()
    val base = assignmentIndex(assignment("0xAAAA0001", entry, patchFile = Path.of("source/menu.dat")))
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(base).move("0xAAAA0001", "0xBBBB0002", entry))
    val row = ExportPreviewModel.fromPlan(plan, _ => "Small Fire Station", parentLabel).rows.head

    val lines = ExportPreviewDetailsText.menu(row, ManagedProjectHealth.Empty)
    val text = lines.mkString("\n")

    assert(text.indexOf(I18n.text("details.section.exportSummary")) < text.indexOf(I18n.text("details.section.locations")))
    assert(text.indexOf(I18n.text("details.section.locations")) < text.indexOf(I18n.text("details.section.sourceFiles")))
    assert(text.indexOf(I18n.text("details.section.sourceFiles")) < text.indexOf(I18n.text("details.section.technicalIdentifiers")))
    assert(text.indexOf(I18n.text("details.section.technicalIdentifiers")) < text.indexOf(I18n.text("details.fact.targetExemplarTgi", "")))
    assert(text.indexOf("source/menu.dat") < text.indexOf(I18n.text("details.section.technicalIdentifiers")))
  }

  test("resource export details put edited values before generated resource keys") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val row =
      ExportPreviewModel
        .fromPlan(
          MenuExportPlan(Vector.empty, Vector.empty),
          _ => "unused",
          parentLabel,
          resourceEdits = Vector(
            ManagedDisplayResourceEdit(
              changeId = "resource",
              target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some("Small Fire Station")),
              binding = DisplayResourceBinding(target),
              edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Small Fire Station Deluxe"))
            )
          )
        )
        .resourceRows
        .head

    val text = ExportPreviewDetailsText.resource(row, ManagedProjectHealth.Empty).mkString("\n")

    assert(text.indexOf(I18n.text("details.section.editedValues")) < text.indexOf(I18n.text("details.fact.name", "Small Fire Station Deluxe")))
    assert(text.indexOf(I18n.text("details.fact.name", "Small Fire Station Deluxe")) < text.indexOf(I18n.text("details.section.technicalIdentifiers")))
    assert(text.indexOf(I18n.text("details.section.technicalIdentifiers")) < text.indexOf(I18n.text("details.fact.targetTgi", "")))
  }

  test("row details do not repeat unrelated global Health findings") {
    val entry = buildingEntry()
    val plan = MenuExportPlan.fromDraft(MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val row = ExportPreviewModel.fromPlan(plan, _ => "Small Fire Station", parentLabel).rows.head
    val finding = "Generated alias source is unavailable"
    val health =
      ManagedProjectHealth(
        ManagedProjectHealthState.NeedsAttention,
        Vector(ManagedProjectHealthIssue.ProjectDiagnostic(finding)),
        Vector.empty,
        managedChangeCount = 2,
        pendingTargetCount = 0
      )

    assert(!ExportPreviewDetailsText.menu(row, health).mkString("\n").contains(finding))
    assert(ExportPreviewDetailsText.empty(health).mkString("\n").contains(finding))
  }

  test("managed health details use summary, output, findings, repair order") {
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.OutputMissing,
        issues = Vector(ManagedProjectHealthIssue.MissingOutput(Path.of("/tmp/sc4-menu-builder-patches.dat"))),
        expectedOutputFiles = Vector(Path.of("/tmp/sc4-menu-builder-patches.dat")),
        managedChangeCount = 2,
        pendingTargetCount = 1
      )

    val text = ManagedHealthDetailsText.text(health, canRebuildOutput = true, canResolveExportSets = false)

    assert(text.indexOf(I18n.text("details.section.summary")) < text.indexOf(I18n.text("health.details.generatedOutputFiles")))
    assert(text.indexOf(I18n.text("health.details.generatedOutputFiles")) < text.indexOf(I18n.text("details.section.findings")))
    assert(text.indexOf(I18n.text("details.section.findings")) < text.indexOf(I18n.text("health.details.availableRepairs")))
    assert(text.contains(I18n.text("health.details.trackedManagedChanges", 2)))
    assert(text.contains(I18n.text("health.details.dbpfTargetsToWrite", 1)))
  }

  test("managed health details include output folder repair when available") {
    val repair =
      ch.jevans.sc4menu.managed.ManagedOutputFolderRepairRecommendation(
        currentOutputFolder = Path.of("/plugins/899-submenus/zz_sc4-menu-builder"),
        recommendedOutputFolder = Path.of("/plugins/zz_sc4-menu-builder"),
        currentOutputFiles = Vector(Path.of("/plugins/899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")),
        recommendedOutputFiles = Vector(Path.of("/plugins/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")),
        externalOverrideFiles = Vector(Path.of("899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat"))
      )
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.ExternalOverride,
        issues = Vector.empty,
        expectedOutputFiles = repair.currentOutputFiles,
        managedChangeCount = 1,
        pendingTargetCount = 0
      )

    val text = ManagedHealthDetailsText.text(health, canRebuildOutput = false, canResolveExportSets = false, outputFolderRepair = Some(repair))

    assert(text.contains(I18n.text("health.details.availableRepairs")))
    assert(text.contains(I18n.text("health.dialog.switchOutputFolder")))
    assert(text.contains(I18n.text("health.details.currentOutputFolder", repair.currentOutputFolder)))
    assert(text.contains(I18n.text("health.details.suggestedDefaultOutputFolder", repair.recommendedOutputFolder)))
  }

  test("managed health details summarize external overrides when output folder repair is available") {
    val repair =
      ch.jevans.sc4menu.managed.ManagedOutputFolderRepairRecommendation(
        currentOutputFolder = Path.of("/plugins/899-submenus/zz_sc4-menu-builder"),
        recommendedOutputFolder = Path.of("/plugins/zz_sc4-menu-builder"),
        currentOutputFiles = Vector(Path.of("/plugins/899-submenus/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")),
        recommendedOutputFiles = Vector(Path.of("/plugins/zz_sc4-menu-builder/sc4-menu-builder-patches.dat")),
        externalOverrideFiles = Vector(Path.of("899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat"))
      )
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.ExternalOverride,
        issues = Vector(
          ManagedProjectHealthIssue.StaleOutput(7),
          ManagedProjectHealthIssue.ExternalOverride(exportKey(), repair.currentOutputFiles, repair.externalOverrideFiles)
        ),
        expectedOutputFiles = repair.currentOutputFiles,
        managedChangeCount = 193,
        pendingTargetCount = 7
      )

    val text = ManagedHealthDetailsText.text(health, canRebuildOutput = true, canResolveExportSets = false, outputFolderRepair = Some(repair))

    assert(text.contains(I18n.text("health.details.finding.staleOutput", 7)))
    assert(text.contains(I18n.text("health.details.finding.externalOverrideSummary", 1, 1)))
    assert(!text.contains("Managed output for"))
    assert(!text.contains(I18n.text("health.details.repair.rebuildOutput")))
  }

  test("managed health details can report export-set conflicts without exposing deferred repair") {
    val exportSets =
      Vector(
        ManagedExportSet(ManagedMenuProject.DefaultExportSetId, "Default", "sc4-menu-builder-patches.dat", Vector.empty),
        ManagedExportSet("share-a", "Share A", "share-a.dat", Vector.empty),
        ManagedExportSet("share-b", "Share B", "share-b.dat", Vector.empty)
      )
    val health =
      ManagedProjectHealth(
        state = ManagedProjectHealthState.ExportSetConflict,
        issues = Vector(ManagedProjectHealthIssue.ExportSetConflict(exportKey(), exportSets)),
        expectedOutputFiles = Vector.empty,
        managedChangeCount = 2,
        pendingTargetCount = 0
      )

    val text = ManagedHealthDetailsText.text(health, canRebuildOutput = false, canResolveExportSets = false)

    assert(text.contains(I18n.text("health.details.conflictingExportSets")))
    assert(text.contains("Share A"))
    assert(!text.contains("Disable Conflicting Sets"))
    assert(!text.contains(I18n.text("health.details.availableRepairs")))
  }

  test("export empty details explain how to use the preview") {
    val lines = ExportPreviewDetailsText.empty(ManagedProjectHealth.Empty)
    val text = lines.mkString("\n")

    assert(text.contains(I18n.text("details.empty.export.title")))
    assert(text.contains("Select a managed change"))
    assert(text.contains(I18n.text("details.section.managedProjectStatus")))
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

  private def buildingEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))

  private def exportKey(): ch.jevans.sc4menu.menu.MenuExportTargetKey =
    ch.jevans.sc4menu.menu.MenuExportTargetKey.forEntry(buildingEntry(), Sc4SubmenuProperties.BuildingSubmenus)

  private def assertFirstSectionFollowsTitle(lines: Vector[String], expectedSection: String): Unit =
    assert(lines.size >= 2)
    assertEquals(lines(1), expectedSection)
end ExportPreviewDetailsTextSuite
