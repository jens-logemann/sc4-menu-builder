package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.nio.file.Path
import javax.swing.{JMenuItem, SwingConstants}

class DiagnosticsPanelSuite extends munit.FunSuite:
  test("consolidates utility diagnostics into clear sections") {
    val panel = DiagnosticsPanel(_ => (), _ => None, () => ())

    assertEquals(panel.sectionTitles, Vector("Overview", "Findings", "Patch Sources", "Target References"))
  }

  test("updates patch and target rows without exposing old top-level tables") {
    val panel = DiagnosticsPanel(_ => (), _ => None, () => ())

    panel.setPatchRows(Vector(patchRow("a.dat"), patchRow("inactive.dat", effectiveAssignments = 0)))
    panel.setTargetRows(Vector(targetRow("Small Fire Station"), targetRow("Missing Park", installed = false)))

    assertEquals(panel.patchRowCount, 1)
    assertEquals(panel.patchSourceEffectiveFilterState, I18n.text("diagnostics.patchSources.filter.hideWithoutEffectiveAssignments") -> true)
    assert(panel.patchSourceDetailsText.contains(I18n.text("details.fact.patchSourceFile", "a.dat")))
    assert(panel.patchSourceDetailsText.contains(I18n.text("details.fact.currentEffect", I18n.text("diagnostics.patchSources.effect.placesEntries"))))
    assertEquals(panel.targetRowCount, 2)
    assertEquals(panel.targetReferenceFilterState, (false, false, false))
    assert(panel.targetReferenceDetailsText.contains(I18n.text("details.fact.target", "Small Fire Station")))
    assert(panel.targetReferenceDetailsText.contains(I18n.text("details.fact.patchSourceFile", "899-submenus/fire-patches.dat")))
    assert(panel.targetReferenceDetailsText.contains(I18n.text("details.fact.installedTargetFile", "Buildings/fire.dat")))

    panel.clearPatchRows()
    panel.clearTargetReferences("Not analyzed")

    assertEquals(panel.patchRowCount, 0)
    assert(panel.patchSourceDetailsText.contains(I18n.text("details.empty.patchSource.title")))
    assert(panel.patchSourceDetailsText.contains(I18n.text("details.empty.patchSource.action.context")))
    assertEquals(panel.targetRowCount, 0)
    assert(panel.targetReferenceDetailsText.contains(I18n.text("details.empty.targetReference.title")))
    assert(panel.targetReferenceDetailsText.contains(I18n.text("details.empty.targetReference.action.refresh")))
    assert(panel.targetReferenceDetailsText.contains("selected menu or All Entries"))
  }

  test("target reference analysis action delegates to the owning window") {
    var analyzed = 0
    val panel = DiagnosticsPanel(_ => (), _ => None, () => analyzed += 1)

    panel.analyzeTargetsButton.doClick()

    assertEquals(analyzed, 1)
  }

  test("target reference status stays bounded and exposes full text in tooltip") {
    val panel = DiagnosticsPanel(_ => (), _ => None, () => ())
    val text = "Resolved selected entries; installed 1234, not installed 567, cleanup candidates 89, 12345 ms"

    panel.setTargetStatus(text)

    assert(panel.targetStatusLabel.getPreferredSize.width <= 520)
    assert(panel.targetStatusLabel.getToolTipText.contains(text))
  }

  test("target reference status shows only compact counts and moves details into a list tooltip") {
    val panel = DiagnosticsPanel(_ => (), _ => None, () => ())

    panel.setTargetStatus(
      TargetReferenceStatusDetails(
        patchTargets = 12,
        entries = 9,
        installed = 7,
        notInstalled = 5,
        cleanupCandidates = 5,
        elapsedMillis = 42,
        analysis = "Resolved selected entries"
      )
    )

    assertEquals(panel.targetStatusLabel.getText, "Patch targets: 12; Entries: 9")
    assert(!panel.targetStatusLabel.getText.contains("Installed"))
    assert(panel.targetStatusLabel.getToolTipText.contains("<ul>"))
    assert(panel.targetStatusLabel.getToolTipText.contains("<li>Installed: 7</li>"))
    assert(panel.targetStatusLabel.getToolTipText.contains("<li>Cleanup candidates: 5</li>"))
  }

  test("patch source row explains file and assignment cells") {
    val row = patchRow("folder/source.dat")

    assertEquals(row.tableValues.toVector, Vector("folder/source.dat", "3 building entries -> Parks", Int.box(2), Int.box(4)))
    assert(row.fileTooltip.contains("folder/source.dat"))
    assert(row.assignmentTooltip.contains(I18n.text("details.section.menuAssignments")))
    assert(row.detailsText.contains(I18n.text("diagnostics.patchSources.details.title")))
    assert(row.detailsText.contains(I18n.text("diagnostics.patchSources.details.guidance") + System.lineSeparator() + System.lineSeparator()))
    assert(row.detailsText.contains(I18n.text("details.fact.fullPath", "/tmp/folder/source.dat")))
    assert(row.detailsText.contains(I18n.text("details.fact.showContentsAction", "")))
  }

  test("patch source numeric columns remain right-aligned after localized header refresh") {
    val panel = DiagnosticsPanel(_ => (), _ => None, () => ())

    panel.refreshLocalizedTexts()

    assertEquals(panel.patchNumericColumnAlignments, Vector(SwingConstants.RIGHT, SwingConstants.RIGHT))
  }

  test("target reference row keeps user-facing text in the table and raw IDs in details") {
    val row = targetRow("Small Fire Station", overwritten = true)

    assertEquals(
      row.tableValues.toVector,
      Vector("Small Fire Station", "Building", "Overridden")
    )
    assert(row.targetTooltip.contains("Small Fire Station"))
    assert(row.targetTooltip.contains("0x6534284A-0x33333333-0x44444444"))
    assert(row.targetTooltip.contains("899-submenus/fire-patches.dat"))
    assert(row.fileTooltip.contains("Buildings/fire.dat"))
    assert(row.detailsText.contains(I18n.text("details.fact.patchProperty", "Building Submenus (0xAA1DD399)")))
    assert(row.detailsText.contains(I18n.text("diagnostics.target.details.guidance") + System.lineSeparator() + System.lineSeparator()))
    assert(row.detailsText.contains(I18n.text("details.fact.patchSourceFile", "899-submenus/fire-patches.dat")))
    assert(row.detailsText.contains(I18n.text("diagnostics.target.statusNote.overwritten")))
  }

  test("target reference details keep defining source file for not-installed targets") {
    val row = targetRow("Missing Park", installed = false)

    assert(row.detailsText.contains(I18n.text("details.fact.patchSourceFile", "899-submenus/fire-patches.dat")))
    assert(row.detailsText.contains(I18n.text("details.fact.installedTargetFile", I18n.text("common.notInstalled"))))
    assert(row.statusTooltip.contains("899-submenus/fire-patches.dat"))
  }

  test("diagnostic context menus use source-folder wording and expected order") {
    val panel = DiagnosticsPanel(_ => (), _ => None, () => ())
    val patchMenu = panel.patchContextMenu(patchRow("folder/source.dat"))
    val targetMenu = panel.targetContextMenu(targetRow("Small Fire Station"))
    val missingTargetMenu = panel.targetContextMenu(targetRow("Missing Park", installed = false))

    assertEquals(
      menuLabels(patchMenu),
      Vector(
        I18n.text("diagnostics.context.showContentsInEntries"),
        I18n.text("diagnostics.context.openSourceFolder")
      )
    )
    assertEquals(
      menuLabels(targetMenu),
      Vector(I18n.text("diagnostics.context.openSourceFolder"))
    )
    assert(missingTargetMenu.getComponent(0).asInstanceOf[JMenuItem].isEnabled)
  }

  private def patchRow(path: String, effectiveAssignments: Int = 3): PatchSourceTableRow =
    PatchSourceTableRow(
      file = Path.of(path),
      absoluteFile = Some(Path.of("/tmp").resolve(path)),
      cohortCount = 2,
      targetCount = 4,
      effectiveAssignmentCount = effectiveAssignments,
      declaredAssignmentCount = math.max(effectiveAssignments, 1),
      overriddenAssignmentCount = 0,
      assignmentSummary = "3 building entries -> Parks",
      assignmentDetails = "Supported submenu placement assignments parsed from this package: 3 building entries -> Parks",
      contentFilter = Option.when(effectiveAssignments > 0)(PatchSourceContentFilter(Path.of(path), Set("0x1"), "source.dat"))
    )

  private def targetRow(label: String, installed: Boolean = true, overwritten: Boolean = false): TargetReferenceTableRow =
    TargetReferenceTableRow(
      statusLabel =
        if !installed then "Not Installed"
        else if overwritten then "Overridden"
        else "Installed",
      targetLabel = label,
      kindLabel = "Building",
      menuLabel = "Fire",
      effectiveFile = Option.when(installed)(Path.of("Buildings/fire.dat")),
      referenceSourceFile = Some(Path.of("899-submenus/fire-patches.dat")),
      patchLabel = "0x05342861-0x11111111-0x22222222",
      targetTgi = "0x6534284A-0x33333333-0x44444444",
      parentId = "0x0825D627",
      patchPropertyLabel = "Building Submenus (0xAA1DD399)",
      buttonClass = Some(8),
      description = Some("Dispatches fire trucks."),
      installed = installed,
      overwritten = overwritten
    )

  private def menuLabels(menu: javax.swing.JPopupMenu): Vector[String] =
    (0 until menu.getComponentCount).toVector.collect {
      case index if menu.getComponent(index).isInstanceOf[JMenuItem] =>
        menu.getComponent(index).asInstanceOf[JMenuItem].getText
    }
end DiagnosticsPanelSuite
