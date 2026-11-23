package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedProjectHealth
import ch.jevans.sc4menu.model.Hex
import ch.jevans.sc4menu.resource.{DisplayResourceEdit, DisplayTextField}

object ExportPreviewDetailsText:
  def menu(row: ExportPreviewRow, health: ManagedProjectHealth): Vector[String] =
    val target = row.target
    Vector(
      row.entryLabel,
      I18n.text("details.section.exportSummary"),
      I18n.text("details.fact.state", row.stateLabel),
      I18n.text("details.fact.intent", row.intentLabel),
      I18n.text("details.fact.exportStatus", if row.isSatisfied then I18n.text("export.status.alreadyInDbpf") else I18n.text("export.status.pendingWrite")),
      "",
      I18n.text("details.section.locations"),
      I18n.text("details.fact.unmanagedLocation", row.unmanagedMenuLabel),
      I18n.text("details.fact.currentInstalledResult", row.currentMenuLabel),
      I18n.text("details.fact.managedLocation", row.plannedMenuLabel)
    ) ++
      menuSection(I18n.text("details.section.menusToAssign"), row.addedMenus) ++
      menuSection(I18n.text("details.section.menusToUnassign"), row.removedMenus) ++
      orderDetailLines(row) ++
      sourceDetailLines(row) ++
      issueDetailLines(row) ++
      managedHealthLines(health) ++
      Vector(
        "",
        I18n.text("details.section.technicalIdentifiers"),
        I18n.text("details.fact.targetExemplarTgi", target.key.target.exemplarTgi.display),
        I18n.text("details.fact.catalogItemKind", target.key.itemKind),
        I18n.text("details.fact.cohortPatchProperty", ExportPreviewRow.propertyLabel(target.key.sourcePropertyId)),
        I18n.text("details.fact.itemButtonClass", target.key.buttonClass.map(Hex.u32).getOrElse(I18n.text("common.notSet")))
      )

  def resource(row: ExportPreviewResourceRow, health: ManagedProjectHealth): Vector[String] =
    val binding = row.edit.binding
    Vector(
      row.entryLabel,
      I18n.text("details.section.exportSummary"),
      I18n.text("details.fact.state", row.stateLabel),
      I18n.text("details.fact.intent", row.intentLabel),
      I18n.text("details.fact.exportStatus", resourceExportStatus(row)),
      "",
      I18n.text("details.section.editedFields")
    ) ++ row.edit.fieldLabels.map(field => s"- ${resourceFieldLabel(field)}") ++
      Vector("", I18n.text("details.section.editedValues")) ++ row.edit.edits.flatMap(resourceEditDetailLines) ++
      managedHealthLines(health) ++
      Vector(
        "",
        I18n.text("details.section.technicalIdentifiers"),
        I18n.text("details.fact.resourceOwner", row.edit.target.ownerKind),
        I18n.text("details.fact.targetTgi", row.edit.target.targetTgi.display),
        I18n.text("details.fact.bindingTargetExemplar", binding.targetTgi.display),
        I18n.text("details.fact.nameLtext", binding.nameKey.map(_.display).getOrElse(I18n.text("common.generatedOnWrite"))),
        I18n.text("details.fact.descriptionLtext", binding.descriptionKey.map(_.display).getOrElse(I18n.text("common.generatedOnWrite"))),
        I18n.text("details.fact.iconPngInstance", binding.iconInstanceId.map(Hex.u32).getOrElse(I18n.text("common.generatedOnWrite")))
      )

  def button(row: ExportPreviewButtonRow, health: ManagedProjectHealth): Vector[String] =
    val target = row.target
    Vector(
      row.buttonLabel,
      I18n.text("details.section.exportSummary"),
      I18n.text("details.fact.state", row.stateLabel),
      I18n.text("details.fact.intent", row.intentLabel),
      I18n.text("details.fact.exportStatus", if row.isSatisfied then I18n.text("export.status.alreadyInDbpf") else I18n.text("export.status.pendingWrite")),
      "",
      I18n.text("details.section.locations"),
      I18n.text("details.fact.currentParentMenu", row.unmanagedLocationLabel),
      I18n.text("details.fact.managedParentMenu", row.plannedLocationLabel),
      "",
      I18n.text("details.section.source"),
      I18n.text("details.fact.sourceFile", target.sourceFile),
      "",
      I18n.text("details.section.order"),
      I18n.text("details.fact.currentItemOrder", target.baseItemOrder.map(_.toString).getOrElse(I18n.text("common.notSet"))),
      I18n.text("details.fact.managedItemOrder", target.desiredItemOrder.map(_.toString).getOrElse(I18n.text("common.notSet")))
    ) ++
      managedHealthLines(health) ++
      Vector(
        "",
        I18n.text("details.section.technicalIdentifiers"),
        I18n.text("details.fact.buttonExemplarTgi", target.targetTgi.display),
        I18n.text("details.fact.buttonId", target.buttonId.getOrElse(I18n.text("common.notSet")))
      )

  def generatedButton(row: ExportPreviewGeneratedButtonRow, health: ManagedProjectHealth): Vector[String] =
    val button = row.generated.button
    Vector(
      row.entryLabel,
      I18n.text("details.section.exportSummary"),
      I18n.text("details.fact.state", row.stateLabel),
      I18n.text("details.fact.intent", row.intentLabel),
      I18n.text("details.fact.exportStatus", if row.isSatisfied then I18n.text("export.status.generatedButtonMatches") else I18n.text("export.status.generatedButtonPending")),
      "",
      I18n.text("details.section.locations"),
      I18n.text("details.fact.managedParentMenu", row.plannedParent.display),
      "",
      I18n.text("details.section.buttonSettings"),
      I18n.text("details.fact.managedItemOrder", button.spec.itemOrder)
    ) ++
      managedHealthLines(health) ++
      Vector(
        "",
        I18n.text("details.section.technicalIdentifiers"),
        I18n.text("details.fact.buttonExemplarTgi", button.entryTgi.display),
        I18n.text("details.fact.buttonId", button.buttonIdHex),
        I18n.text("details.fact.nameLtext", button.nameTgi.display),
        I18n.text("details.fact.descriptionLtext", button.descriptionTgi.display),
        I18n.text("details.fact.iconPng", button.iconTgi.display)
      )

  def healthIssue(row: ExportPreviewHealthIssueRow, health: ManagedProjectHealth): Vector[String] =
    Vector(
      row.entryLabel,
      I18n.text("details.section.exportSummary"),
      I18n.text("details.fact.state", row.stateLabel),
      I18n.text("details.fact.intent", row.intentLabel),
      I18n.text("details.fact.exportStatus", I18n.text("export.status.needsReviewSeeHealth")),
      "",
      I18n.text("details.section.managedProjectStatus"),
      I18n.text("details.fact.state", health.summaryLabel),
      s"- ${row.notesLabel}"
    )

  def many(rows: Vector[DisplayedExportPreviewRow]): Vector[String] =
    val stateCounts = rows.groupBy(_.stateLabel).view.mapValues(_.size).toVector.sortBy(_._1)
    val intentCounts = rows.groupBy(_.intentLabel).view.mapValues(_.size).toVector.sortBy(_._1)
    val entryLines =
      rows
        .take(20)
        .map(row => s"- ${row.entryLabel} - ${row.intentLabel}; ${row.unmanagedLocationLabel} -> ${row.managedLocationLabel}")
    val overflow =
      Option.when(rows.size > entryLines.size)(I18n.text("common.moreRows.bullet", rows.size - entryLines.size))
    Vector(
      I18n.text("export.details.rowsSelected", rows.size),
      I18n.text("details.section.states")
    ) ++ stateCounts.map { case (state, count) => s"- $state: $count" } ++
      Vector("", I18n.text("details.section.intents")) ++ intentCounts.map { case (intent, count) => s"- $intent: $count" } ++
      Vector("", I18n.text("details.section.selectedEntries")) ++ entryLines ++ overflow.toVector ++
      Vector("", I18n.text("export.details.multiSelectionHint"))

  def managedHealthLines(health: ManagedProjectHealth): Vector[String] =
    Vector("", I18n.text("details.section.managedProjectStatus"), I18n.text("details.fact.state", health.summaryLabel))

  def empty(health: ManagedProjectHealth): Vector[String] =
    val healthLines = managedHealthLines(health) ++ health.detailLines.map(line => s"- $line")
    DetailTextGuidance.noExportRowSelected(healthLines.dropWhile(_.isEmpty))

  private def menuSection(label: String, menus: Vector[ExportPreviewMenuRef]): Vector[String] =
    if menus.isEmpty then Vector.empty
    else Vector("", label) ++ menuDetailLines(menus)

  private def menuDetailLines(menus: Vector[ExportPreviewMenuRef]): Vector[String] =
    if menus.isEmpty then Vector(s"- ${ExportPreviewRow.NoExplicitAssignmentLabel}")
    else menus.map(menu => s"- ${menu.detail}")

  private def orderDetailLines(row: ExportPreviewRow): Vector[String] =
    if row.orderHints.isEmpty then Vector.empty
    else Vector("", I18n.text("details.section.order")) ++ row.orderHints.map(hint => s"- ${hint.detail}")

  private def sourceDetailLines(row: ExportPreviewRow): Vector[String] =
    if row.target.sourcePatchFiles.isEmpty then Vector.empty
    else Vector("", I18n.text("details.section.sourceFiles")) ++ row.target.sourcePatchFiles.map(path => s"- $path")

  private def issueDetailLines(row: ExportPreviewRow): Vector[String] =
    if row.issueLabels.isEmpty then Vector.empty
    else Vector("", I18n.text("details.section.writerIssues")) ++ row.issueLabels.map(issue => s"- $issue")

  private def resourceExportStatus(row: ExportPreviewResourceRow): String =
    if row.isSatisfied then I18n.text("export.status.displayResourcesMatch")
    else if row.hasIssue then I18n.text("export.status.needsReviewSeeHealth")
    else I18n.text("export.status.displayResourcesPending")

  private def resourceEditDetailLines(edit: DisplayResourceEdit): Vector[String] =
    edit match
      case DisplayResourceEdit.Text(DisplayTextField.Name, value) =>
        Vector(I18n.text("details.fact.name", value))
      case DisplayResourceEdit.Text(DisplayTextField.Description, value) =>
        Vector(I18n.text("details.fact.description", value))
      case DisplayResourceEdit.IconPng(bytes) =>
        Vector(I18n.text("details.fact.iconPngBytes", bytes.size))

  private def resourceFieldLabel(field: String): String =
    field match
      case "name"        => I18n.text("display.field.name")
      case "description" => I18n.text("display.field.description")
      case "icon"        => I18n.text("display.field.icon")
      case other         => other
end ExportPreviewDetailsText
