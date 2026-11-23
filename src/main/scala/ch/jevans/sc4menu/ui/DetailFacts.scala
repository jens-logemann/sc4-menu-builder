package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.LocatedSubmenuButton

object DetailFacts:
  def entryTooltipFacts(row: EntryTableRow): Vector[(String, String)] =
    val sourcePath = row.sourceGroupingPath.map(_.toString).getOrElse(I18n.text("common.notResolved"))
    Vector(
      I18n.text("details.fact.menu.label") -> row.menuLabel,
    ) ++ row.menuRelationship.tooltipFacts ++ Vector(
      I18n.text("details.fact.sourceFile.label") -> sourcePath,
      I18n.text("details.fact.placementSource.label") -> row.sourceLabelForDisplay,
      I18n.text("details.fact.locationReview.label") -> row.locationReviewState.label,
      I18n.text("details.fact.installStatus.label") -> row.installStatusLabel,
      I18n.text("details.fact.overrideStatus.label") -> row.visibilityLabel,
      I18n.text("details.fact.kind.label") -> row.kindLabel,
      I18n.text("details.fact.itemOrder.label") -> row.itemOrderLabel,
      I18n.text("details.fact.technicalId.label") -> row.targetTgi.display
    )

  def entryTooltipLists(row: EntryTableRow): Vector[(String, Vector[String])] =
    row.menuRelationship.tooltipLists

  def menuButtonTooltipFacts(button: LocatedSubmenuButton, parentLabel: String): Vector[(String, String)] =
    Vector(
      I18n.text("details.fact.parent.label") -> parentLabel,
      I18n.text("details.fact.sourceFile.label") -> button.relativePath.toString,
      I18n.text("details.fact.itemOrder.label") -> button.definition.itemOrderValue.map(_.toString).getOrElse(I18n.text("common.default")),
      I18n.text("details.fact.buttonId.label") -> button.definition.displayId,
      I18n.text("details.fact.technicalId.label") -> button.definition.entryTgi.display
    )
end DetailFacts
