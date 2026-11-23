package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.model.Hex

object GeneratedMenuButtonDetailsText:
  def renderCreateDialog(parentLabel: String, parentId: Int, defaultItemOrder: Int): String =
    render(parentLabel, parentId, defaultItemOrder, includeGuidance = false)

  def render(parentLabel: String, parentId: Int, defaultItemOrder: Int, includeGuidance: Boolean = true): String =
    val guidance =
      if includeGuidance then Vector(I18n.text("generatedButton.details.guidance"), "")
      else Vector.empty
    (
      Vector(I18n.text("generatedButton.details.title")) ++
        guidance ++
        Vector(
          I18n.text("details.section.locationAndSource"),
          I18n.text("details.fact.parentMenu", parentLabel),
          I18n.text("details.fact.parentMenuId", Hex.u32(parentId)),
          "",
          I18n.text("generatedButton.details.section.buttonSettings"),
          I18n.text("generatedButton.details.initialItemOrder", defaultItemOrder),
          "",
          I18n.text("generatedButton.details.section.generatedOutput"),
          s"- ${I18n.text("generatedButton.details.output.miscCatalog")}",
          s"- ${I18n.text("generatedButton.details.output.nameLtext")}",
          s"- ${I18n.text("generatedButton.details.output.descriptionLtext")}",
          s"- ${I18n.text("generatedButton.details.output.pngIcon")}",
          "",
          I18n.text("details.section.technicalIdentifiers"),
          I18n.text("generatedButton.details.generatedButtonId", I18n.text("generatedButton.details.generatedButtonId.pending"))
        )
    ).mkString(System.lineSeparator())
end GeneratedMenuButtonDetailsText
