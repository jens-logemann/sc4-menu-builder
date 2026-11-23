package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.model.Hex

object EntryDetailsText:
  def render(selected: EntryTableRow, sourceLocationLines: Vector[String], overrideLines: Vector[String] = Vector.empty): String =
    val displayLines =
      Vector(
        selected.displayLabel,
        "",
        I18n.text("details.fact.displayEdit", if selected.hasDisplayResourceEdit then selected.sourceLabelForDisplay else I18n.text("common.none")),
        I18n.text("details.fact.currentDisplayName", selected.displayLabel),
        I18n.text("details.fact.originalDisplayName", selected.entryLabel),
        I18n.text("details.fact.displayDescription", selected.displayDescription.getOrElse(""))
      )
    val sourceAndOverrideLines =
      selected.vanillaEntry match
        case Some(entry) =>
          sourceLocationLines ++ overrideLines ++ Vector(I18n.text("details.fact.dbpfState", entry.sourceState))
        case None =>
          sourceLocationLines ++ overrideLines ++ placementSourceLines(selected)
    val sourceLines =
      Vector(
        "",
        I18n.text("details.section.locationAndSource"),
        I18n.text("details.fact.menu", selected.menuLabel)
      ) ++ selected.menuRelationship.detailLines ++ sourceAndOverrideLines ++ Vector(
        I18n.text("details.fact.placementSource", selected.sourceLabelForDisplay),
        I18n.text("details.fact.locationReview", selected.locationReviewState.label),
        I18n.text("details.fact.installStatus", selected.installStatusLabel),
        I18n.text("details.fact.overrideStatus", selected.visibilityLabel),
        I18n.text("details.fact.menuEditStatus", selected.menuEditBlockReason.getOrElse(I18n.text("common.editable")))
      )
    val catalogLines =
      Vector(
        "",
        I18n.text("details.section.catalog"),
        I18n.text("details.fact.catalogItemKind", selected.kindLabel),
        I18n.text("details.fact.catalogItemOrder", selected.itemOrderLabel),
        I18n.text("details.fact.catalogPlopCost", selected.plopCostLabel),
        I18n.text("details.fact.catalogWorth", selected.worthLabel),
        I18n.text("details.fact.linkedLotSize", selected.catalogLotSizeLabel)
      )
    val resourceLines =
      Vector(
        "",
        I18n.text("details.section.displayResources"),
        I18n.text("details.fact.displayIconResource", selected.displayIconSummary),
        I18n.text("details.fact.originalIconResource", selected.iconSummary)
      )
    val draftLines =
      selected.draftStateLabel
        .map(label =>
          Vector(
            "",
            I18n.text("details.section.draftChanges"),
            I18n.text("details.fact.draftState", label),
            I18n.text("details.fact.draftItemOrder", selected.draftOrderHint.map(value => s"$value (${Hex.u32(value)})").getOrElse(I18n.text("common.notSet")))
          )
        )
        .getOrElse(Vector.empty)
    val floraLines =
      if selected.relatedFloraTargets.isEmpty then Vector.empty
      else
        Vector(
          "",
          I18n.text("details.section.relatedFloraExemplars"),
          I18n.text("details.fact.visibleRowRepresents", selected.relatedFloraTargets.size + 1),
          I18n.text("details.note.floraCycleMoveTogether")
        ) ++ selected.relatedFloraTargets.map(tgi => s"- ${tgi.display}")
    val technicalLines =
      Vector(
        "",
        I18n.text("details.section.technicalIdentifiers"),
        I18n.text("details.fact.targetExemplarTgi", selected.targetTgi.display),
        I18n.text("details.fact.menuParentId", selected.parentId)
      ) ++ technicalSourceLines(selected)
    (displayLines ++ sourceLines ++ catalogLines ++ resourceLines ++ draftLines ++ floraLines ++ technicalLines)
      .mkString(System.lineSeparator())

  private def placementSourceLines(selected: EntryTableRow): Vector[String] =
    selected.patchAssignment match
      case Some(assignment) =>
        MenuEntryUiKeys
          .realPatchFile(assignment)
          .map(path => Vector(I18n.text("details.fact.generatedInstalledPatchFile", path)))
          .getOrElse(Vector.empty)
      case None =>
        Vector.empty

  private def technicalSourceLines(selected: EntryTableRow): Vector[String] =
    selected.patchAssignment match
      case Some(assignment) =>
        Vector(
          I18n.text("details.fact.patchCohortTgi", assignment.patchTgi.display),
          I18n.text("details.fact.patchedPropertyId", Hex.u32(assignment.sourcePropertyId))
        )
      case None =>
        selected.vanillaEntry
          .map(entry =>
            Vector(
              I18n.text("details.fact.sc4PlacementProperty", entry.placement.source),
              I18n.text("details.fact.placementPropertyValue", entry.placement.sourceValue),
              I18n.text("details.fact.placementPropertyId", Hex.u32(entry.sourcePropertyId))
            )
          )
          .getOrElse(Vector.empty)
end EntryDetailsText
