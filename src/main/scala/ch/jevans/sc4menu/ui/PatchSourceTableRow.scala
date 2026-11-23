package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.nio.file.Path

final case class PatchSourceContentFilter(
    relativePath: Path,
    parentIds: Set[String],
    label: String
):
  def matchesPatchFile(path: Path): Boolean =
    PatchSourceContentFilter.sameRelativePath(path, relativePath)

object PatchSourceContentFilter:
  def sameRelativePath(left: Path, right: Path): Boolean =
    left.normalize().toString.equalsIgnoreCase(right.normalize().toString)

final case class PatchSourceTableRow(
    file: Path,
    absoluteFile: Option[Path],
    cohortCount: Int,
    targetCount: Int,
    effectiveAssignmentCount: Int,
    declaredAssignmentCount: Int,
    overriddenAssignmentCount: Int,
    assignmentSummary: String,
    assignmentDetails: String,
    contentFilter: Option[PatchSourceContentFilter]
):
  def hasEffectiveMenuAssignments: Boolean =
    effectiveAssignmentCount > 0

  lazy val searchText: String =
    Vector(
      file.toString,
      absoluteFile.map(_.toString).getOrElse(""),
      cohortCount.toString,
      targetCount.toString,
      effectiveAssignmentCount.toString,
      declaredAssignmentCount.toString,
      overriddenAssignmentCount.toString,
      assignmentSummary,
      assignmentDetails
    ).mkString(" ").toLowerCase(java.util.Locale.ROOT)

  def tableValues: Array[AnyRef] =
    Array[AnyRef](
      file.toString,
      assignmentSummary,
      Int.box(cohortCount),
      Int.box(targetCount)
    )

  def detailsText: String =
    val currentEffect =
      if hasEffectiveMenuAssignments then I18n.text("diagnostics.patchSources.effect.placesEntries")
      else I18n.text("diagnostics.patchSources.effect.noPlacement")
    val contentsAction =
      if contentFilter.nonEmpty then I18n.text("common.available")
      else I18n.text("diagnostics.patchSources.contentsUnavailable")
    (
      Vector(
        I18n.text("diagnostics.patchSources.details.title"),
        I18n.text("diagnostics.patchSources.details.guidance"),
        "",
        I18n.text("details.fact.patchSourceFile", file.toString),
        I18n.text("details.fact.fullPath", absoluteFile.map(_.toString).getOrElse(I18n.text("common.notAvailable"))),
        I18n.text("details.fact.currentEffect", currentEffect),
        "",
        I18n.text("details.section.menuAssignments"),
        I18n.text("details.fact.summary", assignmentSummary),
        I18n.text("details.fact.effectiveAssignments", effectiveAssignmentCount),
        I18n.text("details.fact.declaredAssignments", declaredAssignmentCount),
        I18n.text("details.fact.overriddenAssignments", overriddenAssignmentCount),
        I18n.text("details.fact.showContentsAction", contentsAction),
        "",
        I18n.text("details.section.patchRecords"),
        I18n.text("details.fact.patchCohorts", cohortCount),
        I18n.text("details.fact.patchTargets", targetCount),
        "",
        I18n.text("details.section.notes"),
        s"- $assignmentDetails"
      ) ++
        Option
          .when(!hasEffectiveMenuAssignments && declaredAssignmentCount > 0)(
            I18n.text("diagnostics.patchSources.note.clearHideFilter")
          )
          .toVector
    ).mkString(System.lineSeparator())

  def fileTooltip: String =
    HtmlTooltips.rich(
      title = I18n.text("diagnostics.patchSources.tooltip.file.title"),
      facts = Vector(
        I18n.text("details.fact.relativePath.label") -> file.toString,
        I18n.text("details.fact.fullPath.label") -> absoluteFile.map(_.toString).getOrElse(I18n.text("common.notAvailable")),
        I18n.text("details.fact.currentEffect.label") -> (if hasEffectiveMenuAssignments then I18n.text("diagnostics.patchSources.effect.placesEntries") else I18n.text("diagnostics.patchSources.effect.noPlacement")),
        I18n.text("details.fact.patchCohorts.label") -> cohortCount.toString,
        I18n.text("details.fact.patchTargets.label") -> targetCount.toString,
        I18n.text("details.fact.effectiveMenuAssignments.label") -> effectiveAssignmentCount.toString
      ),
      notes = Vector(I18n.text("diagnostics.patchSources.tooltip.file.note"))
    )

  def assignmentTooltip: String =
    HtmlTooltips.rich(
      title = I18n.text("details.section.menuAssignments"),
      paragraphs = Vector(assignmentDetails),
      facts = Vector(
        I18n.text("details.fact.effective.label") -> effectiveAssignmentCount.toString,
        I18n.text("details.fact.declared.label") -> declaredAssignmentCount.toString,
        I18n.text("details.fact.overridden.label") -> overriddenAssignmentCount.toString
      ),
      notes = Vector(I18n.text("diagnostics.patchSources.tooltip.assignments.note"))
    )
end PatchSourceTableRow
