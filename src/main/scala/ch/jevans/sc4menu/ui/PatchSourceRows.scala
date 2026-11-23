package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{MenuEntryAssignment, PatchedItemKind, SubmenuPackageFacts}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Path

object PatchSourceRows:
  def build(
      value: MenuBuilderSnapshot,
      parentLabel: String => String,
      absoluteFile: Path => Option[Path]
  ): Vector[PatchSourceTableRow] =
    val effectiveByFile = assignmentsByFile(value.assignmentIndex.assignments)
    val overriddenByFile = assignmentsByFile(value.assignmentIndex.overriddenAssignments)
    value.submenuFacts
      .filter(_.patchCohortCount > 0)
      .map { fact =>
        val relativePath = fact.packageIndex.file.relativePath
        val key = normalizedPathKey(relativePath)
        row(
          fact = fact,
          parentLabel = parentLabel,
          absoluteFile = absoluteFile(relativePath),
          effectiveAssignments = effectiveByFile.getOrElse(key, Vector.empty),
          overriddenAssignments = overriddenByFile.getOrElse(key, Vector.empty)
        )
      }

  private def row(
      fact: SubmenuPackageFacts,
      parentLabel: String => String,
      absoluteFile: Option[Path],
      effectiveAssignments: Vector[MenuEntryAssignment],
      overriddenAssignments: Vector[MenuEntryAssignment]
  ): PatchSourceTableRow =
    val relativePath = fact.packageIndex.file.relativePath
    val targetCount = fact.patchCohorts.map(_.targetCount).sum
    val declaredAssignmentCount =
      fact.patchCohorts.map(cohort => cohort.targetCount * cohort.assignments.size).sum
    val groupedAssignments =
      effectiveAssignments
        .groupMapReduce(assignment => (assignment.itemKind, assignment.parentId))(_ => 1)(_ + _)
        .map { case ((kind, parentId), count) =>
          val label = MenuLabelText.withoutTrailingButtonId(parentLabel(parentId))
          (kind, parentId, label, count)
        }
        .toVector
        .sortBy { case (kind, parentId, label, _) =>
          (kind.toString, label.toLowerCase(java.util.Locale.ROOT), parentId)
        }
    val assignmentLines =
      groupedAssignments.map { case (kind, _, label, count) =>
        s"${count} ${kindLabel(kind, count)} -> $label"
      }
    val parentIds = groupedAssignments.map { case (_, parentId, _, _) => parentId }.toSet
    val summary =
      if assignmentLines.nonEmpty then
        val visible = assignmentLines.take(3).mkString("; ")
        val hidden = assignmentLines.size - 3
        if hidden > 0 then s"$visible; +$hidden more" else visible
      else if declaredAssignmentCount > 0 then I18n.text("diagnostics.patchSources.summary.noEffectiveAssignments")
      else I18n.text("diagnostics.patchSources.summary.noMenuPlacementAssignments")
    val details =
      if assignmentLines.nonEmpty then
        val suffix =
          if overriddenAssignments.nonEmpty then
            " " + I18n.text("diagnostics.patchSources.details.overriddenSuffix", overriddenAssignments.size)
          else ""
        I18n.text("diagnostics.patchSources.details.effectiveAssignments", assignmentLines.mkString("; "), suffix)
      else if declaredAssignmentCount > 0 then
        I18n.text("diagnostics.patchSources.details.declaredButIneffective", declaredAssignmentCount)
      else
        I18n.text("diagnostics.patchSources.details.noSupportedPlacement", fact.patchCohortCount, targetCount)
    PatchSourceTableRow(
      file = relativePath,
      absoluteFile = absoluteFile,
      cohortCount = fact.patchCohortCount,
      targetCount = targetCount,
      effectiveAssignmentCount = effectiveAssignments.size,
      declaredAssignmentCount = declaredAssignmentCount,
      overriddenAssignmentCount = overriddenAssignments.size,
      assignmentSummary = summary,
      assignmentDetails = details,
      contentFilter = Option.when(parentIds.nonEmpty)(
        PatchSourceContentFilter(
          relativePath = relativePath,
          parentIds = parentIds,
          label = relativePath.getFileName.toString
        )
      )
    )

  private def assignmentsByFile(assignments: Vector[MenuEntryAssignment]): Map[String, Vector[MenuEntryAssignment]] =
    assignments.groupBy(assignment => normalizedPathKey(assignment.patchFile))

  private def normalizedPathKey(path: Path): String =
    path.normalize().toString.toLowerCase(java.util.Locale.ROOT)

  private def kindLabel(kind: PatchedItemKind, count: Int): String =
    val key = kind match
      case PatchedItemKind.Building => if count == 1 then "diagnostics.patchSources.kind.building.one" else "diagnostics.patchSources.kind.building.many"
      case PatchedItemKind.Flora    => if count == 1 then "diagnostics.patchSources.kind.flora.one" else "diagnostics.patchSources.kind.flora.many"
      case PatchedItemKind.Network  => if count == 1 then "diagnostics.patchSources.kind.network.one" else "diagnostics.patchSources.kind.network.many"
      case PatchedItemKind.Unknown  => if count == 1 then "diagnostics.patchSources.kind.unknown.one" else "diagnostics.patchSources.kind.unknown.many"
    I18n.text(key)
end PatchSourceRows
