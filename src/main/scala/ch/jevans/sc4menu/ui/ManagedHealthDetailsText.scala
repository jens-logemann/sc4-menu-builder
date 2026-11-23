package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedOutputFolderRepairRecommendation, ManagedProjectHealth, ManagedProjectHealthIssue}

object ManagedHealthDetailsText:
  def lines(
      health: ManagedProjectHealth,
      canRebuildOutput: Boolean,
      canResolveExportSets: Boolean,
      outputFolderRepair: Option[ManagedOutputFolderRepairRecommendation] = None
  ): Vector[String] =
    Vector(
      I18n.text("health.details.title"),
      I18n.text("details.section.summary"),
      I18n.text("details.fact.state", health.summaryLabel),
      I18n.text("health.details.trackedManagedChanges", health.managedChangeCount),
      I18n.text("health.details.dbpfTargetsToWrite", health.pendingTargetCount),
      I18n.text("health.details.resourceComparison", if health.resourceOutputEvaluated then I18n.text("common.checked") else I18n.text("common.notCheckedYet"))
    ) ++
      outputFileLines(health) ++
      findingLines(health, outputFolderRepair) ++
      repairLines(canRebuildOutput, canResolveExportSets, outputFolderRepair) ++
      externalOverrideLines(health) ++
      conflictSetLines(health)

  def text(
      health: ManagedProjectHealth,
      canRebuildOutput: Boolean,
      canResolveExportSets: Boolean,
      outputFolderRepair: Option[ManagedOutputFolderRepairRecommendation] = None
  ): String =
    lines(health, canRebuildOutput, canResolveExportSets, outputFolderRepair).mkString(System.lineSeparator())

  private def outputFileLines(health: ManagedProjectHealth): Vector[String] =
    if health.expectedOutputFiles.isEmpty then
      Vector("", I18n.text("health.details.generatedOutputFiles"), I18n.text("health.details.noOutputFiles"))
    else
      Vector("", I18n.text("health.details.generatedOutputFiles")) ++ health.expectedOutputFiles.map(path => s"- $path")

  private def findingLines(
      health: ManagedProjectHealth,
      outputFolderRepair: Option[ManagedOutputFolderRepairRecommendation]
  ): Vector[String] =
    if health.issues.isEmpty then
      Vector("", I18n.text("details.section.findings"), I18n.text("health.details.noIssues"))
    else if outputFolderRepair.nonEmpty then
      val regularIssues = health.issues.filterNot(isExternalOverride)
      val externalOverrideCount = health.issues.count(isExternalOverride)
      val externalOverrideFileCount =
        health.issues.flatMap(externalOverrideFiles).distinct.size
      val summarizedIssues =
        regularIssues.map(shortIssueSummary) ++
          Option
            .when(externalOverrideCount > 0)(
              I18n.text("health.details.finding.externalOverrideSummary", externalOverrideCount, externalOverrideFileCount)
            )
            .toVector
      Vector("", I18n.text("details.section.findings")) ++ summarizedIssues.zipWithIndex.map { case (summary, index) =>
        s"${index + 1}. $summary"
      }
    else
      Vector("", I18n.text("details.section.findings")) ++ health.issues.zipWithIndex.map { case (issue, index) =>
        s"${index + 1}. ${issue.summary}"
      }

  private def repairLines(
      canRebuildOutput: Boolean,
      canResolveExportSets: Boolean,
      outputFolderRepair: Option[ManagedOutputFolderRepairRecommendation]
  ): Vector[String] =
    val lines = Vector.newBuilder[String]
    outputFolderRepair match
      case Some(recommendation) =>
        lines += I18n.text("health.dialog.switchOutputFolder")
        lines += I18n.text("health.details.currentOutputFolder", recommendation.currentOutputFolder)
        lines += I18n.text("health.details.suggestedDefaultOutputFolder", recommendation.recommendedOutputFolder)
      case None =>
        if canRebuildOutput then
          lines += I18n.text("health.details.repair.rebuildOutput")
    if canResolveExportSets then
      lines += I18n.text("health.details.repair.disableConflictingSets")
    val result = lines.result()
    if result.isEmpty then Vector.empty else Vector("", I18n.text("health.details.availableRepairs")) ++ result

  private def shortIssueSummary(issue: ManagedProjectHealthIssue): String =
    issue match
      case ManagedProjectHealthIssue.StaleOutput(pendingTargets) =>
        I18n.text("health.details.finding.staleOutput", pendingTargets)
      case _ =>
        issue.summary

  private def isExternalOverride(issue: ManagedProjectHealthIssue): Boolean =
    externalOverrideFiles(issue).nonEmpty

  private def externalOverrideFiles(issue: ManagedProjectHealthIssue): Vector[java.nio.file.Path] =
    issue match
      case ManagedProjectHealthIssue.ExternalOverride(_, _, effectiveFiles)         => effectiveFiles
      case ManagedProjectHealthIssue.ExternalOrderOverride(_, _, effectiveFiles)    => effectiveFiles
      case ManagedProjectHealthIssue.ExternalResourceOverride(_, _, effectiveFiles) => effectiveFiles
      case _                                                                       => Vector.empty

  private def externalOverrideLines(health: ManagedProjectHealth): Vector[String] =
    val overrideSources =
      health.issues
        .collect {
          case issue if isExternalOverride(issue) => externalOverrideFiles(issue)
        }
        .flatten
        .distinct
    if overrideSources.isEmpty then Vector.empty
    else Vector("", I18n.text("health.details.externalOverrideFiles")) ++ overrideSources.map(path => s"- $path")

  private def conflictSetLines(health: ManagedProjectHealth): Vector[String] =
    val conflictSets =
      health.issues.collect { case ManagedProjectHealthIssue.ExportSetConflict(_, exportSets) => exportSets }.flatten.distinct
    if conflictSets.isEmpty then Vector.empty
    else Vector("", I18n.text("health.details.conflictingExportSets")) ++ conflictSets.map(set => s"- ${set.label} (${set.id}) -> ${set.outputFileName}")
end ManagedHealthDetailsText
