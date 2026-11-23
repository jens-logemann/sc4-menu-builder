package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.TgiLookup
import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuAssignmentIndex, MenuButtonExportPlan, MenuExportGeneratedTargetKey, MenuExportPlan, MenuExportTargetKey}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.resource.DisplayResourceConflict

import ManagedProjectHealthClassification.{
  effectiveManagedChangeCount,
  generatedButtonValidationIssues,
  resourceOutputIssues,
  resourceConflictIssues,
  generatedButtonOutputIssues,
  generatedAliasOutputIssues,
  suppressPendingGeneratedAliasFindings,
  externalOverrideIssues,
  externalOrderOverrideIssues,
  exportSetConflictIssues,
  stateFor,
  pendingTargetCount,
  orphanedEntryIssues
}

import ManagedProjectHealthOutputEvidence.FileSystem.latestExistingOutputModifiedAt
import ManagedProjectHealthResourcePlanning.managedResourcePlanning

import java.nio.file.Path

enum ManagedProjectHealthState:
  case NoManagedChanges
  case Current
  case OutputMissing
  case OutputStale
  case ExternalOverride
  case ExportSetConflict
  case NeedsAttention

  def label: String =
    ManagedProjectHealthPresentation.stateLabel(this)

enum ManagedProjectHealthIssue:
  case ProjectDiagnostic(message: String)
  case MissingOutput(path: Path)
  case StaleOutput(pendingTargets: Int)
  case StaleResourceOutput(resourceCount: Int)
  case StaleGeneratedButtonOutput(buttonCount: Int)
  case StaleGeneratedEntryAliasOutput(aliasCount: Int)
  case ExtraOutputTargets(count: Int)
  case ExtraOutputResources(count: Int)
  case ExtraGeneratedButtons(count: Int)
  case ExtraGeneratedEntryAliases(count: Int)
  case ExternalOverride(key: MenuExportTargetKey, managedFiles: Vector[Path], effectiveFiles: Vector[Path])
  case ExternalOrderOverride(targetTgi: TgiKey, managedFiles: Vector[Path], effectiveFiles: Vector[Path])
  case ExternalResourceOverride(key: ManagedResourceOutputKey, managedFiles: Vector[Path], effectiveFiles: Vector[Path])
  case ExportSetConflict(key: MenuExportTargetKey, exportSets: Vector[ManagedExportSet])
  case OrphanedManagedEntries(count: Int)
  case InvalidGeneratedButtonIcon(buttonTgi: TgiKey, reason: String)
  case ConflictingDisplayResources(conflicts: Vector[DisplayResourceConflict])

  def summary: String =
    ManagedProjectHealthPresentation.issueSummary(this)

final case class ManagedProjectHealth(
    state: ManagedProjectHealthState,
    issues: Vector[ManagedProjectHealthIssue],
    expectedOutputFiles: Vector[Path],
    managedChangeCount: Int,
    pendingTargetCount: Int,
    resourceOutputEvaluated: Boolean = false,
    latestOutputModifiedAt: Option[java.time.Instant] = None,
    resourceFindings: ManagedResourceOutputFindings = ManagedResourceOutputFindings.Empty,
    resourceKeysByChangeId: Map[String, Set[ManagedResourceOutputKey]] = Map.empty,
    generatedButtonFindings: ManagedGeneratedButtonOutputFindings = ManagedGeneratedButtonOutputFindings.Empty,
    generatedAliasFindings: ManagedGeneratedEntryAliasOutputFindings = ManagedGeneratedEntryAliasOutputFindings.Empty,
    timings: Vector[PerformanceSpan] = Vector.empty
):
  def issueCount: Int = issues.size
  def hasAttention: Boolean = issues.nonEmpty
  def canRebuildOutput: Boolean =
    ManagedProjectHealthClassification.canRebuildOutput(issues)
  def summaryLabel: String = state.label
  def detailLines: Vector[String] =
    issues.map(_.summary)

object ManagedProjectHealth:
  val Empty: ManagedProjectHealth =
    ManagedProjectHealth(
      state = ManagedProjectHealthState.NoManagedChanges,
      issues = Vector.empty,
      expectedOutputFiles = Vector.empty,
      managedChangeCount = 0,
      pendingTargetCount = 0
    )

  def evaluate(
      load: Option[ManagedProjectLoad],
      base: MenuAssignmentIndex,
      previewPlan: MenuExportPlan,
      outputFolder: Path,
      pluginsFolder: Path,
      floraCycleIndex: Option[FloraCycleIndex] = None,
      resourceIndex: Option[TgiLookup] = None,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      aliasSourceIndex: Option[TgiLookup] = None,
      managedOutputPlan: Option[MenuExportPlan] = None,
      managedOutputButtonPlan: Option[MenuButtonExportPlan] = None,
      explainedRetiredKeys: Set[MenuExportGeneratedTargetKey] = Set.empty
  ): ManagedProjectHealth =
    load match
      case None =>
        Empty
      case Some(loaded) =>
        val timings = PerformanceSpanRecorder()
        val project = loaded.project
        val managedChanges =
          timings.timeWith("managed health: count enabled changes") {
            effectiveManagedChangeCount(project)
          }(count => Vector("enabled" -> count, "total" -> project.changes.size))
        val outputFiles =
          timings.timeWith("managed health: expected output files") {
            expectedOutputFiles(project, outputFolder)
          }(files => Vector("count" -> files.size))
        val generatedButtons =
          timings.timeWith("managed health: generated buttons from project") {
            ManagedGeneratedMenuButtons.fromProject(project)
          }(buttons => Vector("count" -> buttons.size))
        val generatedAliases =
          timings.timeWith("managed health: generated entry aliases from project") {
            ManagedGeneratedEntryAliases.fromProject(project)
          }(aliases => Vector("count" -> aliases.size))
        val resolvedGeneratedAliases =
          aliasSourceIndex match
            case Some(index) =>
              index.prefetch(generatedAliases.map(_.alias.spec.sourceEntry.targetTgi).toSet)
              generatedAliases.map(expected => expected.copy(alias = expected.alias.resolvingUnavailableSourceWith(index)))
            case None =>
              generatedAliases
        val resourcePlanning =
          timings.timeWith("managed health: resource planning") {
            managedResourcePlanning(project, generatedButtons, outputFiles, pluginsFolder, resourceIndex)
          }(planning =>
            Vector(
              "patches" -> planning.plan.patches.size,
              "ltexts" -> planning.plan.ltexts.size,
              "pngs" -> planning.plan.pngs.size,
              "changeIds" -> planning.keysByChangeId.size
            )
          )
        val resourceFindings =
          timings.timeWith("managed health: resource output health") {
            ManagedResourceOutputHealth.evaluate(resourcePlanning.plan, outputFiles, pluginsFolder, resourceIndex)
          }(findings =>
            Vector(
              "stale" -> findings.staleResources,
              "extra" -> findings.extraResources,
              "externalOverrides" -> findings.externalOverrides.size,
              "outputKeys" -> findings.outputKeys.size
            )
          )
        timings.addSpans(resourceFindings.timings)
        val generatedButtonFindings =
          timings.timeWith("managed health: generated button output health") {
            ManagedGeneratedButtonOutputHealth.evaluate(generatedButtons, outputFiles)
          }(findings =>
            Vector(
              "stale" -> findings.staleButtons,
              "extra" -> findings.extraButtons,
              "staleChangeIds" -> findings.staleChangeIds.size
            )
          )
        val generatedAliasFindings =
          timings.timeWith("managed health: generated entry alias output health") {
            suppressPendingGeneratedAliasFindings(
              ManagedGeneratedEntryAliasOutputHealth.evaluate(resolvedGeneratedAliases, outputFiles),
              resolvedGeneratedAliases,
              previewPlan
            )
          }(findings =>
            Vector(
              "stale" -> findings.staleAliases,
              "extra" -> findings.extraAliases,
              "staleChangeIds" -> findings.staleChangeIds.size
            )
          )
        val diagnostics =
          timings.timeWith("managed health: diagnostics") {
            loaded.diagnostics.map(ManagedProjectHealthIssue.ProjectDiagnostic.apply)
          }(issues => Vector("count" -> issues.size))
        val generatedButtonValidation = generatedButtonValidationIssues(generatedButtons)
        val expectedOutputPlan = managedOutputPlan.getOrElse(previewPlan)
        val expectedOutputButtonPlan = managedOutputButtonPlan.getOrElse(buttonPlan)
        val projectIssues =
          if managedChanges == 0 then
            diagnostics ++ generatedButtonValidation
              ++ timings.timeWith("managed health: extra output targets") {
                extraOutputTargetIssues(
                  base,
                  expectedOutputPlan,
                  expectedOutputButtonPlan,
                  outputFiles,
                  pluginsFolder,
                  floraCycleIndex,
                  explainedRetiredKeys
                )
              }(issues => Vector("count" -> issues.size))
              ++ timings.timeWith("managed health: resource output issues") {
                resourceOutputIssues(resourceFindings)
              }(issues => Vector("count" -> issues.size))
              ++ timings.timeWith("managed health: generated button output issues") {
                generatedButtonOutputIssues(generatedButtonFindings)
              }(issues => Vector("count" -> issues.size))
              ++ timings.timeWith("managed health: generated entry alias output issues") {
                generatedAliasOutputIssues(generatedAliasFindings)
              }(issues => Vector("count" -> issues.size))
              ++ resourceConflictIssues(resourcePlanning.plan.conflicts)
          else
            diagnostics ++ generatedButtonValidation ++
              timings.timeWith("managed health: missing output issues") {
                missingOutputIssues(outputFiles)
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: stale output issues") {
                staleOutputIssues(previewPlan, buttonPlan, generatedButtonFindings, generatedAliasFindings, outputFiles)
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: extra output targets") {
                extraOutputTargetIssues(
                  base,
                  expectedOutputPlan,
                  expectedOutputButtonPlan,
                  outputFiles,
                  pluginsFolder,
                  floraCycleIndex,
                  explainedRetiredKeys
                )
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: resource output issues") {
                resourceOutputIssues(resourceFindings)
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: generated button output issues") {
                generatedButtonOutputIssues(generatedButtonFindings)
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: generated entry alias output issues") {
                generatedAliasOutputIssues(generatedAliasFindings)
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: external relationship overrides") {
                externalOverrideIssues(base, outputFiles, pluginsFolder)
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: external order overrides") {
                externalOrderOverrideIssues(base, outputFiles, pluginsFolder)
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: orphaned entry issues") {
                orphanedEntryIssues(project)
              }(issues => Vector("count" -> issues.size)) ++
              timings.timeWith("managed health: export set conflicts") {
                exportSetConflictIssues(project, base)
              }(issues => Vector("count" -> issues.size)) ++
              resourceConflictIssues(resourcePlanning.plan.conflicts)
        val state =
          timings.timeWith("managed health: state") {
            stateFor(managedChanges, projectIssues, previewPlan, buttonPlan, generatedButtonFindings, generatedAliasFindings)
          }(state => Vector("state" -> state.label))
        val pendingTargets =
          timings.timeWith("managed health: pending target count") {
            pendingTargetCount(previewPlan, buttonPlan, generatedButtonFindings, generatedAliasFindings)
          }(count => Vector("count" -> count))
        ManagedProjectHealth(
          state = state,
          issues = projectIssues,
          expectedOutputFiles = outputFiles,
          managedChangeCount = managedChanges,
          pendingTargetCount = pendingTargets,
          resourceOutputEvaluated = true,
          latestOutputModifiedAt = latestExistingOutputModifiedAt(outputFiles),
          resourceFindings = resourceFindings,
          resourceKeysByChangeId = resourcePlanning.keysByChangeId,
          generatedButtonFindings = generatedButtonFindings,
          generatedAliasFindings = generatedAliasFindings,
          timings = timings.result
        )

  def evaluatePreviewOnly(
      load: Option[ManagedProjectLoad],
      previewPlan: MenuExportPlan,
      outputFolder: Path,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty
  ): ManagedProjectHealth =
    load match
      case None =>
        Empty
      case Some(loaded) =>
        val project = loaded.project
        val managedChanges = effectiveManagedChangeCount(project)
        val outputFiles = expectedOutputFiles(project, outputFolder)
        val diagnostics = loaded.diagnostics.map(ManagedProjectHealthIssue.ProjectDiagnostic.apply)
        val generatedButtonValidation = generatedButtonValidationIssues(ManagedGeneratedMenuButtons.fromProject(project))
        val generatedButtonFindings = ManagedGeneratedButtonOutputFindings.Empty
        val generatedAliasFindings = ManagedGeneratedEntryAliasOutputFindings.Empty
        val issues =
          if managedChanges == 0 then diagnostics ++ generatedButtonValidation
          else
            diagnostics ++ generatedButtonValidation ++
              missingOutputIssues(outputFiles) ++
              staleOutputIssues(previewPlan, buttonPlan, generatedButtonFindings, generatedAliasFindings, outputFiles) ++
              orphanedEntryIssues(project)
        ManagedProjectHealth(
          state = stateFor(managedChanges, issues, previewPlan, buttonPlan, generatedButtonFindings, generatedAliasFindings),
          issues = issues,
          expectedOutputFiles = outputFiles,
          managedChangeCount = managedChanges,
          pendingTargetCount = pendingTargetCount(previewPlan, buttonPlan, generatedButtonFindings, generatedAliasFindings),
          latestOutputModifiedAt = latestExistingOutputModifiedAt(outputFiles)
        )

  private def expectedOutputFiles(project: ManagedMenuProject, outputFolder: Path): Vector[Path] =
    ManagedOutputPath.resolveAll(project, outputFolder)

  private def missingOutputIssues(outputFiles: Vector[Path]): Vector[ManagedProjectHealthIssue] =
    ManagedProjectHealthClassification.missingOutputIssues(
      ManagedProjectHealthOutputEvidence.FileSystem.missingOutputFiles(outputFiles)
    )

  private def staleOutputIssues(
      previewPlan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan,
      generatedButtonFindings: ManagedGeneratedButtonOutputFindings,
      generatedAliasFindings: ManagedGeneratedEntryAliasOutputFindings,
      outputFiles: Vector[Path]
  ): Vector[ManagedProjectHealthIssue] =
    val pendingTargets = pendingTargetCount(previewPlan, buttonPlan, generatedButtonFindings, generatedAliasFindings)
    val hasExistingOutput = pendingTargets > 0 && ManagedProjectHealthOutputEvidence.FileSystem.hasExistingOutput(outputFiles)
    ManagedProjectHealthClassification.staleOutputIssues(pendingTargets, hasExistingOutput)

  private def extraOutputTargetIssues(
      base: MenuAssignmentIndex,
      previewPlan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan,
      outputFiles: Vector[Path],
      pluginsFolder: Path,
      floraCycleIndex: Option[FloraCycleIndex],
      explainedRetiredKeys: Set[MenuExportGeneratedTargetKey]
  ): Vector[ManagedProjectHealthIssue] =
    val existingFiles = ManagedProjectHealthOutputEvidence.FileSystem.existingOutputFiles(outputFiles)
    ManagedProjectHealthClassification.extraOutputTargetIssues(
      base, previewPlan, buttonPlan, existingFiles, pluginsFolder, floraCycleIndex, explainedRetiredKeys
    )
