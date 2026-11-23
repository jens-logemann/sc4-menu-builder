package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuAssignmentIndex, MenuButtonExportPlan, MenuExportGeneratedTargetKey, MenuExportPlan, MenuExportTargetKey}
import ch.jevans.sc4menu.resource.DisplayResourceConflict
import java.nio.file.Path

/** Pure reduction of captured project, plan and output findings; observation remains evaluator-owned. */
private[managed] object ManagedProjectHealthClassification:
  def effectiveManagedChangeCount(project: ManagedMenuProject): Int =
    val projectedCount = project.changes.count(_.enabled)
    if projectedCount == 0 && project.draftOverlay.exists(_.changes.exists(_.enabled)) then 1
    else projectedCount

  def generatedButtonValidationIssues(buttons: Vector[ManagedGeneratedMenuButton]): Vector[ManagedProjectHealthIssue] =
    buttons.flatMap { managed =>
      managed.button.validateIconPng.left.toOption.map(reason =>
        ManagedProjectHealthIssue.InvalidGeneratedButtonIcon(managed.button.entryTgi, reason)
      )
    }

  def resourceOutputIssues(findings: ManagedResourceOutputFindings): Vector[ManagedProjectHealthIssue] =
    findings.diagnostics.map(ManagedProjectHealthIssue.ProjectDiagnostic.apply) ++
      Option.when(findings.staleResources > 0)(ManagedProjectHealthIssue.StaleResourceOutput(findings.staleResources)).toVector ++
      Option.when(findings.extraResources > 0)(ManagedProjectHealthIssue.ExtraOutputResources(findings.extraResources)).toVector ++
      findings.externalOverrides.map(overrideInfo =>
        ManagedProjectHealthIssue.ExternalResourceOverride(
          key = overrideInfo.key,
          managedFiles = overrideInfo.managedFiles,
          effectiveFiles = overrideInfo.effectiveFiles
        )
      )

  def resourceConflictIssues(conflicts: Vector[DisplayResourceConflict]): Vector[ManagedProjectHealthIssue] =
    Option.when(conflicts.nonEmpty)(ManagedProjectHealthIssue.ConflictingDisplayResources(conflicts)).toVector

  def generatedButtonOutputIssues(findings: ManagedGeneratedButtonOutputFindings): Vector[ManagedProjectHealthIssue] =
    findings.diagnostics.map(ManagedProjectHealthIssue.ProjectDiagnostic.apply) ++
      Option.when(findings.staleButtons > 0)(ManagedProjectHealthIssue.StaleGeneratedButtonOutput(findings.staleButtons)).toVector ++
      Option.when(findings.extraButtons > 0)(ManagedProjectHealthIssue.ExtraGeneratedButtons(findings.extraButtons)).toVector

  def generatedAliasOutputIssues(findings: ManagedGeneratedEntryAliasOutputFindings): Vector[ManagedProjectHealthIssue] =
    findings.diagnostics.map(ManagedProjectHealthIssue.ProjectDiagnostic.apply) ++
      Option.when(findings.staleAliases > 0)(ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(findings.staleAliases)).toVector ++
      Option.when(findings.extraAliases > 0)(ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(findings.extraAliases)).toVector

  def suppressPendingGeneratedAliasFindings(
      findings: ManagedGeneratedEntryAliasOutputFindings,
      aliases: Vector[ManagedGeneratedEntryAlias],
      previewPlan: MenuExportPlan
  ): ManagedGeneratedEntryAliasOutputFindings =
    if findings.staleAliases == 0 || previewPlan.changedTargets.isEmpty then findings
    else
      val pendingEntryTgis = previewPlan.changedTargets.map(_.key.entry.targetTgi).toSet
      val pendingAliasIds =
        aliases.iterator
          .filter(expected => pendingEntryTgis.contains(expected.alias.entryRef.targetTgi))
          .map(_.changeId)
          .toSet
      val suppressedIds = findings.staleChangeIds.intersect(pendingAliasIds)
      if suppressedIds.isEmpty then findings
      else
        findings.copy(
          staleAliases = math.max(0, findings.staleAliases - suppressedIds.size),
          staleChangeIds = findings.staleChangeIds -- suppressedIds
        )

  def externalOverrideIssues(
      base: MenuAssignmentIndex,
      outputFiles: Vector[Path],
      pluginsFolder: Path
  ): Vector[ManagedProjectHealthIssue] =
    if outputFiles.isEmpty then Vector.empty
    else
      val matcher = ManagedOutputPath.matcher(outputFiles, pluginsFolder)
      val effectiveByKey = base.assignments.groupBy(MenuExportTargetKey.forAssignment)
      base.overriddenAssignments
        .filter(assignment => matcher.matches(assignment.patchFile))
        .groupBy(MenuExportTargetKey.forAssignment)
        .toVector
        .flatMap { case (key, managedAssignments) =>
          val externalEffectiveFiles =
            effectiveByKey
              .getOrElse(key, Vector.empty)
              .map(_.patchFile)
              .filterNot(matcher.matches)
              .distinct
          Option.when(externalEffectiveFiles.nonEmpty) {
            ManagedProjectHealthIssue.ExternalOverride(
              key = key,
              managedFiles = managedAssignments.map(_.patchFile).distinct,
              effectiveFiles = externalEffectiveFiles
            )
          }
        }
        .sortBy(_.summary)

  def externalOrderOverrideIssues(
      base: MenuAssignmentIndex,
      outputFiles: Vector[Path],
      pluginsFolder: Path
  ): Vector[ManagedProjectHealthIssue] =
    if outputFiles.isEmpty then Vector.empty
    else
      val matcher = ManagedOutputPath.matcher(outputFiles, pluginsFolder)
      val effectiveByTarget = base.orderPatches.groupBy(_.targetTgi)
      base.overriddenOrderPatches
        .filter(patch => matcher.matches(patch.patchFile))
        .groupBy(_.targetTgi)
        .toVector
        .flatMap { case (targetTgi, managedPatches) =>
          val externalEffectiveFiles =
            effectiveByTarget
              .getOrElse(targetTgi, Vector.empty)
              .map(_.patchFile)
              .filterNot(matcher.matches)
              .distinct
          Option.when(externalEffectiveFiles.nonEmpty) {
            ManagedProjectHealthIssue.ExternalOrderOverride(
              targetTgi = targetTgi,
              managedFiles = managedPatches.map(_.patchFile).distinct,
              effectiveFiles = externalEffectiveFiles
            )
          }
        }
        .sortBy(_.summary)

  def exportSetConflictIssues(
      project: ManagedMenuProject,
      base: MenuAssignmentIndex
  ): Vector[ManagedProjectHealthIssue] =
    val advancedSets =
      project.exportSets.filter(set =>
        set.enabled &&
          set.id != ManagedMenuProject.DefaultExportSetId &&
          set.changeIds.nonEmpty
      )
    if advancedSets.size < 2 then Vector.empty
    else
      advancedSets
        .flatMap { exportSet =>
          MenuExportPlan
            .fromDraft(project.toDraft(base, Some(exportSet.id)))
            .targets
            .map(target => target.key -> exportSet)
        }
        .groupBy(_._1)
        .toVector
        .flatMap { case (key, entries) =>
          val sets = entries.map(_._2).distinct
          val outputFiles = sets.map(_.outputFileName).distinct
          Option.when(outputFiles.size > 1)(ManagedProjectHealthIssue.ExportSetConflict(key, sets))
        }
        .sortBy(_.summary)

  def stateFor(
      managedChanges: Int,
      issues: Vector[ManagedProjectHealthIssue],
      previewPlan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan,
      generatedButtonFindings: ManagedGeneratedButtonOutputFindings,
      generatedAliasFindings: ManagedGeneratedEntryAliasOutputFindings
  ): ManagedProjectHealthState =
    if issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ProjectDiagnostic]) then ManagedProjectHealthState.NeedsAttention
    else if issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ConflictingDisplayResources]) then ManagedProjectHealthState.NeedsAttention
    else if issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.InvalidGeneratedButtonIcon]) then ManagedProjectHealthState.NeedsAttention
    else if issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExportSetConflict]) then ManagedProjectHealthState.ExportSetConflict
    else if issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.OrphanedManagedEntries]) then ManagedProjectHealthState.NeedsAttention
    else if issues.exists(issue =>
        issue.isInstanceOf[ManagedProjectHealthIssue.ExternalOverride] ||
          issue.isInstanceOf[ManagedProjectHealthIssue.ExternalOrderOverride] ||
          issue.isInstanceOf[ManagedProjectHealthIssue.ExternalResourceOverride]
      )
    then ManagedProjectHealthState.ExternalOverride
    else if issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.MissingOutput]) then ManagedProjectHealthState.OutputMissing
    else if issues.exists(issue =>
          issue.isInstanceOf[ManagedProjectHealthIssue.StaleResourceOutput] ||
          issue.isInstanceOf[ManagedProjectHealthIssue.StaleGeneratedButtonOutput] ||
          issue.isInstanceOf[ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput] ||
          issue.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets] ||
          issue.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputResources] ||
          issue.isInstanceOf[ManagedProjectHealthIssue.ExtraGeneratedButtons] ||
          issue.isInstanceOf[ManagedProjectHealthIssue.ExtraGeneratedEntryAliases]
      )
    then ManagedProjectHealthState.OutputStale
    else if managedChanges == 0 then ManagedProjectHealthState.NoManagedChanges
    else if pendingTargetCount(previewPlan, buttonPlan, generatedButtonFindings, generatedAliasFindings) > 0 then ManagedProjectHealthState.OutputStale
    else ManagedProjectHealthState.Current

  def pendingTargetCount(
      previewPlan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan,
      generatedButtonFindings: ManagedGeneratedButtonOutputFindings,
      generatedAliasFindings: ManagedGeneratedEntryAliasOutputFindings
  ): Int =
    previewPlan.changedTargets.size + buttonPlan.changedTargets.size + generatedButtonFindings.staleButtons + generatedAliasFindings.staleAliases

  def orphanedEntryIssues(project: ManagedMenuProject): Vector[ManagedProjectHealthIssue] =
    val count = project.enabledChanges().count {
      case ManagedMenuChange(_, ManagedMenuOperation.OrphanAssignment(_, _, _), _, _) => true
      case _                                                                         => false
    }
    Option.when(count > 0)(ManagedProjectHealthIssue.OrphanedManagedEntries(count)).toVector

  def canRebuildOutput(issues: Vector[ManagedProjectHealthIssue]): Boolean =
    !issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.InvalidGeneratedButtonIcon]) && issues.exists {
      case ManagedProjectHealthIssue.MissingOutput(_)      => true
      case ManagedProjectHealthIssue.StaleOutput(_)        => true
      case ManagedProjectHealthIssue.StaleResourceOutput(_) => true
      case ManagedProjectHealthIssue.StaleGeneratedButtonOutput(_) => true
      case ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(_) => true
      case ManagedProjectHealthIssue.ExtraOutputTargets(_) => true
      case ManagedProjectHealthIssue.ExtraOutputResources(_) => true
      case ManagedProjectHealthIssue.ExtraGeneratedButtons(_) => true
      case ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(_) => true
      case _                                               => false
    }

  def missingOutputIssues(missingFiles: Vector[Path]): Vector[ManagedProjectHealthIssue] =
    missingFiles.map(ManagedProjectHealthIssue.MissingOutput.apply)

  def staleOutputIssues(pendingTargets: Int, hasExistingOutput: Boolean): Vector[ManagedProjectHealthIssue] =
    if pendingTargets > 0 && hasExistingOutput then Vector(ManagedProjectHealthIssue.StaleOutput(pendingTargets))
    else Vector.empty

  def extraOutputTargetIssues(
      base: MenuAssignmentIndex,
      previewPlan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan,
      existingOutputFiles: Vector[Path],
      pluginsFolder: Path,
      floraCycleIndex: Option[FloraCycleIndex],
      explainedRetiredKeys: Set[MenuExportGeneratedTargetKey]
  ): Vector[ManagedProjectHealthIssue] =
    if existingOutputFiles.isEmpty then Vector.empty
    else
      val matcher = ManagedOutputPath.matcher(existingOutputFiles, pluginsFolder)
      val managedKeys =
        MenuExportGeneratedTargetKey.forManagedOutputPlan(previewPlan, floraCycleIndex) ++
          MenuExportGeneratedTargetKey.forManagedOutputButtonPlan(buttonPlan)
      val outputKeys =
        (base.assignments ++ base.overriddenAssignments)
          .filter(assignment => matcher.matches(assignment.patchFile))
          .map(MenuExportGeneratedTargetKey.forAssignment)
          .toSet ++
          (base.orderPatches ++ base.overriddenOrderPatches)
            .filter(patch => matcher.matches(patch.patchFile))
            .map(MenuExportGeneratedTargetKey.forOrderPatch)
            .toSet
      val extraCount = outputKeys.diff(managedKeys).diff(explainedRetiredKeys).size
      Option.when(extraCount > 0)(ManagedProjectHealthIssue.ExtraOutputTargets(extraCount)).toVector
