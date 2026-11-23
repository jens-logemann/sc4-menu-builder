package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedOutputPlanProjection, ManagedProjectHealth}
import ch.jevans.sc4menu.menu.{EntryDisplayKey, MenuEntryRef}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceTiming}

import java.util.logging.{Level, Logger}
import scala.concurrent.duration.Duration
import scala.util.control.NonFatal

/** Computes preview/Health from captured intent. Scheduling and publication belong to the UI coordinator. */
final class ExportPreviewPlanner(sources: ExportPreviewPlanningSources, logger: Logger):
  def build(input: ExportPreviewRefreshInput): ExportPreviewRefreshResult =
    val started = System.nanoTime()
    logger.info(
      s"Starting Export preview refresh; scope=${input.scope}; " +
        s"outputHealth=${input.scope.evaluatesOutputHealth}; pluginHealth=${input.scope.requiresPluginHealth}; " +
        s"managedProject=${input.managedLoad.nonEmpty}; managedChanges=${input.managedChangeCount}; " +
        s"resourceEdits=${input.resourceEdits.size}; generatedButtons=${input.generatedButtons.size}; " +
        s"generatedAliases=${input.generatedAliases.size}"
    )
    try
      val result = buildBody(input)
      val elapsed = Duration.fromNanos(System.nanoTime() - started)
      logExportPreviewRefreshComplete(input, result, elapsed)
      result
    catch
      case NonFatal(error) =>
        val elapsed = Duration.fromNanos(System.nanoTime() - started)
        logger.log(
          Level.WARNING,
          s"Export preview refresh failed; scope=${input.scope}; elapsed=${PerformanceTiming.format(elapsed)}",
          error
        )
        throw error

  private def buildBody(input: ExportPreviewRefreshInput): ExportPreviewRefreshResult =
    val phaseTimings = scala.collection.mutable.ArrayBuffer.empty[PerformanceSpan]
    def timePhase[A](label: String)(body: => A)(
        details: A => Vector[(String, String)] = (_: A) => Vector.empty[(String, String)]
    ): A =
      val started = System.nanoTime()
      val result = body
      phaseTimings += PerformanceSpan(label, Duration.fromNanos(System.nanoTime() - started), details(result))
      result

    val plan =
      timePhase("export preview: entry export plan") {
        sources.entryPlan(input, span => phaseTimings += span)
      }(plan =>
        Vector(
          "targets" -> plan.targets.size.toString,
          "changed" -> plan.changedTargets.size.toString,
          "issues" -> plan.issues.size.toString
        )
      )
    val buttonPlan =
      timePhase("export preview: button export plan") {
        sources.buttonPlan(input)
      }(plan =>
        Vector(
          "targets" -> plan.targets.size.toString,
          "changed" -> plan.changedTargets.size.toString
        )
      )
    val managedOutputProjection =
      input.managedLoad.filter(_.project.draftOverlay.nonEmpty).map { load =>
        timePhase("export preview: reversible managed output projection") {
          ManagedOutputPlanProjection.build(
            project = load.project,
            submenuFacts = input.value.submenuFacts,
            outputFolder = input.outputFolder,
            pluginsFolder = input.pluginsFolder,
            implicitEntries = sources.implicitEntries(input.value),
            extraParents = input.value.canonicalTree.map(_.parentRefs).getOrElse(Vector.empty),
            extraButtons = GeneratedMenuButtonUiSupport.locatedButtons(input.generatedButtons, input.generatedButtonRelativePath),
            displayEntryPlan = Some(plan),
            displayButtonPlan = Some(buttonPlan),
            floraCycleIndex = input.floraCycleIndex.orElse(sources.implicitFloraCycleIndex(input.value))
          )
        }(projection =>
          Vector(
            "entryTargets" -> projection.entryPlan.targets.size.toString,
            "buttonTargets" -> projection.buttonPlan.targets.size.toString
          )
        )
      }
    val intentResolver =
      timePhase("export preview: intent resolver") {
        ExportPreviewIntentResolver.fromDraft(input.previewDraft)
      }(_ => Vector("operations" -> input.previewDraft.operations.size.toString))
    val unmanagedBase =
      timePhase("export preview: unmanaged baseline") {
        sources.unmanagedBase(input)
      }(base =>
        Vector(
          "available" -> base.nonEmpty.toString,
          "assignments" -> base.map(_.assignments.size).getOrElse(0).toString
        )
      )
    val pluginForHealth =
      if input.scope.requiresPluginHealth && input.managedLoad.nonEmpty then
        timePhase("export preview: plugin health analysis") {
          Some(sources.pluginAnalysis(input.value))
        }(plugin => Vector("loaded" -> plugin.nonEmpty.toString))
      else None
    val aliasSourceTgis =
      input.generatedAliases.iterator.map(_.alias.spec.sourceEntry.targetTgi).toSet
    val aliasHealthContext =
      if input.scope.evaluatesOutputHealth then
        timePhase("export preview: alias source lookup") {
          sources.aliasHealthContext(input.value, aliasSourceTgis)
        }(context =>
          Vector(
            "source" -> context.lookup.source.label,
            "targetTgis" -> context.lookup.sourceTgiCount.toString,
            "available" -> context.lookup.index.nonEmpty.toString,
            "floraCycles" -> context.floraCycleIndex.nonEmpty.toString
          )
        )
      else GeneratedAliasHealthContext(GeneratedAliasHealthLookup.notRequired, None)
    val outputHealthDeferred = input.scope.evaluatesOutputHealth && aliasHealthContext.lookup.deferred
    val health =
      timePhase("export preview: health") {
        if outputHealthDeferred then
          ManagedProjectHealth.evaluatePreviewOnly(
            input.managedLoad,
            plan,
            input.outputFolder,
            buttonPlan
          )
        else if input.scope.evaluatesOutputHealth then
          ManagedProjectHealth.evaluate(
            load = input.managedLoad,
            base = input.value.assignmentIndex,
            previewPlan = plan,
            outputFolder = input.outputFolder,
            pluginsFolder = input.pluginsFolder,
            floraCycleIndex =
              input.floraCycleIndex
                .orElse(pluginForHealth.map(_.floraCycleIndex))
                .orElse(aliasHealthContext.floraCycleIndex),
            resourceIndex = pluginForHealth.map(_.tgiIndex),
            buttonPlan = buttonPlan,
            aliasSourceIndex = aliasHealthContext.lookup.index,
            managedOutputPlan = managedOutputProjection.map(_.entryPlan),
            managedOutputButtonPlan = managedOutputProjection.map(_.buttonPlan),
            explainedRetiredKeys = managedOutputProjection.map(_.explainedRetiredKeys).getOrElse(Set.empty)
          )
        else
          ManagedProjectHealth.evaluatePreviewOnly(
            input.managedLoad,
            plan,
            input.outputFolder,
            buttonPlan
          )
      }(health =>
        Vector(
          "state" -> health.state.toString,
          "issues" -> health.issueCount.toString,
          "resourceOutputEvaluated" -> health.resourceOutputEvaluated.toString
        )
      )
    val parentLabel =
      timePhase("export preview: parent label resolver") {
        sources.parentLabels(input)
      }(_ => Vector("resourceEdits" -> input.resourceEdits.size.toString, "generatedButtons" -> input.generatedButtons.size.toString))
    val preview =
      timePhase("export preview: model") {
        ExportPreviewModel.fromPlan(
          plan,
          entryLabel = entry => exportEntryLabel(input, entry),
          parentLabel = parentLabel,
          intentLabels = target => intentResolver.labelsFor(target),
          unmanagedBase = unmanagedBase,
          resourceEdits = input.resourceEdits,
          generatedButtons = input.generatedButtons,
          managedHealth = health,
          buttonPlan = buttonPlan,
          buttonLabel = target => sources.buttonLabel(input, target)
        )
      }(preview =>
        Vector(
          "entryRows" -> preview.rows.size.toString,
          "buttonRows" -> preview.buttonRows.size.toString,
          "generatedButtonRows" -> preview.generatedButtonRows.size.toString,
          "resourceRows" -> preview.resourceRows.size.toString
        )
      )
    ExportPreviewRefreshResult(
      plan = plan,
      buttonPlan = buttonPlan,
      managedOutputProjection = managedOutputProjection,
      preview = preview,
      intentResolver = intentResolver,
      unmanagedBase = unmanagedBase,
      resourceEdits = input.resourceEdits,
      generatedButtons = input.generatedButtons,
      managedChangeCount = input.managedChangeCount,
      health = health,
      outputHealthDeferred = outputHealthDeferred,
      phaseTimings = phaseTimings.toVector
    )

  private def logExportPreviewRefreshComplete(
      input: ExportPreviewRefreshInput,
      result: ExportPreviewRefreshResult,
      elapsed: Duration
  ): Unit =
    val health = result.health
    val healthTimingsForLog =
      health.timings.filterNot(_.label == "managed health: state")
    val healthTimingSuffix =
      if healthTimingsForLog.isEmpty then ""
      else s"; topHealthPhases=${PerformanceTiming.formatTopSpans(healthTimingsForLog, limit = 6)}"
    val refreshTimingSuffix =
      if result.phaseTimings.isEmpty then ""
      else s"; topRefreshPhases=${PerformanceTiming.formatTopSpans(result.phaseTimings, limit = 8)}"
    logger.info(
      s"Completed Export preview refresh; scope=${input.scope}; elapsed=${PerformanceTiming.format(elapsed)}; " +
        s"outputHealth=${input.scope.evaluatesOutputHealth}; pluginHealth=${input.scope.requiresPluginHealth}; " +
        s"outputHealthDeferred=${result.outputHealthDeferred}; " +
        s"planTargets=${result.plan.targets.size}; changedTargets=${result.plan.changedTargets.size}; " +
        s"buttonTargets=${result.buttonPlan.targets.size}; changedButtons=${result.buttonPlan.changedTargets.size}; " +
        s"previewRows=${result.preview.rows.size}; buttonRows=${result.preview.buttonRows.size}; " +
        s"generatedButtonRows=${result.preview.generatedButtonRows.size}; resourceRows=${result.preview.resourceRows.size}; " +
        s"healthState=${health.state}; healthIssues=${health.issueCount}; pendingTargets=${health.pendingTargetCount}; " +
        s"expectedOutputFiles=${health.expectedOutputFiles.size}; resourceOutputEvaluated=${health.resourceOutputEvaluated}; " +
        s"canRebuildOutput=${health.canRebuildOutput}$refreshTimingSuffix$healthTimingSuffix"
    )

  private def exportEntryLabel(input: ExportPreviewRefreshInput, entry: MenuEntryRef): String =
    input.draftEntryLabels
      .get(entry)
      .orElse(input.generatedAliasLabels.get(entry))
      .orElse(input.resolvedExportLabels.get(entry))
      .orElse(input.targetAnalysisLabels.get(EntryDisplayKey(entry.itemKind, entry.targetTgi)))
      .getOrElse(entry.targetTgi.display)
