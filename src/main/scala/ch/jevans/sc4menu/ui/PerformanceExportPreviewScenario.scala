package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.PluginVanillaGraphCache
import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdits, ManagedGeneratedEntryAliases, ManagedGeneratedMenuButtons, ManagedProjectHealth, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuButtonExportPlan, MenuEditDraft, MenuExportPlan}
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginVanillaAnalysis}
import java.nio.file.Files

private[ui] object PerformanceExportPreviewScenario:
  trait Shared:
    def generatedLocatedButtons(load: ManagedProjectLoad): Vector[LocatedSubmenuButton]
    def coreAnalysis(): CoreAnalysisCache
    def currentPluginAnalysis(): Option[PluginVanillaAnalysis]
    def pluginAnalysis(): PluginVanillaAnalysis

  def run(snapshot: MenuBuilderSnapshot, managedLoad: ManagedProjectLoad, draft: MenuEditDraft,
      recorder: PerformanceRecorder, shared: Shared): Unit =
    val generatedLocated = shared.generatedLocatedButtons(managedLoad)
    val plan =
      recorder.time("entry export plan") {
        MenuExportPlan.fromDraft(draft, snapshot.menuExportBaseState)
      }
    val buttonPlan =
      recorder.time("button export plan") {
        MenuButtonExportPlan.fromDraft(snapshot.topology, draft, generatedLocated)
      }
    val generatedAliases = ManagedGeneratedEntryAliases.fromProject(managedLoad.project)
    val sourceTgis = generatedAliases.map(_.alias.spec.sourceEntry.targetTgi).toSet
    var automaticGraphAnalysis: Option[PluginVanillaAnalysis] = None
    val automaticAliasLookup =
      recorder.time("automatic output Health alias source lookup") {
        GeneratedAliasHealthLookup.select(
          sourceTgis = sourceTgis,
          loadedMetadata = snapshot.loadedCombinedTgiLookup,
          currentPluginAnalysis = shared.currentPluginAnalysis().map(_.tgiIndex),
          implicitExportBaseline = None,
          loadPluginGraph = () =>
            val analysis =
              ImplicitExportBaselineSupport
                .loadPluginAnalysisFromGraphCache(snapshot, shared.coreAnalysis(), PluginVanillaGraphCache())
            automaticGraphAnalysis = analysis
            analysis.map(_.tgiIndex)
        )
      }
    val automaticHealth =
      recorder.time("automatic managed output health") {
        if automaticAliasLookup.deferred then
          ManagedProjectHealth.evaluatePreviewOnly(
            Some(managedLoad),
            plan,
            snapshot.config.outputFolder,
            buttonPlan
          )
        else
          ManagedProjectHealth.evaluate(
            Some(managedLoad),
            snapshot.assignmentIndex,
            plan,
            snapshot.config.outputFolder,
            snapshot.config.pluginsFolder,
            floraCycleIndex =
              snapshot.loadedMenuMetadata
                .map(_.floraCycleIndex)
                .orElse(shared.currentPluginAnalysis().map(_.floraCycleIndex))
                .orElse(automaticGraphAnalysis.map(_.floraCycleIndex)),
            buttonPlan = buttonPlan,
            aliasSourceIndex = automaticAliasLookup.index
          )
      }
    val pluginForHealth = shared.pluginAnalysis()
    val aliasSourceIndex =
      if generatedAliases.isEmpty then None
      else snapshot.loadedCombinedTgiLookup.orElse(Some(pluginForHealth.tgiIndex))
    val aliasSourceOccurrenceCounts =
      aliasSourceIndex.toVector.flatMap { index =>
        index.prefetch(sourceTgis)
        generatedAliases.map(alias => index.occurrences(alias.alias.spec.sourceEntry.targetTgi).size)
      }
    val resolvedAliases =
      aliasSourceIndex
        .map(index => generatedAliases.map(expected => expected.copy(alias = expected.alias.resolvingUnavailableSourceWith(index))))
        .getOrElse(generatedAliases)
    val health =
      recorder.time("managed output health") {
        ManagedProjectHealth.evaluate(
          Some(managedLoad),
          snapshot.assignmentIndex,
          plan,
          snapshot.config.outputFolder,
          snapshot.config.pluginsFolder,
          floraCycleIndex = Some(pluginForHealth.floraCycleIndex),
          resourceIndex = Some(pluginForHealth.tgiIndex),
          buttonPlan = buttonPlan,
          aliasSourceIndex = aliasSourceIndex
        )
      }
    val preview =
      recorder.time("export preview model") {
        ExportPreviewModel.fromPlan(
          plan = plan,
          entryLabel = _.targetTgi.display,
          parentLabel = identity,
          resourceEdits = ManagedDisplayResourceEdits.fromProject(managedLoad.project),
          generatedButtons = ManagedGeneratedMenuButtons.fromProject(managedLoad.project),
          managedHealth = health,
          buttonPlan = buttonPlan
        )
      }
    recorder.addSpans(health.timings)
    recorder.addSpans(automaticHealth.timings)
    recorder.event(
      "export preview result",
      "entryTargets" -> plan.targets.size,
      "entryChanged" -> plan.changedTargets.size,
      "buttonTargets" -> buttonPlan.targets.size,
      "buttonChanged" -> buttonPlan.changedTargets.size,
      "health" -> health.summaryLabel,
      "healthIssues" -> health.issueCount,
      "automaticAliasLookup" -> automaticAliasLookup.source.label,
      "automaticHealthDeferred" -> automaticAliasLookup.deferred,
      "automaticHealthIssues" -> automaticHealth.issueCount,
      "automaticStaleAliases" -> automaticHealth.generatedAliasFindings.staleAliases,
      "automaticAliasDiagnostics" -> automaticHealth.generatedAliasFindings.diagnostics.size,
      "aliasSources" -> generatedAliases.size,
      "aliasDuplicateSourceTgis" -> aliasSourceOccurrenceCounts.count(_ > 1),
      "aliasMaxSourceOccurrences" -> aliasSourceOccurrenceCounts.maxOption.getOrElse(0),
      "aliasUnresolvedSources" -> resolvedAliases.count(alias => !Files.isRegularFile(alias.alias.spec.sourceFile)),
      "staleAliases" -> health.generatedAliasFindings.staleAliases,
      "aliasDiagnostics" -> health.generatedAliasFindings.diagnostics.size,
      "previewAdds" -> preview.stats.addedAssignments,
      "previewIssues" -> preview.stats.issues,
      "previewResourceEdits" -> preview.stats.resourceEdits
    )
