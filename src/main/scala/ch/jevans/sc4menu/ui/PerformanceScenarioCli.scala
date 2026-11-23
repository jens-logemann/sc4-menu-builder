package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppConfigStore}
import ch.jevans.sc4menu.logging.AppLogger
import ch.jevans.sc4menu.managed.ManagedProjectLoad
import ch.jevans.sc4menu.perf.{PerformanceBudget, PerformanceExpectations, PerformanceRecorder, PerformanceReportJson}
import ch.jevans.sc4menu.util.Parallelism
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.{Files, Path}

object PerformanceScenarioCli:
  private[ui] val DefaultScenarios = PerformanceScenarioOptions.DefaultScenarios
  private[ui] val AllScenarios = PerformanceScenarioOptions.AllScenarios

  def main(args: Array[String]): Unit =
    AppLogger.configure()
    val options = PerformanceScenarioOptions.parse(args.toVector)
    val storedConfig = AppConfigStore.load()
    val config = options.applyTo(storedConfig.config)
    val missingPaths = missingRequiredPaths(config)
    if missingPaths.nonEmpty then
      System.err.println("Cannot run performance scenarios because required paths are missing:")
      missingPaths.foreach(path => System.err.println(s"- $path"))
      sys.exit(2)

    val reports =
      (1 to options.iterations).map { iteration =>
        val recorder = PerformanceRecorder(s"SC4 Menu Builder performance scenarios, iteration $iteration")
        recorder.addDetails(
          Vector(
            "plugins" -> config.pluginsFolder,
            "gameData" -> config.gameDataFolder.getOrElse(""),
            "locale" -> config.localeDatFile.getOrElse(""),
            "output" -> config.outputFolder,
            "includeDisabled" -> config.includeDisabledFiles,
            "nativeCpuThreads" -> Parallelism.nativeThreadCount,
            "parallelism" -> options.parallelism,
            "scenarios" -> options.scenarios.mkString(", "),
            "pluginManifestMode" -> options.pluginManifestMode,
            "allEntryDisplay" -> options.allEntryDisplay.label,
            "draftMoveDeepHealth" -> options.draftMoveDeepHealth
          )
        )

        val progress = PerformanceScenarioProgress("snapshot", options.printProgress)
        val snapshot =
          recorder.time("snapshot load", progress.details) {
            MenuBuilderSnapshot.load(
              config,
              progress.accept,
              pluginManifestMode = options.pluginManifestMode,
              parallelism = options.parallelism
            )
          }
        recorder.addDetails(
          Vector(
            "pluginFiles" -> snapshot.pluginsScan.files.size,
            "pluginsScanSource" -> snapshot.pluginsScan.source,
            "pluginPackages" -> snapshot.pluginPackageCount,
            "submenuFacts" -> snapshot.submenuFacts.size,
            "assignments" -> snapshot.assignmentIndex.assignments.size,
            "diagnostics" -> snapshot.diagnostics.size,
            "snapshotElapsed" -> s"${snapshot.elapsed.toMillis} ms",
            "snapshotPhaseSpans" -> snapshot.phaseTimings.size
          )
        )
        recorder.addSpans(snapshot.phaseTimings)

        val sharedContext = PerformanceScenarioContext(snapshot, recorder, options)
        val context = ScenarioRunners(sharedContext)
        if options.scenarios.exists(_ != "snapshot") then
          val managedLoad = sharedContext.managedProjectLoad()
          if options.scenarios.contains("tree") then context.runTreeScenario(managedLoad)
          if options.scenarios.contains("prewarm-sequence") then context.runPrewarmSequenceScenario(managedLoad)
          if options.scenarios.contains("restored-all-entries-startup") then context.runRestoredAllEntriesStartupScenario(managedLoad)
          if options.scenarios.contains("selected-menu") then context.runSelectedMenuScenario(managedLoad, options.parentId)
          if options.scenarios.contains("all-entries") then context.runSelectedMenuScenario(managedLoad, None)
          if options.scenarios.contains("export-preview") then context.runExportPreviewScenario(managedLoad)
          if options.scenarios.contains("draft-move") then context.runDraftMoveScenario(managedLoad)
          if options.scenarios.contains("resource-edit-preview") then context.runResourceEditPreviewScenario(managedLoad)
          if options.scenarios.contains("post-export-refresh") then context.runPostExportRefreshScenario(managedLoad)
          if options.scenarios.contains("manifest-validation") then context.runManifestValidationScenario()

        val report = recorder.report
        println(report.lines.mkString(System.lineSeparator()))
        if iteration < options.iterations then println()
        report
    }.toVector

    options.reportJson.foreach { path =>
      PerformanceReportJson.write(path, reports) match
        case Right(_) => println(s"Performance JSON report: $path")
        case Left(message) =>
          System.err.println(s"Could not write performance JSON report: $message")
          sys.exit(4)
    }

    val violations = reports.zipWithIndex.flatMap { case (report, index) =>
      PerformanceBudget.violations(report, options.budget).map(message => s"iteration ${index + 1}: $message")
    }
    if violations.nonEmpty then
      System.err.println("Performance budget failed:")
      violations.foreach(message => System.err.println(s"- $message"))
      sys.exit(3)
    val expectationViolations = reports.zipWithIndex.flatMap { case (report, index) =>
      PerformanceExpectations.violations(report, options.expectations).map(message => s"iteration ${index + 1}: $message")
    }
    if expectationViolations.nonEmpty then
      System.err.println("Performance expectations failed:")
      expectationViolations.foreach(message => System.err.println(s"- $message"))
      sys.exit(5)

  private def missingRequiredPaths(config: AppConfig): Vector[Path] =
    Vector(
      Some(config.pluginsFolder).filterNot(Files.exists(_)),
      config.gameDataFolder.filterNot(Files.exists(_)),
      config.localeDatFile.filterNot(Files.exists(_))
    ).flatten

  private final class ScenarioRunners(shared: PerformanceScenarioContext):
    import shared.*

    def runManifestValidationScenario(): Unit =
      val progress = PerformanceScenarioProgress("manifest validation", options.printProgress)
      PerformanceManifestValidationScenario.run(snapshot.config, snapshot.pluginsScan, recorder, options.parallelism,
        progress.accept, () => progress.details)

    def runTreeScenario(managedLoad: ManagedProjectLoad): Unit =
      val draft = scenarioDraft(managedLoad)
      PerformanceTreeScenario.run(snapshot, managedLoad.project, draft, recorder, options, shared)

    def runSelectedMenuScenario(managedLoad: ManagedProjectLoad, parentId: Option[String]): Unit =
      PerformanceSelectedMenuScenario.run(shared, managedLoad, parentId)

    def runPrewarmSequenceScenario(managedLoad: ManagedProjectLoad): Unit =
      PerformancePrewarmScenario.run(shared, managedLoad)

    def runRestoredAllEntriesStartupScenario(managedLoad: ManagedProjectLoad): Unit =
      PerformanceRestoredStartupScenario.run(shared, managedLoad)

    def runExportPreviewScenario(managedLoad: ManagedProjectLoad): Unit =
      val draft = previewDraft(managedLoad)
      PerformanceExportPreviewScenario.run(snapshot, managedLoad, draft, recorder, shared)

    def runResourceEditPreviewScenario(managedLoad: ManagedProjectLoad): Unit =
      val baseDraft = previewDraft(managedLoad)
      PerformanceResourceEditPreviewScenario.run(snapshot, managedLoad, baseDraft, recorder, shared)

    def runPostExportRefreshScenario(managedLoad: ManagedProjectLoad): Unit =
      PerformancePostExportRefreshScenario.run(snapshot, managedLoad.project, recorder)

    def runDraftMoveScenario(managedLoad: ManagedProjectLoad): Unit =
      PerformanceDraftMoveScenario.run(shared, managedLoad)
