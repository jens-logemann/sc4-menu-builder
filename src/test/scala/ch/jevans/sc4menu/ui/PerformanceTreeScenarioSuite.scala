package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{DisplaySnapshotRequest, TreeEntrySummaryCache}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.ManagedMenuProject
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuTreeEntrySummary}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, ScanDiagnostic}
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginVanillaAnalysis}
import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*
import PerformanceScenarioTestSnapshot.snapshot

class PerformanceTreeScenarioSuite extends munit.FunSuite:
  test("summary cache Hit skips analyses and preserves timed model and final inspection") {
    withFixture { (current, cache) =>
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      assertEquals(cache.save(current, draft, MenuTreeEntrySummary.Empty, sourceComplete = true), Right(true))
      val recorder = PerformanceRecorder("tree")
      val calls = ArrayBuffer.empty[String]
      val shared = new PerformanceTreeScenario.Shared:
        def coreAnalysis(): CoreAnalysisCache = fail("core analysis on summary hit")
        def pluginAnalysis(request: DisplaySnapshotRequest): PluginVanillaAnalysis = fail("plugin analysis on summary hit")
        def generatedOutputRelativePath(): Path =
          calls += "output"
          val expected =
            if calls.count(_ == "output") == 1 then Vector("tree entry summary cache load")
            else Vector("tree entry summary cache load", "button draft index for tree")
          assertEquals(recorder.report.spans.map(_.label), expected)
          Path.of("generated.dat")
        def buttonLabels(): Map[TgiKey, String] =
          calls += "labels"
          assertEquals(recorder.report.spans.last.label, "generated button tree overlay")
          Map.empty
        def resolveParentId(parentId: String): Option[String] =
          calls += "parent"
          assertEquals(recorder.report.events.last.label, "tree model result")
          Some(parentId)
      PerformanceTreeScenario.run(current, ManagedMenuProject.empty("tree"), draft, recorder,
        PerformanceScenarioOptions.parse(Vector.empty), shared, cache)
      assertEquals(calls.toVector, Vector("output", "output", "labels", "parent"))
      assertEquals(recorder.report.spans.map(_.label), Vector("tree entry summary cache load",
        "button draft index for tree", "generated button tree overlay", "tree model build"))
      assertEquals(recorder.report.events.map(_.label), Vector("tree entry summary cache", "tree model result", "tree parent inspection"))
      assertEquals(recorder.report.events.head.details.toMap, Map("status" -> "Hit", "parents" -> "0"))
      assertEquals(recorder.report.events.last.details.toMap.keySet, Set("parent", "visible", "summaryTotal",
        "summaryInstalled", "canonical", "managed", "defaultVisibleManaged", "children", "pinned"))
    }
  }

  test("summary miss requests core then targeted plugin before summary timing and persists result") {
    withFixture { (current, cache) =>
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      val core = TargetAnalysisBuilder.buildCoreAnalysis(current)
      val recorder = PerformanceRecorder("tree")
      val calls = ArrayBuffer.empty[String]
      val shared = new PerformanceTreeScenario.Shared:
        def coreAnalysis(): CoreAnalysisCache =
          calls += "core"
          assertEquals(recorder.report.spans.map(_.label), Vector("tree entry summary cache load"))
          core
        def pluginAnalysis(request: DisplaySnapshotRequest): PluginVanillaAnalysis =
          calls += "plugin"
          assertEquals(request, TargetAnalysisBuilder.treeSummaryDisplaySnapshotRequest(draft))
          assertEquals(recorder.report.spans.map(_.label), Vector("tree entry summary cache load"))
          TargetAnalysisBuilder.buildPluginAnalysis(current, core, request)
        def generatedOutputRelativePath(): Path =
          calls += "output"
          assert(recorder.report.spans.exists(_.label == "tree entry summary"))
          Path.of("generated.dat")
        def buttonLabels(): Map[TgiKey, String] = { calls += "labels"; Map.empty }
        def resolveParentId(parentId: String): Option[String] = { calls += "parent"; Some(parentId) }
      PerformanceTreeScenario.run(current, ManagedMenuProject.empty("tree"), draft, recorder,
        PerformanceScenarioOptions.parse(Vector.empty), shared, cache)
      assertEquals(calls.toVector, Vector("core", "plugin", "output", "output", "labels", "parent"))
      val persistence = recorder.report.events.find(_.label == "tree entry summary cache persistence").get.details.toMap
      assertEquals(persistence, Map("saveSkipped" -> "false", "sourceComplete" -> "true"))
      assert(cache.load(current, draft).isHit)
    }
  }

  test("incomplete source reports withheld summary persistence and retries next run") {
    withFixture { (current, cache) =>
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      val core = TargetAnalysisBuilder.buildCoreAnalysis(current)
      val plugin = TargetAnalysisBuilder.buildPluginAnalysis(current, core).copy(diagnostics = Vector(
        ScanDiagnostic(None, DiagnosticSeverity.Warning, "fixture incomplete read", DiagnosticCode.DbpfReadFailed)))
      var analyses = 0
      val shared = new PerformanceTreeScenario.Shared:
        def coreAnalysis(): CoreAnalysisCache = { analyses += 1; core }
        def pluginAnalysis(request: DisplaySnapshotRequest): PluginVanillaAnalysis = plugin
        def generatedOutputRelativePath(): Path = Path.of("generated.dat")
        def buttonLabels(): Map[TgiKey, String] = Map.empty
        def resolveParentId(parentId: String): Option[String] = Some(parentId)
      for _ <- 1 to 2 do
        val recorder = PerformanceRecorder("tree incomplete")
        PerformanceTreeScenario.run(current, ManagedMenuProject.empty("tree"), draft, recorder,
          PerformanceScenarioOptions.parse(Vector.empty), shared, cache)
        assertEquals(recorder.report.events.find(_.label == "tree entry summary cache persistence").get.details.toMap,
          Map("saveSkipped" -> "true", "sourceComplete" -> "false"))
        assert(!cache.load(current, draft).isHit)
      assertEquals(analyses, 2)
    }
  }

  test("shared progress reporting retains event counts last message and filter labels") {
    val progress = PerformanceScenarioProgress("tree", false)
    assertEquals(progress.details, Vector("progressEvents" -> 0))
    progress.accept("first")
    progress.accept("last")
    assertEquals(progress.details, Vector("progressEvents" -> 2, "lastProgress" -> "last"))
    val filters = AppConfig.Default.treeFilters.copy(hideNodesWithoutEntries = true,
      hideNodesWithoutInstalledEntries = true, showCanonicalOnly = true, showMenusWithInstalledEntries = true)
    assertEquals(PerformanceScenarioReporting.filterLabel(filters), "hide empty, hide no-installed, canonical, with installed-entry menus")
  }

  private def withFixture(body: (MenuBuilderSnapshot, TreeEntrySummaryCacheSupport) => Unit): Unit =
    val root = Files.createTempDirectory("tree-scenario-")
    try body(snapshot(root), TreeEntrySummaryCacheSupport(TreeEntrySummaryCache(root.resolve("summary.bin"))))
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()
