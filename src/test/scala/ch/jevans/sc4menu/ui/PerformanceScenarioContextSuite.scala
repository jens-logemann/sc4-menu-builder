package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{DisplaySnapshotCoverage, DisplaySnapshotRequest, PluginVanillaGraphCache}
import ch.jevans.sc4menu.menu.{EntryDisplayResolveOptions, MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.workspace.{PluginMenuMetadataSource, PluginVanillaAnalysis}
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import PerformanceScenarioTestSnapshot.snapshot

class PerformanceScenarioContextSuite extends munit.FunSuite:
  test("construction and optional cache peek do not load metadata or analyses") {
    withFixture { root =>
      val current = snapshot(root).copy(menuMetadataSource = PluginMenuMetadataSource.lazyFromStartupGraph(Vector.empty, true, 0, Vector.empty))
      val recorder = PerformanceRecorder("context")
      val context = PerformanceScenarioContext(current, recorder, PerformanceScenarioOptions.parse(Vector.empty))
      assertEquals(context.currentPluginAnalysis(), None)
      assertEquals(recorder.report.spans, Vector.empty)
      assert(!current.menuMetadataSource.isLoaded)
      assert(!Files.exists(current.config.outputFolder))
    }
  }

  test("core and plugin reuse retain span counts and upgrade display coverage only when needed") {
    withFixture { root =>
      val current = snapshot(root)
      val setupCore = TargetAnalysisBuilder.buildCoreAnalysis(current)
      val setupPlugin = TargetAnalysisBuilder.buildPluginAnalysis(current, setupCore)
      val graph = PluginVanillaAnalysis.toGraph(setupPlugin, current.loadedMenuMetadata.get.pluginTgiIndex)
        .copy(displaySnapshotCoverage = DisplaySnapshotCoverage.None)
      assertEquals(PluginVanillaGraphCache().save(current.pluginsScan.files, current.config.includeDisabledFiles,
        current.coreGameScan.files, current.localeScan.files, graph), Right(true))
      val recorder = PerformanceRecorder("context")
      val context = PerformanceScenarioContext(current, recorder, PerformanceScenarioOptions.parse(Vector.empty))
      val core = context.coreAnalysis()
      assert(context.coreAnalysis() eq core)
      assertEquals(recorder.report.spans.count(_.label == "core analysis cache build"), 1)
      val plugin = context.pluginAnalysis()
      assert(context.pluginAnalysis() eq plugin)
      assert(context.currentPluginAnalysis().exists(_ eq plugin))
      val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
      val requested = DisplaySnapshotRequest.Targeted(Set(target))
      val upgraded = context.pluginAnalysis(_ => (), requested)
      assert(upgraded.displaySnapshotCoverage.satisfies(requested))
      assert(context.pluginAnalysis(requested) eq upgraded)
      assert(context.pluginAnalysis() eq upgraded)
      assertEquals(recorder.report.spans.count(_.label == "plugin vanilla analysis from snapshot metadata"), 2)
      assertEquals(recorder.report.spans.count(_.label == "core analysis cache build"), 1)
    }
  }

  test("typed target cache retains replacement and existing full-name reuse across draft keys") {
    withFixture { root =>
      val context = PerformanceScenarioContext(snapshot(root), PerformanceRecorder("context"), PerformanceScenarioOptions.parse(Vector.empty))
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty)
      val result = TargetAnalysisBuilder.buildTargetAnalysis(context.snapshot, None, draft, context.coreAnalysis(),
        (progress, request) => context.pluginAnalysis(progress, request))
      val unrelatedDraft = draft.add("0xAAAA0001", MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8)))
      val key = PerformanceScenarioContext.TargetAnalysisCacheKey(None, unrelatedDraft, EntryDisplayResolveOptions.NamesOnly)
      assertEquals(context.cachedTargetAnalysis(key), None)
      context.storeTargetAnalysis(key, result.copy(entryDisplaysIncludeNames = false))
      assert(context.hasTargetAnalysis(key))
      assertEquals(context.firstFullAllEntryNameAnalysis, None)
      context.storeTargetAnalysis(key, result)
      assert(context.cachedTargetAnalysis(key).exists(_ eq result))
      assert(context.firstFullAllEntryNameAnalysis.exists(_ eq result))
      assertEquals(context.cachedTargetAnalysis(key.copy(draft = draft)), None)
    }
  }

  private def withFixture(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("performance-context-")
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()
