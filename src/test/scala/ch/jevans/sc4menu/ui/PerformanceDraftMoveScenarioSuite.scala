package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.EntryDisplayResolveOptions
import ch.jevans.sc4menu.perf.{PerformanceRecorder, SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class PerformanceDraftMoveScenarioSuite extends munit.FunSuite:
  test("empty source skips after publishing analysis without move or export work") {
    withRoot { root =>
      val context = PerformanceScenarioContext(PerformanceScenarioTestSnapshot.snapshot(root), PerformanceRecorder("empty move"), PerformanceScenarioOptions.parse(Vector.empty))
      val managed = load(root)
      PerformanceDraftMoveScenario.run(context, managed)
      assertEquals(event(context, "draft move skipped"), Map("search" -> "Sears Grand", "targetParent" -> context.options.draftMoveTargetParentId, "displayedRows" -> "0"))
      assert(context.cachedTargetAnalysis(key(context, managed)).nonEmpty)
      assert(!context.recorder.report.spans.exists(_.label == "draft move apply"))
      assert(!context.recorder.report.events.exists(_.label == "draft move export result"))
    }
  }

  for deep <- Vector(false, true) do
    test(s"actual move retains source cache, summary delta and local preview with deepHealth=$deep") {
      withRoot { root =>
        val fixture = SyntheticPerformanceFixture.create(SyntheticPerformanceFixtureOptions(root.resolve("fixture"), 1, 2, 2)).fold(fail(_), identity)
        val flags = Vector("--draft-move-search=0x6534284A-0x61000000-0x71000000", "--draft-move-target=Synthetic Menu 01") ++
          Option.when(deep)("--draft-move-deep-health")
        val options = PerformanceScenarioOptions.parse(fixture.cliArguments ++ flags)
        val snapshot = MenuBuilderSnapshot.load(options.applyTo(AppConfig.Default), parallelism = 1)
        val context = PerformanceScenarioContext(snapshot, PerformanceRecorder("actual move"), options)
        val managed = load(root)
        PerformanceSelectedMenuScenario.run(context, managed, None)
        val original = context.cachedTargetAnalysis(key(context, managed)).get
        val phaseCounts = original.phaseTimings.map(span => context.recorder.report.spans.count(_ eq span))
        PerformanceDraftMoveScenario.run(context, managed)
        assert(context.cachedTargetAnalysis(key(context, managed)).get eq original)
        assertEquals(original.phaseTimings.map(span => context.recorder.report.spans.count(_ eq span)), phaseCounts)
        assertEquals(context.recorder.report.spans.find(_.label == "draft move source target analysis").get.details.toMap, Map("cache" -> "Hit"))
        val candidate = event(context, "draft move candidate")
        assert(candidate("entry").contains("00000"))
        assertEquals(candidate("targetParent"), "Synthetic Menu 01")
        assertEquals(candidate("impactParents"), "2")
        assert(candidate("invalidation").startsWith("Partial"))
        assert(event(context, "draft move tree result")("deltaParents").toInt > 0)
        val exported = event(context, "draft move export result")
        assertEquals(exported("deepHealth"), deep.toString)
        assert(exported("entryChanged").toInt > 0)
        assert(exported("previewChangeCount").toInt > 0)
        assert(exported("previewRows").toInt > 0)
        val healthLabel = if deep then "draft move managed output health" else "draft move preview health"
        assert(context.recorder.report.spans.exists(_.label == healthLabel))
        assert(context.recorder.report.spans.exists(_.label == "draft move managed preview draft cache hit"))
        assertEquals(managed.project.changes.size, 0)
        assert(!Files.exists(managed.path))
        val files = Files.walk(snapshot.config.outputFolder)
        try assert(!files.iterator().asScala.exists(path => Files.isRegularFile(path)))
        finally files.close()
      }
    }

  private def key(context: PerformanceScenarioContext, managed: ManagedProjectLoad) =
    PerformanceScenarioContext.TargetAnalysisCacheKey(None, context.previewDraft(managed), EntryDisplayResolveOptions.TextOnly)

  private def event(context: PerformanceScenarioContext, label: String): Map[String, String] =
    context.recorder.report.events.find(_.label == label).get.details.toMap

  private def load(root: Path): ManagedProjectLoad =
    ManagedProjectLoad(ManagedMenuProject.empty("move"), root.resolve("project.properties"), false, Vector.empty)

  private def withRoot(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("move-performance-")
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()
