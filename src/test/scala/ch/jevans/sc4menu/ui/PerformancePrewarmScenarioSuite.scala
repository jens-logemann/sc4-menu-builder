package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdits, ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.EntryDisplayResolveOptions
import ch.jevans.sc4menu.perf.{PerformanceRecorder, SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class PerformancePrewarmScenarioSuite extends munit.FunSuite:
  test("empty prewarm publishes both keys and retains outer report sequence") {
    withRoot { root =>
      val recorder = PerformanceRecorder("prewarm empty")
      val context = PerformanceScenarioContext(PerformanceScenarioTestSnapshot.snapshot(root), recorder, PerformanceScenarioOptions.parse(Vector.empty))
      val managed = load(root)
      PerformancePrewarmScenario.run(context, managed)
      verify(context, managed, 0)
      val labels = Vector("prewarm metadata plugin analysis", "prewarm all entries names target analysis",
        "prewarm all entries icon target analysis", "prewarm foreground all entries target analysis",
        "prewarm foreground all entries base rows", "prewarm foreground all entries search/filter rows")
      assertEquals(recorder.report.spans.map(_.label).filter(labels.contains), labels)
    }
  }

  for (search, expected) <- Vector("" -> 2, "0x6534284A-0x61000000-0x71000000" -> 1) do
    test(s"actual prewarm merges names and icons for search '$search' without description hydration") {
      withRoot { root =>
        val fixture = SyntheticPerformanceFixture.create(SyntheticPerformanceFixtureOptions(root.resolve("fixture"), 1, 2, 2))
          .fold(fail(_), identity)
        val options = PerformanceScenarioOptions.parse(fixture.cliArguments ++ Vector(s"--entry-search=$search", "--all-entry-display=icons"))
        val current = MenuBuilderSnapshot.load(options.applyTo(AppConfig.Default), parallelism = 1)
        val context = PerformanceScenarioContext(current, PerformanceRecorder("prewarm actual"), options)
        verifyRun(context, load(root), expected)
      }
    }

  private def verifyRun(context: PerformanceScenarioContext, managed: ManagedProjectLoad, count: Int): Unit =
    PerformancePrewarmScenario.run(context, managed)
    verify(context, managed, count)

  private def verify(context: PerformanceScenarioContext, managed: ManagedProjectLoad, count: Int): Unit =
    val draft = context.previewDraft(managed)
    def cached(options: EntryDisplayResolveOptions) =
      context.cachedTargetAnalysis(PerformanceScenarioContext.TargetAnalysisCacheKey(None, draft, options)).get
    val names = cached(EntryDisplayResolveOptions.NamesOnly)
    val icons = cached(EntryDisplayResolveOptions.IconImagesOnly)
    assert(names.entryDisplaysIncludeNames)
    assert(!names.entryDisplaysIncludeIcons)
    assert(icons.entryDisplaysIncludeNames && icons.entryDisplaysIncludeIcons)
    assert(!icons.entryDisplaysIncludeDescriptions)
    assert(!context.hasTargetAnalysis(PerformanceScenarioContext.TargetAnalysisCacheKey(None, draft, EntryDisplayResolveOptions.Full)))
    val result = context.recorder.report.events.find(_.label == "prewarm sequence result").get.details.toMap
    assertEquals(result, Map("namesComplete" -> "true", "descriptionsComplete" -> "false", "iconComplete" -> "true",
      "foregroundCache" -> "IconImagesOnly", "displayed" -> count.toString, "queryMatched" -> count.toString))
    val input = EntryTableRowsBuilder.Input(value = context.snapshot, scope = None, draft = draft,
      targetAnalysis = Some(icons), resourceEdits = ManagedDisplayResourceEdits.fromProject(managed.project),
      draftDisplayRows = Map.empty, searchText = context.options.entrySearch, filterEntriesBySelectedNode = false,
      showRelatedFloraEntries = false, showOverriddenEntries = false, showBlockedEntries = false, parentLabel = context.parentLabel)
    assert(context.entryRowsBaseCache.cached(context.baseRowCacheInput(input)).nonEmpty)
    assertEquals(context.entryRowsBaseCache.revision, 1L)
    val spans = context.recorder.report.spans
    assertEquals(spans.find(_.label == "prewarm foreground all entries target analysis").get.details.toMap, Map("cache" -> "IconImagesOnly"))
    assert(icons.phaseTimings.nonEmpty)
    assert(icons.phaseTimings.forall(span => spans.count(_ eq span) == 1), "Merged timings must be recorded once at source phases")
    assert(names.phaseTimings.forall(span => icons.phaseTimings.exists(_ eq span)))

  private def load(root: Path): ManagedProjectLoad =
    ManagedProjectLoad(ManagedMenuProject.empty("prewarm"), root.resolve("project.properties"), false, Vector.empty)

  private def withRoot(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("prewarm-performance-")
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()
