package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{EntryDisplayResolveOptions, MenuAssignmentIndex, MenuEditDraft}
import ch.jevans.sc4menu.perf.{PerformanceRecorder, PerformanceReport, SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import PerformanceScenarioTestSnapshot.snapshot

class PerformanceSelectedMenuScenarioSuite extends munit.FunSuite:
  test("empty selected scope retains full display key and report schema") {
    withRoot { root =>
      val recorder = PerformanceRecorder("selected")
      val context = PerformanceScenarioContext(snapshot(root), recorder, PerformanceScenarioOptions.parse(Vector("--all-entry-display=names")))
      val parent = Some("0xAAAA0001")
      PerformanceSelectedMenuScenario.run(context, load(root), parent)
      verifyEmptyReport(recorder.report, "selected menu 0xAAAA0001")
      val key = PerformanceScenarioContext.TargetAnalysisCacheKey(parent, MenuEditDraft(MenuAssignmentIndex.Empty), EntryDisplayResolveOptions.Full)
      assert(context.cachedTargetAnalysis(key).nonEmpty)
      assertEquals(context.entryRowsBaseCache.revision, 1L)
    }
  }

  test("empty all-entry scope uses configured names display and has no inspection when disabled") {
    withRoot { root =>
      val recorder = PerformanceRecorder("all")
      val context = PerformanceScenarioContext(snapshot(root), recorder, PerformanceScenarioOptions.parse(Vector("--all-entry-display=names")))
      PerformanceSelectedMenuScenario.run(context, load(root), None)
      verifyEmptyReport(recorder.report, "all entries")
      val key = PerformanceScenarioContext.TargetAnalysisCacheKey(None, MenuEditDraft(MenuAssignmentIndex.Empty), EntryDisplayResolveOptions.NamesOnly)
      assert(context.cachedTargetAnalysis(key).nonEmpty)
      assert(!recorder.report.events.exists(_.label.contains("inspected")))
    }
  }

  test("actual corpus search projects one row and preserves first published analysis and base rows") {
    withRoot { root =>
      val fixture = SyntheticPerformanceFixture.create(SyntheticPerformanceFixtureOptions(root.resolve("fixture"), 1, 2, 2))
        .fold(fail(_), identity)
      val options = PerformanceScenarioOptions.parse(fixture.cliArguments ++ Vector("--entry-search=0x6534284A-0x61000000-0x71000000", "--inspect-rows"))
      val current = MenuBuilderSnapshot.load(options.applyTo(AppConfig.Default), parallelism = 1)
      val recorder = PerformanceRecorder("all actual")
      val context = PerformanceScenarioContext(current, recorder, options)
      PerformanceSelectedMenuScenario.run(context, load(root), None)
      val rowResult = event(recorder.report, "all entries row result")
      assertEquals(rowResult("scopeRows"), "2")
      assertEquals(rowResult("queryMatched"), "1")
      assertEquals(rowResult("displayed"), "1")
      assertEquals(event(recorder.report, "all entries cached row result"), Map("displayed" -> "1", "queryMatched" -> "1"))
      assertEquals(context.entryRowsBaseCache.revision, 1L)
      val stored = context.cachedTargetAnalysis(PerformanceScenarioContext.TargetAnalysisCacheKey(None,
        MenuEditDraft(current.assignmentIndex), EntryDisplayResolveOptions.TextOnly)).get
      assert(stored.entryDisplaysIncludeNames)
      assert(stored.phaseTimings.nonEmpty)
      val beforeRows = recorder.report.spans.takeWhile(_.label != "all entries base entry rows")
      assert(stored.phaseTimings.forall(span => beforeRows.exists(_ eq span)), "Initial analysis must remain published after deliberate cached rebuild")
      val inspected = recorder.report.events.filter(_.label.contains("inspected row"))
      assertEquals(inspected.map(_.label), Vector("all entries inspected row 1", "all entries hidden inspected row 1"))
      val fields = Set("target", "label", "kind", "installed", "overwritten", "blocked", "blockedReason", "sourcePath", "exemplarSourcePath", "patchFile")
      assert(inspected.forall(_.details.toMap.keySet == fields))
      assert(inspected.head.details.toMap.apply("label").contains("00000"))
      assert(inspected.last.details.toMap.apply("label").contains("00001"))
    }
  }

  private def verifyEmptyReport(report: PerformanceReport, label: String): Unit =
    val main = event(report, s"$label row result")
    assertEquals(main, Map("scopeRows" -> "0", "queryMatched" -> "0", "displayed" -> "0",
      "managedSavedRows" -> "0", "staleOutputRows" -> "0", "diagnostics" -> "0"))
    assertEquals(event(report, s"$label cached analysis result"), Map("entries" -> "0", "diagnostics" -> "0"))
    assertEquals(event(report, s"$label cached row result"), Map("displayed" -> "0", "queryMatched" -> "0"))
    assert(report.spans.exists(_.label == s"$label cached target analysis rebuild"))

  private def event(report: PerformanceReport, label: String): Map[String, String] =
    report.events.find(_.label == label).get.details.toMap

  private def load(root: Path): ManagedProjectLoad =
    ManagedProjectLoad(ManagedMenuProject.empty("selected"), root.resolve("project.properties"), false, Vector.empty)

  private def withRoot(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("selected-performance-")
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()
