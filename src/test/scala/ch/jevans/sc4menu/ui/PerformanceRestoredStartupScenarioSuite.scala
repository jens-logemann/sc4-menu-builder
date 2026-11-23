package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.EntryRowSearchStore
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.perf.{PerformanceRecorder, SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.{Files, Path}

class PerformanceRestoredStartupScenarioSuite extends munit.FunSuite:
  test("empty cold build then warm hit retains core-before-load and skips setup work") {
    PerformanceScenarioJvm.runProbe("ch.jevans.sc4menu.ui.PerformanceRestoredStartupProbe", "0")
  }

  test("actual cold and warm candidate analysis retains full persisted facts and transient candidate scope") {
    PerformanceScenarioJvm.runProbe("ch.jevans.sc4menu.ui.PerformanceRestoredStartupProbe", "1")
  }

  test("existing full-name analysis is reused without replacement during restored setup") {
    PerformanceScenarioJvm.runProbe("ch.jevans.sc4menu.ui.PerformanceRestoredStartupProbe", "2")
  }

  test("incomplete source rejects persistence while retaining existing search bytes and useful published analysis") {
    PerformanceScenarioJvm.runProbe("ch.jevans.sc4menu.ui.PerformanceRestoredStartupProbe", "3")
  }

object PerformanceRestoredStartupProbe extends munit.Assertions:
  def main(args: Array[String]): Unit =
    val root = Path.of(args(1))
    args(0) match
      case "0" => check0(root)
      case "1" => check1(root)
      case "2" => check2(root)
      case "3" => check3(root)

  private def check0(root: Path): Unit =
    val snapshot = PerformanceScenarioTestSnapshot.snapshot(root)
    val options = PerformanceScenarioOptions.parse(Vector.empty)
    for source <- Vector("Built", "Hit") do
      val context = PerformanceScenarioContext(snapshot, PerformanceRecorder("empty restored"), options)
      PerformanceRestoredStartupScenario.run(context, load(root))
      val guard = event(context, "restored all entries startup guard")
      assertEquals(guard("rowSearchIndex"), source)
      assertEquals(guard("rowSearchFacts"), "0")
      assertEquals(guard("candidateTargets"), "0")
      assertEquals(guard("foregroundDecision"), "DeferredToStartupPrewarm")
      val labels = context.recorder.report.spans.map(_.label)
      assert(labels.indexOf("core analysis cache build") < labels.indexOf("restored all entries row-search cache load"))
      if source == "Hit" then
        assert(!labels.exists(_.contains("full-name")))
        assert(!labels.contains("restored all entries row-search projection build"))
        assert(!labels.contains("restored all entries row-search cache save"))

  private def check1(root: Path): Unit =
    val (snapshot, options) = fixture(root)
    val managed = load(root)
    for source <- Vector("Built", "Hit") do
      val context = PerformanceScenarioContext(snapshot, PerformanceRecorder("candidate restored"), options)
      PerformanceRestoredStartupScenario.run(context, managed)
      val guard = event(context, "restored all entries startup guard")
      assertEquals(guard("rowSearchIndex"), source)
      assertEquals(guard("rowSearchFacts"), "2")
      assertEquals(guard("candidateTargets"), "1")
      assertEquals(guard("foregroundDecision"), "DeferredToStartupPrewarm")
      assertEquals(event(context, "restored all entries candidate analysis result")("scopeCoverage"), "CandidateTargets(1)")
      assertEquals(store(snapshot, managed).loadFull().index.get.factsByKey.size, 2)
      val published = context.firstFullAllEntryNameAnalysis
      if source == "Built" then assert(published.exists(_.scopeCoverage.isFull))
      else assertEquals(published, None)

  private def check2(root: Path): Unit =
    val (snapshot, options) = fixture(root)
    val context = PerformanceScenarioContext(snapshot, PerformanceRecorder("reuse restored"), options)
    val managed = load(root)
    PerformanceSelectedMenuScenario.run(context, managed, None)
    val initial = context.firstFullAllEntryNameAnalysis.get
    PerformanceRestoredStartupScenario.run(context, managed)
    assert(context.firstFullAllEntryNameAnalysis.get eq initial)
    assert(context.recorder.report.spans.exists(_.label == "restored all entries full-name analysis reuse"))
    assert(!context.recorder.report.spans.exists(_.label == "restored all entries full-name analysis build"))

  private def check3(root: Path): Unit =
    val (snapshot, options) = fixture(root)
    val managed = load(root)
    PerformanceRestoredStartupScenario.run(PerformanceScenarioContext(snapshot, PerformanceRecorder("seed"), options), managed)
    val cachePath = store(snapshot, managed).cachePath
    val saved = Files.readAllBytes(cachePath)
    Files.write(snapshot.config.pluginsFolder.resolve("corrupt.dat"), Array[Byte](1, 2, 3))
    val partial = MenuBuilderSnapshot.load(snapshot.config, parallelism = 1)
    for attempt <- 1 to 2 do
      val context = PerformanceScenarioContext(partial, PerformanceRecorder(s"partial $attempt"), options)
      PerformanceRestoredStartupScenario.run(context, managed)
      assertEquals(event(context, "restored all entries startup guard")("status"), "Skipped")
      assertEquals(event(context, "restored all entries row-search incomplete source")("status"), "Skipped")
      assert(context.firstFullAllEntryNameAnalysis.exists(!_.canPersistFullEntryRows))
      assert(!context.recorder.report.spans.exists(_.label == "restored all entries row-search cache save"))
      assertEquals(Files.readAllBytes(cachePath).toVector, saved.toVector)

  private def fixture(root: Path): (MenuBuilderSnapshot, PerformanceScenarioOptions) =
    val value = SyntheticPerformanceFixture.create(SyntheticPerformanceFixtureOptions(root.resolve("fixture"), 1, 2, 2)).fold(fail(_), identity)
    val options = PerformanceScenarioOptions.parse(value.cliArguments ++ Vector("--entry-search=0x6534284A-0x61000000-0x71000000"))
    MenuBuilderSnapshot.load(options.applyTo(AppConfig.Default), parallelism = 1) -> options

  private def store(snapshot: MenuBuilderSnapshot, managed: ManagedProjectLoad): EntryRowSearchStore =
    EntryRowSearchStore(snapshot.pluginsScan.files ++ snapshot.coreGameScan.files ++ snapshot.localeScan.files,
      contextFingerprint = EntryRowSearchContextFingerprint.forProject(managed.project))

  private def event(context: PerformanceScenarioContext, label: String): Map[String, String] =
    context.recorder.report.events.find(_.label == label).get.details.toMap

  private def load(root: Path): ManagedProjectLoad =
    ManagedProjectLoad(ManagedMenuProject.empty("restored"), root.resolve("project.properties"), false, Vector.empty)
