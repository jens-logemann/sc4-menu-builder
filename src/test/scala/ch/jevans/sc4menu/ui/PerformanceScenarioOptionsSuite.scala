package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.perf.{PerformanceDetailExpectation, PerformanceDetailPredicate, PerformanceForbiddenDetailExpectation}
import ch.jevans.sc4menu.workspace.PluginManifestStartupMode
import java.nio.file.{Files, InvalidPathException, Path}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class PerformanceScenarioOptionsSuite extends munit.FunSuite:
  private def parse(args: String*): PerformanceScenarioOptions = PerformanceScenarioOptions.parse(args.toVector)

  test("default and all scenario sets retain public CLI compatibility") {
    assertEquals(parse().scenarios, Vector("tree", "selected-menu", "all-entries", "export-preview"))
    assertEquals(parse("--all").scenarios, PerformanceScenarioCli.AllScenarios)
    assertEquals(parse("--scenario= TREE, snapshot,unknown,tree, Selected-Menu ").scenarios,
      Vector("tree", "snapshot", "selected-menu"))
    assertEquals(parse("--scenario=unknown").scenarios, Vector.empty)
    assertEquals(parse("--scenario=all,unknown").scenarios, PerformanceScenarioCli.AllScenarios)
    assertEquals(parse("--all", "--scenario=snapshot").scenarios, Vector("snapshot"))
    assertEquals(parse("--unknown"), parse())
  }

  test("numeric values preserve previous valid values on invalid input") {
    val options = parse("--iterations=3", "--iterations=0", "--iterations=bad",
      "--parallelism=2", "--parallelism=-1", "--parallelism= 4")
    assertEquals(options.iterations, 3)
    assertEquals(options.parallelism, 2)
    assertEquals(parse("--iterations=3", "--iterations=4").iterations, 4)
  }

  test("parent selectors and searches retain differing normalization") {
    assertEquals(parse("--parent=first-button").parentId, Some(PerformanceScenarioOptions.FirstSubmenuParent))
    assertEquals(parse("--parent=fire", "--all-entries").parentId, None)
    assertEquals(parse("--parent= custom ").parentId, Some("custom"))
    val options = parse("--entry-search= MiXeD ", "--tree-search= MiXeD ", "--draft-move-search= MiXeD ")
    assertEquals(options.entrySearch, " MiXeD ")
    assertEquals(options.treeSearch, " mixed ")
    assertEquals(options.draftMoveSearch, " MiXeD ")
  }

  test("mode aliases and invalid fallback keep their original trim policy") {
    val options = parse("--all-entry-display=with-icons", "--all-entry-display= names ",
      "--draft-mode=live", "--draft-mode= preview ", "--use-cached-manifest",
      "--plugin-manifest-mode= force-scan ", "--plugin-manifest-mode=unknown")
    assertEquals(options.allEntryDisplay, AllEntryDisplayBenchmarkMode.Icons)
    assertEquals(options.draftMode, DraftMode.Live)
    assertEquals(options.pluginManifestMode, PluginManifestStartupMode.ForceScan)
    assertEquals(parse("--all-entry-display=descriptions").allEntryDisplay, AllEntryDisplayBenchmarkMode.Text)
    assert(parse("--progress", "--inspect-rows", "--draft-move-deep-health").printProgress)
  }

  test("blank paths clear overrides and malformed paths remain errors") {
    val options = parse("--plugins= /tmp/plugins ", "--plugins= ", "--scotty= /tmp/tree ",
      "--canonical-tree=", "--json= /tmp/first ", "--report-json= /tmp/second ")
    assertEquals(options.pluginsFolder, None)
    assertEquals(options.canonicalTreeSourceFolder, None)
    assertEquals(options.reportJson, Some(Path.of("/tmp/second")))
    intercept[InvalidPathException](parse("--plugins=bad\u0000path"))
  }

  test("wall and span budget invalid values keep distinct clear and ignore behavior") {
    val options = parse("--max-wall-ms=20", "--max-wall-ms=bad",
      "--max-span-ms=phase:child:30", "--max-span-ms=phase:child:40",
      "--max-span-ms=phase:child:-1", "--max-span-ms=:10")
    assertEquals(options.budget.maxWallClock, None)
    assertEquals(options.budget.maxSpans, Map("phase:child" -> 40.millis))
    assertEquals(parse("--max-wall-ms= 0 ").budget.maxWallClock, Some(0.millis))
  }

  test("expectations retain append order and first equals last colon splitting") {
    val options = parse("--require-detail=a=b=c", "--require-detail=bad",
      "--require-span=first", "--require-span=second",
      "--require-span-detail=phase:child:key=value=extra",
      "--require-event-detail-gt=event:key=2", "--require-event-detail-ge=event:key=bad",
      "--forbid-event-detail=event:key", "--forbid-event-detail=event:key=value")
    assertEquals(options.expectations.requiredDetails, Vector("a" -> "b=c"))
    assertEquals(options.expectations.requiredSpans, Vector("first", "second"))
    assertEquals(options.expectations.requiredSpanDetails,
      Vector(PerformanceDetailExpectation("phase:child", "key", PerformanceDetailPredicate.Equals("value=extra"))))
    assertEquals(options.expectations.requiredEventDetails,
      Vector(PerformanceDetailExpectation("event", "key", PerformanceDetailPredicate.GreaterThan(2))))
    assertEquals(options.expectations.forbiddenEventDetails, Vector(
      PerformanceForbiddenDetailExpectation("event", "key"),
      PerformanceForbiddenDetailExpectation("event", "key", Some(PerformanceDetailPredicate.Equals("value")))))
  }

  test("configuration application preserves discovered output and explicit overrides") {
    val root = Files.createTempDirectory("perf-options-")
    try
      val plugins = Files.createDirectories(root.resolve("Plugins"))
      val discovered = Files.createDirectories(AppConfig.defaultOutputFolder(plugins))
      val base = AppConfig.Default.copy(uiLanguageTag = "de", gameDataFolder = Some(root.resolve("game")))
      val options = parse(s"--plugins=$plugins", s"--locale=${root.resolve("locale.dat")}")
      val applied = options.applyTo(base)
      assertEquals(applied.pluginsFolder, plugins)
      assertEquals(applied.outputFolder, discovered)
      assertEquals(applied.gameDataFolder, base.gameDataFolder)
      assertEquals(applied.localeDatFile, Some(root.resolve("locale.dat")))
      assertEquals(applied.uiLanguageTag, "de")
      assertEquals(applied.ui, base.ui)
      assertEquals(parse(s"--plugins=$plugins", s"--output=${root.resolve("explicit")}").applyTo(base).outputFolder,
        root.resolve("explicit"))
      assertEquals(parse().applyTo(base), base)
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()
  }
