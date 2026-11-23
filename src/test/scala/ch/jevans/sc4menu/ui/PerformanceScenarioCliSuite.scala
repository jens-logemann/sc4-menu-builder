package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.perf.{SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}
import java.nio.file.{Files, Path}

class PerformanceScenarioCliSuite extends munit.FunSuite:
  test("actual CLI preserves fixed dispatch order and two-iteration JSON reporting") {
    withFixture { (root, args) =>
      val report = root.resolve("report.json")
      val (exit, log) = run(root, args ++ Vector("--scenario=post-export-refresh,tree,snapshot,unknown", "--iterations=2", s"--report-json=$report"))
      assertEquals(exit, 0, log)
      val json = Files.readString(report)
      assert(json.contains("\"schemaVersion\": 1"))
      val reports = json.split("\"label\": \"SC4 Menu Builder performance scenarios, iteration ").drop(1)
      assertEquals(reports.length, 2)
      reports.zipWithIndex.foreach { (value, index) =>
        assert(value.startsWith(s"${index + 1}\""))
        val tree = value.indexOf("tree model result")
        val refresh = value.indexOf("post export refresh result")
        assert(tree >= 0 && refresh > tree)
        assert(value.contains("\"label\": \"snapshot load\""))
        assert(value.contains("\"label\": \"managed project load\""))
        assert(!value.contains("all entries row result"))
      }
    }
  }

  test("snapshot-only CLI avoids managed project loading") {
    withFixture { (root, args) =>
      val report = root.resolve("snapshot.json")
      val (exit, log) = run(root, args ++ Vector("--scenario=snapshot", s"--report-json=$report"))
      assertEquals(exit, 0, log)
      val json = Files.readString(report)
      assert(json.contains("\"label\": \"snapshot load\""))
      assert(!json.contains("managed project load"))
      assert(!json.contains("tree model result"))
    }
  }

  test("missing paths exit before snapshot and report generation") {
    withFixture { (root, args) =>
      val report = root.resolve("absent.json")
      val (exit, log) = run(root, args ++ Vector(s"--plugins=${root.resolve("missing")}", s"--report-json=$report"))
      assertEquals(exit, 2, log)
      assert(log.contains("Cannot run performance scenarios because required paths are missing:"))
      assert(!Files.exists(report))
    }
  }

  test("JSON write failure takes precedence over budget and expectation violations") {
    withFixture { (root, args) =>
      val report = Files.createDirectory(root.resolve("directory"))
      val (exit, log) = run(root, args ++ Vector("--scenario=snapshot", s"--report-json=$report", "--max-span-ms=never-recorded:0", "--require-event=never-recorded"))
      assertEquals(exit, 4, log)
      assert(log.contains("Could not write performance JSON report:"))
      assert(!log.contains("Performance budget failed:"))
    }
  }

  for (flags, code, heading) <- Vector(
    (Vector("--max-span-ms=never-recorded:0", "--require-event=never-recorded"), 3, "Performance budget failed:"),
    (Vector("--require-event=never-recorded"), 5, "Performance expectations failed:")
  ) do
    test(s"CLI failure exit $code follows successful JSON write") {
      withFixture { (root, args) =>
        val report = root.resolve("failed.json")
        val (exit, log) = run(root, args ++ Vector("--scenario=snapshot", s"--report-json=$report") ++ flags)
        assertEquals(exit, code, log)
        assert(log.contains(heading))
        assert(Files.isRegularFile(report))
        assert(Files.readString(report).contains("\"schemaVersion\": 1"))
        if code == 3 then assert(!log.contains("Performance expectations failed:"))
      }
    }

  private def run(root: Path, args: Vector[String]): (Int, String) =
    PerformanceScenarioJvm.run(root, "ch.jevans.sc4menu.ui.PerformanceScenarioCli", args)

  private def withFixture(body: (Path, Vector[String]) => Unit): Unit =
    PerformanceScenarioJvm.withRoot { root =>
      val fixture = SyntheticPerformanceFixture.create(SyntheticPerformanceFixtureOptions(root.resolve("fixture"), 1, 2, 2)).fold(fail(_), identity)
      body(root, fixture.cliArguments ++ Vector("--parallelism=1"))
    }
