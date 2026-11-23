package ch.jevans.sc4menu.perf

import ch.jevans.sc4menu.perf.{
  PerformanceBudget,
  PerformanceDetailExpectation,
  PerformanceDetailPredicate,
  PerformanceEvent,
  PerformanceExpectations,
  PerformanceForbiddenDetailExpectation,
  PerformanceReport,
  PerformanceReportJson,
  PerformanceSpan
}

import scala.concurrent.duration.Duration

class PerformanceRegressionSuite extends munit.FunSuite:
  test("reports wall-clock and span budget violations") {
    val report =
      PerformanceReport(
        label = "synthetic",
        spans = Vector(PerformanceSpan("snapshot load", Duration(2500, "millis"))),
        events = Vector.empty,
        wallClock = Duration(3000, "millis")
      )
    val violations =
      PerformanceBudget.violations(
        report,
        PerformanceBudget(
          maxWallClock = Some(Duration(1000, "millis")),
          maxSpans = Map("snapshot load" -> Duration(2000, "millis"))
        )
      )

    assertEquals(violations.size, 2)
    assert(violations.exists(_.contains("wall clock")))
    assert(violations.exists(_.contains("snapshot load")))
  }

  test("flags missing span budgets explicitly") {
    val report =
      PerformanceReport(
        label = "synthetic",
        spans = Vector.empty,
        events = Vector.empty,
        wallClock = Duration(10, "millis")
      )

    val violations =
      PerformanceBudget.violations(report, PerformanceBudget(maxSpans = Map("entry rows" -> Duration(10, "millis"))))

    assertEquals(violations, Vector("span 'entry rows' was not recorded"))
  }

  test("span budgets can use label wildcards") {
    val report =
      PerformanceReport(
        label = "synthetic",
        spans = Vector(PerformanceSpan("selected menu 0x12345678 target analysis", Duration(15, "millis"))),
        events = Vector.empty,
        wallClock = Duration(15, "millis")
      )

    val violations =
      PerformanceBudget.violations(
        report,
        PerformanceBudget(maxSpans = Map("selected*target*analysis" -> Duration(10, "millis")))
      )

    assertEquals(violations.size, 1)
    assert(violations.head.contains("selected*target*analysis"))
  }


  test("writes stable JSON-friendly report shape") {
    val report =
      PerformanceReport(
        label = "quote \" test",
        spans = Vector(PerformanceSpan("span", Duration(12, "millis"), Vector("detail" -> "value"))),
        events = Vector(PerformanceEvent("event", Duration(3, "millis"))),
        wallClock = Duration(42, "millis"),
        details = Vector("scenario" -> "synthetic")
      )

    val json = PerformanceReportJson.json(Vector(report))

    assert(json.contains("\"schemaVersion\": 1"))
    assert(json.contains("\"wallClockMs\": 42"))
    assert(json.contains("\"label\": \"quote \\\" test\""))
    assert(json.contains("\"spans\""))
    assert(json.contains("\"events\""))
  }

  test("checks semantic report expectations") {
    val report =
      PerformanceReport(
        label = "synthetic",
        spans = Vector(
          PerformanceSpan("snapshot: startup menu graph cache load", Duration(8, "millis"), Vector("status" -> "Hit")),
          PerformanceSpan("plugin vanilla: graph cache hit", Duration(25, "millis"), Vector("entries" -> "576", "packages" -> "25"))
        ),
        events = Vector(
          PerformanceEvent("tree entry summary cache", Duration(2, "millis"), Vector("status" -> "Hit")),
          PerformanceEvent("selected menu 0x12345678 row result", Duration(12, "millis"), Vector("displayed" -> "144"))
        ),
        wallClock = Duration(42, "millis"),
        details = Vector("pluginsScanSource" -> "CachedManifest")
      )

    val violations =
      PerformanceExpectations.violations(
        report,
        PerformanceExpectations(
          requiredDetails = Vector("pluginsScanSource" -> "CachedManifest"),
          requiredSpans = Vector("plugin*graph*hit"),
          requiredSpanDetails = Vector(
            PerformanceDetailExpectation(
              "snapshot*startup*graph*cache*load",
              "status",
              PerformanceDetailPredicate.Equals("Hit")
            ),
            PerformanceDetailExpectation("plugin*graph*hit", "packages", PerformanceDetailPredicate.GreaterThanOrEqual(25))
          ),
          requiredEvents = Vector("tree*summary*cache"),
          requiredEventDetails = Vector(
            PerformanceDetailExpectation("selected*row*result", "displayed", PerformanceDetailPredicate.GreaterThan(0)),
            PerformanceDetailExpectation("selected*row*result", "displayed", PerformanceDetailPredicate.GreaterThanOrEqual(144))
          )
        )
      )

    assertEquals(violations, Vector.empty)
  }

  test("reports semantic expectation failures") {
    val report =
      PerformanceReport(
        label = "synthetic",
        spans = Vector(PerformanceSpan("snapshot load", Duration(10, "millis"), Vector("status" -> "Miss"))),
        events = Vector(PerformanceEvent("row result", Duration(10, "millis"), Vector("displayed" -> "0"))),
        wallClock = Duration(10, "millis"),
        details = Vector("pluginsScanSource" -> "FileSystem")
      )

    val violations =
      PerformanceExpectations.violations(
        report,
        PerformanceExpectations(
          requiredDetails = Vector("pluginsScanSource" -> "CachedManifest"),
          requiredSpans = Vector("plugin*graph*hit"),
          requiredSpanDetails = Vector(
            PerformanceDetailExpectation("snapshot*load", "status", PerformanceDetailPredicate.Equals("Hit")),
            PerformanceDetailExpectation("snapshot*load", "status", PerformanceDetailPredicate.GreaterThanOrEqual(1))
          ),
          requiredEventDetails = Vector(
            PerformanceDetailExpectation("row*result", "displayed", PerformanceDetailPredicate.GreaterThan(0))
          )
        )
      )

    assertEquals(violations.size, 5)
    assert(violations.exists(_.contains("pluginsScanSource")))
    assert(violations.exists(_.contains("plugin*graph*hit")))
    assert(violations.exists(_.contains("status")))
    assert(violations.exists(_.contains("displayed")))
  }

  test("forbids unexpected semantic work in matching spans and events") {
    val report =
      PerformanceReport(
        label = "synthetic",
        spans = Vector(
          PerformanceSpan(
            "selected menu target analysis",
            Duration(10, "millis"),
            Vector("displayFullImageReads" -> "2", "displayTargetedImageHits" -> "8")
          )
        ),
        events = Vector(
          PerformanceEvent("startup guard", Duration(1, "millis"), Vector("foregroundDecision" -> "Foreground"))
        ),
        wallClock = Duration(10, "millis")
      )

    val violations =
      PerformanceExpectations.violations(
        report,
        PerformanceExpectations(
          forbiddenSpanDetails = Vector(
            PerformanceForbiddenDetailExpectation("selected*target*analysis", "displayFullImageReads"),
            PerformanceForbiddenDetailExpectation(
              "selected*target*analysis",
              "displayTargetedImageHits",
              Some(PerformanceDetailPredicate.Equals("99"))
            )
          ),
          forbiddenEventDetails = Vector(
            PerformanceForbiddenDetailExpectation(
              "startup*guard",
              "foregroundDecision",
              Some(PerformanceDetailPredicate.Equals("Foreground"))
            )
          )
        )
      )

    assertEquals(violations.size, 2)
    assert(violations.exists(_.contains("displayFullImageReads")))
    assert(violations.exists(_.contains("foregroundDecision")))
  }
