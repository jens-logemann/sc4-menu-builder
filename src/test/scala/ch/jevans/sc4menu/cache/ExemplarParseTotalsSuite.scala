package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.perf.PerformanceSpan
import scala.concurrent.duration.Duration

class ExemplarParseTotalsSuite extends munit.FunSuite:
  private def populated(): ExemplarParseTotalsAccumulator =
    val owner = ExemplarParseTotalsAccumulator()
    owner.success(ExemplarParseMetrics(10, 20, 30, 2, 3, Map("z" -> 1, "a" -> 2), 4, 40),
      10, 5, 1100000)
    owner.success(ExemplarParseMetrics(1, 2, 3, 1, 2, Map("a" -> 3), 2, 4),
      5, 3, 900000, failureCount = 2)
    owner

  private val decodeDetails = Vector(
    "packages" -> "2", "entries" -> "15", "candidateEntries" -> "6", "snapshots" -> "8",
    "fastParserSnapshots" -> "3", "scdbpfFallbackSnapshots" -> "5", "interestingProperties" -> "7",
    "parallelism" -> "4", "taskTime" -> "true")
  private val fallbackDetails = Vector("fastParserFallback.a" -> "5", "fastParserFallback.z" -> "1")
  private val content = expected("exemplar cache: miss exemplar content conversion task time", 22,
    "packages" -> "2", "candidateEntries" -> "6", "snapshots" -> "8", "parallelism" -> "4", "taskTime" -> "true")
  private val properties = expected("exemplar cache: miss exemplar property extraction task time", 33,
    "packages" -> "2", "snapshots" -> "8", "interestingProperties" -> "7", "parallelism" -> "4", "taskTime" -> "true")

  test("combined read attribution preserves complete ordered parse spans and summed fallback reasons") {
    val spans = populated().snapshot.spans(ExemplarReadAttribution.ReusedDirectory, 3, 7, 4)
    assertEquals(spans, Vector(
      expected("exemplar cache: miss reused directory DBPF read task time", 44,
        "packages" -> "3", "parsed" -> "2", "taskTime" -> "true", "attribution" -> "same-directory-read", "additionalReads" -> "0"),
      expected("exemplar cache: miss exemplar decode task time", 11, (decodeDetails ++ fallbackDetails)*),
      content, properties))
  }

  test("standalone whole-read failure adds read and task costs without inventing a parsed package") {
    val owner = populated()
    owner.failure(6, 1000000)
    val totals = owner.snapshot
    assertEquals(totals.parsedPackages, 2)
    assertEquals(totals.diagnostics, 3)
    assertEquals(totals.spans(ExemplarReadAttribution.Standalone, 3, 7, 4), Vector(
      expected("exemplar cache: miss DBPF read task time", 50,
        "packages" -> "3", "parsed" -> "2", "diagnostics" -> "3", "parallelism" -> "4", "taskTime" -> "true"),
      expected("exemplar cache: miss exemplar decode task time", 11,
        (decodeDetails ++ Vector("totalParseTaskMs" -> "3") ++ fallbackDetails)*), content, properties))
  }

  test("earlier totals and their spans remain immutable after later success and failure") {
    val owner = populated()
    val first = owner.snapshot
    val spans = first.spans(ExemplarReadAttribution.Standalone, 3, 7, 4)
    owner.success(ExemplarParseMetrics(10, 20, 30, 2, 3, Map("a" -> 10), 4, 40), 10, 5)
    owner.failure(6, 1000000)
    assertEquals(first.parsedPackages, 2)
    assertEquals(first.metrics.fastParserFallbackReasons, Map("a" -> 5, "z" -> 1))
    assertEquals(first.spans(ExemplarReadAttribution.Standalone, 3, 7, 4), spans)
    assertEquals(owner.snapshot.parsedPackages, 3)
    assertEquals(owner.snapshot.metrics.fastParserFallbackReasons, Map("a" -> 15, "z" -> 1))
  }

  private def expected(label: String, nanos: Long, details: (String, String)*): PerformanceSpan =
    PerformanceSpan(label, Duration.fromNanos(nanos), details.toVector)
