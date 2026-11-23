package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.perf.PerformanceSpan
import scala.concurrent.duration.Duration

class DirectoryParseTotalsSuite extends munit.FunSuite:
  test("successful and failed directory reads retain exact ordered task spans") {
    val owner = DirectoryParseTotalsAccumulator()
    owner.success(10, 20, 1100000, 4)
    owner.success(1, 2, 900000, 3)
    owner.failure(6, 1000000)
    val totals = owner.snapshot
    assertEquals(totals.spans(3, 4), Vector(
      PerformanceSpan("directory cache: miss DBPF read task time", Duration.fromNanos(17), Vector(
        "files" -> "3", "parsed" -> "2", "diagnostics" -> "1", "entries" -> "7", "parallelism" -> "4", "taskTime" -> "true")),
      PerformanceSpan("directory cache: miss directory decode task time", Duration.fromNanos(22), Vector(
        "files" -> "2", "entries" -> "7", "parallelism" -> "4", "taskTime" -> "true", "totalParseTaskMs" -> "3"))))
    owner.success(100, 200, 1000000, 10)
    owner.failure(5, 1000000)
    assertEquals(totals.parsed, 2)
    assertEquals(totals.entries, 7)
    assertEquals(totals.diagnostics, 1)
    assertEquals(owner.snapshot.parsed, 3)
    assertEquals(owner.snapshot.entries, 17)
    assertEquals(owner.snapshot.diagnostics, 2)
  }
