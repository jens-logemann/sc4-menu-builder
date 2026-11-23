package ch.jevans.sc4menu.perf

import ch.jevans.sc4menu.perf.{PerformanceRecorder, PerformanceSpanRecorder, PerformanceTiming}

import scala.concurrent.duration.Duration

class PerformanceTimingSuite extends munit.FunSuite:
  test("records span values and lazy details after the measured body") {
    val recorder = PerformanceRecorder("sample")
    var value = "before"
    val result =
      recorder.time("work", Vector("state" -> value)) {
        value = "after"
        42
      }

    assertEquals(result, 42)
    val report = recorder.report
    assertEquals(report.spans.size, 1)
    assertEquals(report.spans.head.label, "work")
    assertEquals(report.spans.head.details, Vector("state" -> "after"))
  }

  test("formats report lines with details and events") {
    val recorder = PerformanceRecorder("sample")
    recorder.addDetail("files", 3)
    recorder.event("started", "phase" -> "scan")
    recorder.time("work")("ok")

    val lines = recorder.report.lines

    assert(lines.exists(_.contains("Performance report: sample")))
    assert(lines.exists(_.contains("files: 3")))
    assert(lines.exists(_.contains("started at")))
    assert(lines.exists(_.contains("work:")))
  }

  test("records reusable nested phase spans") {
    val spans = PerformanceSpanRecorder()
    val value =
      spans.timeWith("phase") {
        Vector("a", "b")
      }(items => Vector("items" -> items.size))

    assertEquals(value, Vector("a", "b"))
    assertEquals(spans.result.size, 1)
    assertEquals(spans.result.head.label, "phase")
    assertEquals(spans.result.head.details, Vector("items" -> "2"))
  }

  test("formats short and long durations") {
    assertEquals(PerformanceTiming.format(Duration.fromNanos(999000000)), "999 ms")
    assertEquals(PerformanceTiming.format(Duration.fromNanos(1500000000)), "1.500 s")
  }
