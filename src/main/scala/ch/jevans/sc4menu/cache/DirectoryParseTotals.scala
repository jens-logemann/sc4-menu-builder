package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.perf.PerformanceSpan
import scala.concurrent.duration.Duration

/** Caller-confined parse telemetry; staging and checkpoint clocks belong to the coordinator. */
private[cache] final class DirectoryParseTotalsAccumulator:
  private var readNanos = 0L
  private var decodeNanos = 0L
  private var taskNanos = 0L
  private var parsed = 0
  private var entries = 0
  private var diagnostics = 0

  def success(dbpfReadNanos: Long, directoryDecodeNanos: Long, totalTaskNanos: Long, entryCount: Int): Unit =
    readNanos += dbpfReadNanos
    decodeNanos += directoryDecodeNanos
    taskNanos += totalTaskNanos
    parsed += 1
    entries += entryCount

  def failure(dbpfReadNanos: Long, totalTaskNanos: Long): Unit =
    readNanos += dbpfReadNanos
    taskNanos += totalTaskNanos
    diagnostics += 1

  def snapshot: DirectoryParseTotals = DirectoryParseTotals(readNanos, decodeNanos, taskNanos, parsed, entries, diagnostics)

private[cache] final case class DirectoryParseTotals(
    readNanos: Long,
    decodeNanos: Long,
    totalTaskNanos: Long,
    parsed: Int,
    entries: Int,
    diagnostics: Int
):
  def spans(requestedFiles: Int, parallelism: Int): Vector[PerformanceSpan] = Vector(
    span("directory cache: miss DBPF read task time", readNanos,
      "files" -> requestedFiles, "parsed" -> parsed, "diagnostics" -> diagnostics, "entries" -> entries,
      "parallelism" -> parallelism, "taskTime" -> true),
    span("directory cache: miss directory decode task time", decodeNanos,
      "files" -> parsed, "entries" -> entries, "parallelism" -> parallelism, "taskTime" -> true,
      "totalParseTaskMs" -> Duration.fromNanos(totalTaskNanos).toMillis))

  private def span(label: String, nanos: Long, details: (String, Any)*): PerformanceSpan =
    PerformanceSpan(label, Duration.fromNanos(nanos), details.map { case (key, value) => key -> String.valueOf(value) }.toVector)
