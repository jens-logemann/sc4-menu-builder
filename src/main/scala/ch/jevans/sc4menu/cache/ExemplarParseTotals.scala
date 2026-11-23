package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.perf.PerformanceSpan
import scala.concurrent.duration.Duration

private[cache] enum ExemplarReadAttribution:
  case ReusedDirectory, Standalone

/** Caller-confined scalar accumulation; take one immutable snapshot after the batch loop. */
private[cache] final class ExemplarParseTotalsAccumulator:
  private var readNanos = 0L
  private var decodeNanos = 0L
  private var contentNanos = 0L
  private var propertyNanos = 0L
  private var fastSnapshots = 0
  private var fallbackSnapshots = 0
  private var fallbackReasons = Map.empty[String, Int]
  private var candidates = 0
  private var packages = 0
  private var entries = 0
  private var snapshots = 0
  private var taskNanos = 0L
  private var diagnostics = 0

  def success(metrics: ExemplarParseMetrics, entryCount: Int, snapshotCount: Int,
      totalTaskNanos: Long = 0L, failureCount: Int = 0): Unit =
    readNanos += metrics.dbpfReadNanos
    decodeNanos += metrics.decodeNanos
    contentNanos += metrics.contentDecodeNanos
    propertyNanos += metrics.propertyExtractNanos
    fastSnapshots += metrics.fastParserSnapshots
    fallbackSnapshots += metrics.scdbpfFallbackSnapshots
    fallbackReasons = ExemplarParseTimingDetails.merge(fallbackReasons, metrics.fastParserFallbackReasons)
    candidates += metrics.candidateCount
    packages += 1
    entries += entryCount
    snapshots += snapshotCount
    taskNanos += totalTaskNanos
    diagnostics += failureCount

  def failure(dbpfReadNanos: Long, totalTaskNanos: Long): Unit =
    readNanos += dbpfReadNanos
    taskNanos += totalTaskNanos
    diagnostics += 1

  def snapshot: ExemplarParseTotals =
    ExemplarParseTotals(ExemplarParseMetrics(decodeNanos, contentNanos, propertyNanos, fastSnapshots,
      fallbackSnapshots, fallbackReasons, candidates, readNanos), packages, entries, snapshots, taskNanos, diagnostics)

private[cache] final case class ExemplarParseTotals(
    metrics: ExemplarParseMetrics,
    parsedPackages: Int,
    entries: Int,
    snapshots: Int,
    totalTaskNanos: Long,
    diagnostics: Int
):
  def spans(attribution: ExemplarReadAttribution, requestedPackages: Int,
      interestingProperties: Int, parallelism: Int): Vector[PerformanceSpan] =
    val reused = attribution == ExemplarReadAttribution.ReusedDirectory
    val read = if reused then
      span("exemplar cache: miss reused directory DBPF read task time", metrics.dbpfReadNanos,
        "packages" -> requestedPackages, "parsed" -> parsedPackages, "taskTime" -> true,
        "attribution" -> "same-directory-read", "additionalReads" -> 0)
    else
      span("exemplar cache: miss DBPF read task time", metrics.dbpfReadNanos,
        "packages" -> requestedPackages, "parsed" -> parsedPackages, "diagnostics" -> diagnostics,
        "parallelism" -> parallelism, "taskTime" -> true)
    val decodeDetails = Vector[(String, Any)](
      "packages" -> parsedPackages, "entries" -> entries, "candidateEntries" -> metrics.candidateCount,
      "snapshots" -> snapshots, "fastParserSnapshots" -> metrics.fastParserSnapshots,
      "scdbpfFallbackSnapshots" -> metrics.scdbpfFallbackSnapshots, "interestingProperties" -> interestingProperties,
      "parallelism" -> parallelism, "taskTime" -> true) ++
      Option.when(!reused)("totalParseTaskMs" -> Duration.fromNanos(totalTaskNanos).toMillis).toVector ++
      ExemplarParseTimingDetails.fallbackDetails(metrics.fastParserFallbackReasons)
    Vector(read,
      span("exemplar cache: miss exemplar decode task time", metrics.decodeNanos, decodeDetails*),
      span("exemplar cache: miss exemplar content conversion task time", metrics.contentDecodeNanos,
        "packages" -> parsedPackages, "candidateEntries" -> metrics.candidateCount, "snapshots" -> snapshots,
        "parallelism" -> parallelism, "taskTime" -> true),
      span("exemplar cache: miss exemplar property extraction task time", metrics.propertyExtractNanos,
        "packages" -> parsedPackages, "snapshots" -> snapshots, "interestingProperties" -> interestingProperties,
        "parallelism" -> parallelism, "taskTime" -> true))

  private def span(label: String, nanos: Long, details: (String, Any)*): PerformanceSpan =
    PerformanceSpan(label, Duration.fromNanos(nanos), details.map { case (key, value) => key -> String.valueOf(value) }.toVector)
