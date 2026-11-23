package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.perf.PerformanceSpan
import scala.concurrent.duration.Duration

/** Caller-confined checkpoint execution and telemetry; batching and final flush remain caller-owned. */
private[cache] final class CacheCheckpointReporter[A](
    cache: ShardedCacheSession[A],
    progress: String => Unit,
    cancelIfRequested: () => Unit
):
  private var elapsedNanos = 0L
  private var flushes = 0
  private var dirtyShards = 0
  private var failures = 0

  def flush(message: => String): Unit =
    if cache.dirtyShardCount > 0 then
      cancelIfRequested()
      progress(message)
      val dirtyBeforeFlush = cache.dirtyShardCount
      val started = System.nanoTime()
      val flushed = cache.flush()
      elapsedNanos += System.nanoTime() - started
      flushes += 1
      dirtyShards += dirtyBeforeFlush
      if !flushed then failures += 1

  def snapshot: CacheCheckpointTotals = CacheCheckpointTotals(elapsedNanos, flushes, dirtyShards, failures)

private[cache] final case class CacheCheckpointTotals(
    elapsedNanos: Long,
    flushes: Int,
    dirtyShards: Int,
    failures: Int
):
  def span(label: String): PerformanceSpan = PerformanceSpan(
    label,
    Duration.fromNanos(elapsedNanos),
    Vector("flushes" -> flushes.toString, "dirtyShards" -> dirtyShards.toString,
      "status" -> (if failures == 0 then "ok" else "failed"), "flushFailures" -> failures.toString))
