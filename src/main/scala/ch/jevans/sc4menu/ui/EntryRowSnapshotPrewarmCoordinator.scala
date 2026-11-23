package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.EntryRowSearchIndex
import java.util.concurrent.CancellationException
import java.util.logging.Logger

private[ui] object EntryRowSnapshotPrewarmCoordinator:
  final case class Preparation[R](build: (() => Boolean) => R, save: R => Option[EntryRowSearchIndex],
      outputCurrent: () => Boolean, publishOutput: () => Unit)
  trait Host[A, R]:
    def closed: Boolean
    def allEntriesRowsVisible: Boolean
    def snapshotMatches(value: A): Boolean
    def ensureContext(value: A): Unit
    def hasCachedRows: Boolean
    def fingerprint: String
    def capture(value: A, analysis: TargetAnalysisResult): Preparation[R]
    def adopt(index: EntryRowSearchIndex): Unit

/** Coordinates admission and captured row-cache publication over the existing physical worker. */
private[ui] final class EntryRowSnapshotPrewarmCoordinator[A, R](session: TargetAnalysisSession,
    worker: EntryRowSnapshotPrewarmController, host: EntryRowSnapshotPrewarmCoordinator.Host[A, R], logger: Logger):
  def queue(value: A, analysis: TargetAnalysisResult): Unit =
    if host.closed then return
    if !analysis.canPersistFullEntryRows || host.allEntriesRowsVisible || !host.snapshotMatches(value) then return
    host.ensureContext(value)
    if host.hasCachedRows then return
    if worker.isRunning then return
    val generation = session.generation
    val fingerprint = host.fingerprint
    val prepared = host.capture(value, analysis)
    logger.info("Queueing all-entry row snapshot prewarm after full entry-name prewarm")
    worker.start(
      build = cancelled =>
        val rows = prepared.build(cancelled)
        if cancelled() then throw CancellationException("All-entry row snapshot prewarm cancelled")
        prepared.save(rows),
      isCurrent = () => !host.closed && host.snapshotMatches(value) && session.generation == generation &&
        host.fingerprint == fingerprint && prepared.outputCurrent(),
      onPublish = next =>
        prepared.publishOutput()
        host.adopt(next))
