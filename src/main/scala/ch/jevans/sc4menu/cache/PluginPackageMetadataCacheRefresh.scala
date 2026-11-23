package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.{
  DbpfResourceReadFailure,
  DbpfIndexReader,
  DbpfPackageIndex,
  DbpfPackageIndexResult,
  ExemplarPropertySnapshot
}
import ch.jevans.sc4menu.model.ResourceKind
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, PluginLoadOrder, ScanDiagnostic}
import ch.jevans.sc4menu.util.ParallelTasks

import scala.concurrent.duration.Duration

final case class PluginPackageMetadataCacheRefreshResult(
    directory: PluginDirectoryCacheResult,
    exemplars: PluginExemplarMetadataCacheResult
)

object PluginPackageMetadataCacheRefresh:
  def refresh(
      files: Vector[PluginFile],
      includeDisabled: Boolean,
      directoryCache: PluginDirectoryCache,
      exemplarCache: PluginExemplarMetadataCache,
      parallelism: Int,
      progress: String => Unit = _ => (),
      cancelIfRequested: () => Unit = () => ()
  ): PluginPackageMetadataCacheRefreshResult =
    val orderedFiles = PluginLoadOrder.sortByPath(files)(_.relativePath)
    val directoryPhases = PerformanceSpanRecorder()
    val exemplarPhases = PerformanceSpanRecorder()
    cancelIfRequested()

    val candidates =
      directoryPhases.timeWith("directory cache: candidate filter") {
        cancelIfRequested()
        orderedFiles
          .filter(file => dbpfLikeKinds.contains(file.kind))
          .filter(file => includeDisabled || file.state == PluginFileState.Enabled)
      }(values => Vector("files" -> orderedFiles.size, "candidates" -> values.size))
    val directoryCandidatesWithKeys =
      directoryPhases.timeWith("directory cache: cache key build") {
        candidates.map(file => KeyedFile(file, PluginDirectoryCacheStore.recordKey(file.path)))
      }(values => Vector("keys" -> values.size, "shards" -> values.iterator.map(value => ShardedCacheStore.shardId(value.key)).toSet.size))

    val directoryPackedCache =
      directoryPhases.timeWith("directory cache: packed shard load") {
        ShardedCacheStore.open(
          root = directoryCache.cacheRoot,
          layerMagic = PluginDirectoryCache.PackedMagic,
          version = PluginDirectoryCache.PackedVersion,
          keys = directoryCandidatesWithKeys.map(_.key),
          codec = PluginDirectoryCacheStore,
          progressLabel = "Loading DBPF directory cache shards",
          progress = progress,
          cancelIfRequested = cancelIfRequested
        )
      }(session => Vector("loadedShards" -> session.loadedShardCount, "records" -> session.recordCount))

    progress(s"Checking plugin DBPF directory cache: 0 of ${candidates.size} files")
    cancelIfRequested()
    val directoryLookups =
      directoryPhases.timeWith("directory cache: freshness lookup") {
        ParallelTasks.mapOrderedWithProgress(directoryCandidatesWithKeys.zipWithIndex, parallelism) { case (keyed, ordinal) =>
          cancelIfRequested()
          DirectoryLookupResult(ordinal, keyed.file, keyed.key, loadFreshDirectory(keyed.file, keyed.key, directoryPackedCache))
        } { case (done, _) =>
          reportProgress(progress, "Checking plugin DBPF directory cache", done, candidates.size, "files")
        }
      } { values =>
        val hitCount = values.count(_.lookup.isInstanceOf[DirectoryLookup.Hit])
        Vector("lookups" -> values.size, "hits" -> hitCount, "missesOrStale" -> (values.size - hitCount))
      }

    val directoryHits = Vector.newBuilder[(Int, DbpfPackageIndex)]
    val directoryMisses = Vector.newBuilder[DirectoryMissTarget]
    var directoryStaleOrUnreadable = 0
    directoryPhases.time("directory cache: partition lookup results") {
      directoryLookups.foreach {
        case DirectoryLookupResult(ordinal, _, _, DirectoryLookup.Hit(index)) =>
          directoryHits += ordinal -> index
        case DirectoryLookupResult(ordinal, file, key, DirectoryLookup.Miss) =>
          directoryMisses += DirectoryMissTarget(ordinal, file, key)
        case DirectoryLookupResult(ordinal, file, key, DirectoryLookup.StaleOrUnreadable) =>
          directoryStaleOrUnreadable += 1
          directoryMisses += DirectoryMissTarget(ordinal, file, key)
      }
    }

    val directoryHitVector = directoryHits.result()
    val directoryMissVector = directoryMisses.result()
    val directoryHitExemplarCandidates =
      directoryHitVector.filter { case (_, packageIndex) => hasExemplarMetadata(packageIndex) }
    val exemplarKeys =
      exemplarPhases.timeWith("exemplar cache: cache key build") {
        (directoryHitExemplarCandidates.map { case (ordinal, packageIndex) =>
          ExemplarHitPackageTarget(ordinal, packageIndex, PluginExemplarMetadataCacheStore.recordKey(packageIndex.file.path))
        } ++ directoryMissVector.map(miss =>
          ExemplarMissFileTarget(miss.ordinal, miss.file, PluginExemplarMetadataCacheStore.recordKey(miss.file.path))
        )).sortBy(_.ordinal)
      }(values => Vector("keys" -> values.size, "shards" -> values.iterator.map(value => ShardedCacheStore.shardId(value.key)).toSet.size))

    val exemplarPackedCache =
      exemplarPhases.timeWith("exemplar cache: packed shard load") {
        ShardedCacheStore.open(
          root = exemplarCache.cacheRoot,
          layerMagic = PluginExemplarMetadataCache.PackedMagic,
          version = PluginExemplarMetadataCache.PackedVersion,
          keys = exemplarKeys.map(_.key),
          codec = PluginExemplarMetadataCacheStore,
          progressLabel = "Loading exemplar metadata cache shards",
          progress = progress,
          cancelIfRequested = cancelIfRequested
        )
      }(session => Vector("loadedShards" -> session.loadedShardCount, "records" -> session.recordCount))

    progress(s"Checking plugin exemplar metadata cache: 0 of ${exemplarKeys.size} packages")
    cancelIfRequested()
    val exemplarHitPackageLookups =
      exemplarPhases.timeWith("exemplar cache: freshness lookup") {
        ParallelTasks.mapOrderedWithProgress(exemplarKeys, parallelism) {
          case target: ExemplarHitPackageTarget =>
            cancelIfRequested()
            ExemplarLookupResult(target.ordinal, target, loadFreshExemplar(target.packageIndex.file, target.key, exemplarPackedCache))
          case target: ExemplarMissFileTarget =>
            cancelIfRequested()
            ExemplarLookupResult(target.ordinal, target, loadFreshExemplar(target.file, target.key, exemplarPackedCache))
        } { case (done, _) =>
          reportProgress(progress, "Checking plugin exemplar metadata cache", done, exemplarKeys.size, "packages")
        }
      } { values =>
        val hitCount = values.count(_.lookup.isInstanceOf[ExemplarLookup.Hit])
        Vector("lookups" -> values.size, "hits" -> hitCount, "missesOrStale" -> (values.size - hitCount))
      }

    val directoryMissExemplarLookup = exemplarHitPackageLookups.collect {
      case ExemplarLookupResult(_, target: ExemplarMissFileTarget, lookup) => target.ordinal -> lookup
    }.toMap
    val exemplarHitPackageLookupResults = exemplarHitPackageLookups.collect {
      case ExemplarLookupResult(_, target: ExemplarHitPackageTarget, lookup) => target -> lookup
    }

    val exemplarResults = Vector.newBuilder[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))]
    val standaloneExemplarMisses = Vector.newBuilder[(Int, DbpfPackageIndex)]
    var cachedPartitionHits = 0
    var exemplarStaleOrUnreadable = 0
    exemplarPhases.time("exemplar cache: partition lookup results") {
      exemplarHitPackageLookupResults.foreach {
        case (target, ExemplarLookup.Hit(snapshots)) =>
          cachedPartitionHits += 1
          exemplarResults += target.ordinal -> (target.packageIndex -> snapshots)
        case (target, ExemplarLookup.Miss) =>
          standaloneExemplarMisses += target.ordinal -> target.packageIndex
        case (target, ExemplarLookup.StaleOrUnreadable) =>
          exemplarStaleOrUnreadable += 1
          standaloneExemplarMisses += target.ordinal -> target.packageIndex
      }
    }

    val directoryMissesWithExemplarLookup =
      directoryMissVector.map(miss => miss.copy(exemplarLookup = directoryMissExemplarLookup.getOrElse(miss.ordinal, ExemplarLookup.Miss)))

    progress(s"Parsing changed plugin package metadata: 0 of ${directoryMissesWithExemplarLookup.size} files")
    val exemplarParseStarted = System.nanoTime()
    val parsedDirectoryMisses =
      directoryPhases.timeWith("directory cache: parse misses") {
        parseDirectoryMissesWithCheckpoints(
          directoryMissesWithExemplarLookup,
          directoryPackedCache,
          exemplarPackedCache,
          exemplarCache.interestingProperties,
          parallelism,
          progress,
          cancelIfRequested
        )
      }(value =>
        Vector(
          "misses" -> directoryMissesWithExemplarLookup.size,
          "parsed" -> value.directoryParsedCount,
          "checkpointBatches" -> value.directoryCheckpointBatches,
          "flushFailures" -> value.directoryFlushFailures,
          "onePassExemplarPackages" -> value.exemplarDecodedFromDirectoryReadCount
        )
      )
    directoryPhases.addSpans(parsedDirectoryMisses.directoryPhaseTimings)

    parsedDirectoryMisses.exemplarHits.foreach(exemplarResults += _)
    parsedDirectoryMisses.exemplarMisses.foreach { value =>
      exemplarResults += value.ordinal -> (value.packageIndex -> value.snapshots)
    }
    exemplarStaleOrUnreadable += parsedDirectoryMisses.exemplarStaleOrUnreadable

    val standaloneMissVector = standaloneExemplarMisses.result()
    progress(s"Parsing changed plugin exemplar metadata: 0 of ${standaloneMissVector.size} packages")
    val parsedStandaloneExemplars =
      parseStandaloneExemplarMissesWithCheckpoints(
        standaloneMissVector,
        exemplarPackedCache,
        exemplarCache.interestingProperties,
        parallelism,
        progress,
        cancelIfRequested
      )
    parsedStandaloneExemplars.packageSnapshots.foreach(exemplarResults += _)
    val exemplarParseNanos = System.nanoTime() - exemplarParseStarted

    exemplarPhases.addSpans(
      Vector(
        span(
          "exemplar cache: candidate filter",
          0L,
          "packages" -> (directoryHitVector.size + parsedDirectoryMisses.directoryPackages.size),
          "candidates" -> (directoryHitExemplarCandidates.size + parsedDirectoryMisses.exemplarEligibleFromDirectoryMisses)
        ),
        span(
          "exemplar cache: parse misses",
          exemplarParseNanos,
          "misses" -> (standaloneMissVector.size + parsedDirectoryMisses.exemplarMissCount),
          "parsed" -> (parsedStandaloneExemplars.parsedCount + parsedDirectoryMisses.exemplarDecodedFromDirectoryReadCount),
          "checkpointBatches" -> (parsedStandaloneExemplars.checkpointBatches + parsedDirectoryMisses.exemplarCheckpointFlushes),
          "flushFailures" -> (parsedStandaloneExemplars.flushFailures + parsedDirectoryMisses.exemplarFlushFailures),
          "reusedDirectoryReadPackages" -> parsedDirectoryMisses.exemplarDecodedFromDirectoryReadCount
        )
      ) ++ parsedDirectoryMisses.exemplarPhaseTimings ++ parsedStandaloneExemplars.phaseTimings
    )

    val directoryPackages = Vector.newBuilder[(Int, DbpfPackageIndex)]
    val directoryDiagnostics = Vector.newBuilder[ScanDiagnostic]
    directoryPhases.time("directory cache: assemble packages") {
      directoryHitVector.foreach(directoryPackages += _)
      parsedDirectoryMisses.directoryPackages.foreach(directoryPackages += _)
      parsedDirectoryMisses.directoryDiagnostics.foreach(directoryDiagnostics += _)
    }
    val directoryFlushed =
      directoryPhases.time("directory cache: flush dirty shards") {
        directoryPackedCache.flush()
      }
    if !directoryFlushed then progress("Packed plugin DBPF directory cache write failed; continuing without persistent update")

    val orderedPackages =
      directoryPhases.timeWith("directory cache: order packages") {
        directoryPackages.result().sortBy(_._1).map(_._2)
      }(values => Vector("packages" -> values.size))

    val exemplarPackageSnapshots = Vector.newBuilder[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))]
    val exemplarDiagnostics = Vector.newBuilder[ScanDiagnostic]
    exemplarPhases.time("exemplar cache: assemble snapshots") {
      exemplarResults.result().foreach(exemplarPackageSnapshots += _)
      parsedDirectoryMisses.exemplarDiagnostics.foreach(exemplarDiagnostics += _)
      parsedStandaloneExemplars.diagnostics.foreach(exemplarDiagnostics += _)
    }
    val exemplarFlushed =
      exemplarPhases.time("exemplar cache: flush dirty shards") {
        exemplarPackedCache.flush()
      }
    if !exemplarFlushed then progress("Packed plugin exemplar metadata cache write failed; continuing without persistent update")

    val orderedSnapshots =
      exemplarPhases.timeWith("exemplar cache: order snapshots") {
        exemplarPackageSnapshots.result().sortBy(_._1).map(_._2)
      }(values => Vector("packages" -> values.size, "snapshots" -> values.map(_._2.size).sum))

    val directoryStats =
      PluginDirectoryCacheStats(
        totalFiles = orderedFiles.size,
        eligibleFiles = candidates.size,
        cacheHits = directoryHitVector.size,
        cacheMisses = directoryMissVector.size,
        parsedFiles = parsedDirectoryMisses.directoryParsedCount,
        staleOrUnreadableRecords = directoryStaleOrUnreadable,
        phaseTimings = directoryPhases.result
      )
    val exemplarStats =
      PluginExemplarMetadataCacheStats(
        eligiblePackages = directoryHitExemplarCandidates.size + parsedDirectoryMisses.exemplarEligibleFromDirectoryMisses,
        cacheHits = cachedPartitionHits + parsedDirectoryMisses.exemplarHits.size,
        cacheMisses = standaloneMissVector.size + parsedDirectoryMisses.exemplarMissCount,
        parsedPackages = parsedStandaloneExemplars.parsedCount + parsedDirectoryMisses.exemplarDecodedFromDirectoryReadCount,
        staleOrUnreadableRecords = exemplarStaleOrUnreadable,
        phaseTimings = exemplarPhases.result
      )

    PluginPackageMetadataCacheRefreshResult(
      directory = PluginDirectoryCacheResult(
        DbpfPackageIndexResult(orderedPackages, directoryDiagnostics.result()),
        directoryStats
      ),
      exemplars = PluginExemplarMetadataCacheResult(
        packageSnapshots = orderedSnapshots,
        diagnostics = exemplarDiagnostics.result(),
        stats = exemplarStats
      )
    )

  private def parseDirectoryMissesWithCheckpoints(
      misses: Vector[DirectoryMissTarget],
      directoryPackedCache: ShardedCacheSession[PluginDirectoryCacheRecord],
      exemplarPackedCache: ShardedCacheSession[PluginExemplarMetadataCacheRecord],
      interestingProperties: Set[Int],
      parallelism: Int,
      progress: String => Unit,
      cancelIfRequested: () => Unit
  ): CombinedDirectoryMissResult =
    val directoryPackages = Vector.newBuilder[(Int, DbpfPackageIndex)]
    val directoryDiagnostics = Vector.newBuilder[ScanDiagnostic]
    val exemplarHits = Vector.newBuilder[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))]
    val exemplarMisses = Vector.newBuilder[ParsedDirectoryExemplarMiss]
    var exemplarEligible = 0
    var exemplarMissCount = 0
    var exemplarStale = 0
    val exemplarReadDiagnostics = Vector.newBuilder[ScanDiagnostic]
    val planningStarted = System.nanoTime()
    val batches =
      CacheCheckpointBatches.byShard(
        misses,
        item => item.directoryKey,
        item => item.ordinal,
        PluginDirectoryCache.CheckpointShardGroupCount
      )
    val planningNanos = System.nanoTime() - planningStarted
    val directoryParseTotals = DirectoryParseTotalsAccumulator()
    var directoryStagingNanos = 0L
    var directoryStagedRecords = 0
    var directoryStagedEntries = 0
    var directoryDirtyShardObservations = 0
    val directoryCheckpoints = CacheCheckpointReporter(directoryPackedCache, progress, cancelIfRequested)
    val exemplarParseTotals = ExemplarParseTotalsAccumulator()
    var exemplarStagingNanos = 0L
    var exemplarStagedRecords = 0
    var exemplarStagedSnapshots = 0
    var exemplarDirtyShardObservations = 0
    val exemplarCheckpoints = CacheCheckpointReporter(exemplarPackedCache, progress, cancelIfRequested)
    var completedBefore = 0
    batches.foreach { batch =>
      cancelIfRequested()
      val parsed = parseDirectoryMisses(batch, completedBefore, misses.size, interestingProperties, parallelism, progress, cancelIfRequested)
      val directoryStagingStarted = System.nanoTime()
      parsed.foreach {
        case (ordinal, Right(parsedMiss)) =>
          directoryParseTotals.success(parsedMiss.dbpfReadNanos, parsedMiss.directoryDecodeNanos,
            parsedMiss.totalNanos, parsedMiss.entryCount)
          directoryPackages += ordinal -> parsedMiss.packageIndex
          directoryStagedRecords += 1
          directoryStagedEntries += parsedMiss.entryCount
          directoryPackedCache.put(
            PluginDirectoryCacheStore.recordKey(parsedMiss.packageIndex.file.path),
            PluginDirectoryCacheRecord.fromPackage(parsedMiss.packageIndex)
          )
        case (_, Left(failure)) =>
          directoryParseTotals.failure(failure.dbpfReadNanos, failure.totalNanos)
          directoryDiagnostics += failure.diagnostic
      }
      directoryDirtyShardObservations += directoryPackedCache.dirtyShardCount
      directoryStagingNanos += System.nanoTime() - directoryStagingStarted

      val exemplarStagingStarted = System.nanoTime()
      parsed.foreach {
        case (ordinal, Right(parsedMiss)) if hasExemplarMetadata(parsedMiss.packageIndex) =>
          exemplarEligible += 1
          parsedMiss.exemplar match
            case DirectoryMissExemplar.CachedHit(snapshots) =>
              exemplarHits += ordinal -> (parsedMiss.packageIndex -> snapshots)
            case DirectoryMissExemplar.Decoded(decoded) =>
              if decoded.cacheMiss == ExemplarCacheMiss.StaleOrUnreadable then exemplarStale += 1
              exemplarMissCount += 1
              exemplarParseTotals.success(decoded.metrics, parsedMiss.entryCount, decoded.snapshots.size)
              exemplarMisses += ParsedDirectoryExemplarMiss(ordinal, parsedMiss.packageIndex, decoded.snapshots)
              exemplarReadDiagnostics ++= decoded.failures.map(_.diagnostic(parsedMiss.packageIndex.file.path))
              if decoded.failures.isEmpty then
                exemplarStagedRecords += 1
                exemplarStagedSnapshots += decoded.snapshots.size
                exemplarPackedCache.put(
                  PluginExemplarMetadataCacheStore.recordKey(parsedMiss.packageIndex.file.path),
                  PluginExemplarMetadataCacheRecord.fromSnapshots(parsedMiss.packageIndex, decoded.snapshots)
                )
        case _ => ()
      }
      exemplarDirtyShardObservations += exemplarPackedCache.dirtyShardCount
      exemplarStagingNanos += System.nanoTime() - exemplarStagingStarted

      completedBefore += batch.size
      directoryCheckpoints.flush(s"Checkpointing plugin DBPF directory cache: $completedBefore of ${misses.size} files")
      exemplarCheckpoints.flush(s"Checkpointing plugin exemplar metadata cache: $completedBefore of ${misses.size} files")
    }
    val directoryCheckpointTotals = directoryCheckpoints.snapshot
    val exemplarCheckpointTotals = exemplarCheckpoints.snapshot
    val directoryTotals = directoryParseTotals.snapshot
    val exemplarTotals = exemplarParseTotals.snapshot
    CombinedDirectoryMissResult(
      directoryPackages = directoryPackages.result(),
      directoryDiagnostics = directoryDiagnostics.result(),
      exemplarDiagnostics = exemplarReadDiagnostics.result(),
      exemplarHits = exemplarHits.result(),
      exemplarMisses = exemplarMisses.result(),
      directoryParsedCount = directoryTotals.parsed,
      directoryCheckpointBatches = batches.size,
      directoryFlushFailures = directoryCheckpointTotals.failures,
      exemplarEligibleFromDirectoryMisses = exemplarEligible,
      exemplarMissCount = exemplarMissCount,
      exemplarStaleOrUnreadable = exemplarStale,
      exemplarDecodedFromDirectoryReadCount = exemplarTotals.parsedPackages,
      exemplarCheckpointFlushes = exemplarCheckpointTotals.flushes,
      exemplarFlushFailures = exemplarCheckpointTotals.failures,
      directoryPhaseTimings = Vector(
        span(
          "directory cache: miss checkpoint planning",
          planningNanos,
          "misses" -> misses.size,
          "checkpointBatches" -> batches.size,
          "checkpointShardGroupCount" -> PluginDirectoryCache.CheckpointShardGroupCount
        ),
      ) ++ directoryTotals.spans(misses.size, parallelism) ++ Vector(
        span(
          "directory cache: miss record staging",
          directoryStagingNanos,
          "records" -> directoryStagedRecords,
          "entries" -> directoryStagedEntries,
          "dirtyShardObservations" -> directoryDirtyShardObservations
        ),
        directoryCheckpointTotals.span("directory cache: checkpoint flush")
      ),
      exemplarPhaseTimings = exemplarTotals.spans(ExemplarReadAttribution.ReusedDirectory,
        exemplarMissCount, interestingProperties.size, parallelism) ++ Vector(
        span(
          "exemplar cache: miss record staging",
          exemplarStagingNanos,
          "records" -> exemplarStagedRecords,
          "snapshots" -> exemplarStagedSnapshots,
          "dirtyShardObservations" -> exemplarDirtyShardObservations
        ),
        exemplarCheckpointTotals.span("exemplar cache: checkpoint flush")
      )
    )

  private def parseDirectoryMisses(
      misses: Vector[DirectoryMissTarget],
      completedBefore: Int,
      totalMisses: Int,
      interestingProperties: Set[Int],
      parallelism: Int,
      progress: String => Unit,
      cancelIfRequested: () => Unit
  ): Vector[(Int, Either[DirectoryParseFailure, ParsedDirectoryMiss])] =
    if misses.isEmpty then Vector.empty
    else if parallelism <= 1 || misses.size <= 1 then
      misses.zipWithIndex.map { case (miss, index) =>
        cancelIfRequested()
        val parsed = miss.ordinal -> parseDirectoryMiss(miss, interestingProperties)
        reportProgress(progress, "Parsing changed plugin package metadata", completedBefore + index + 1, totalMisses, "files")
        parsed
      }
    else
      ParallelTasks.mapOrderedWithProgress(misses, parallelism) { miss =>
        cancelIfRequested()
        miss.ordinal -> parseDirectoryMiss(miss, interestingProperties)
      } { case (done, _) =>
        reportProgress(progress, "Parsing changed plugin package metadata", completedBefore + done, totalMisses, "files")
      }

  private def parseDirectoryMiss(
      miss: DirectoryMissTarget,
      interestingProperties: Set[Int]
  ): Either[DirectoryParseFailure, ParsedDirectoryMiss] =
    val started = System.nanoTime()
    miss.exemplarLookup match
      case ExemplarLookup.Hit(snapshots) =>
        DbpfIndexReader.readIndexProfiled(miss.file.path) match
          case Right(profile) =>
            val packageIndex = DbpfPackageIndex(miss.file, profile.index)
            Right(
              ParsedDirectoryMiss(
                packageIndex = packageIndex,
                dbpfReadNanos = profile.dbpfReadNanos,
                directoryDecodeNanos = profile.directoryDecodeNanos,
                entryCount = profile.entryCount,
                totalNanos = System.nanoTime() - started,
                exemplar = DirectoryMissExemplar.CachedHit(snapshots)
              )
            )
          case Left(diagnostic) =>
            val elapsed = System.nanoTime() - started
            Left(DirectoryParseFailure(diagnostic, dbpfReadNanos = elapsed, totalNanos = elapsed))
      case ExemplarLookup.Miss =>
        parseDirectoryAndExemplars(miss.file, interestingProperties, cacheMiss = ExemplarCacheMiss.Missing, started)
      case ExemplarLookup.StaleOrUnreadable =>
        parseDirectoryAndExemplars(miss.file, interestingProperties, cacheMiss = ExemplarCacheMiss.StaleOrUnreadable, started)

  private def parseDirectoryAndExemplars(
      file: PluginFile,
      interestingProperties: Set[Int],
      cacheMiss: ExemplarCacheMiss,
      started: Long
  ): Either[DirectoryParseFailure, ParsedDirectoryMiss] =
    DbpfIndexReader.readPackageMetadataProfiled(file.path, file.sizeBytes, interestingProperties) match
      case Right(profile) =>
        val packageIndex = DbpfPackageIndex(file, profile.index)
        val exemplar = DirectoryMissExemplar.Decoded(PackageExemplarDecode.fromProfile(profile, cacheMiss))
        Right(
          ParsedDirectoryMiss(
            packageIndex = packageIndex,
            dbpfReadNanos = profile.dbpfReadNanos,
            directoryDecodeNanos = profile.directoryDecodeNanos,
            entryCount = profile.entryCount,
            totalNanos = System.nanoTime() - started,
            exemplar = exemplar
          )
        )
      case Left(diagnostic) =>
        val elapsed = System.nanoTime() - started
        Left(DirectoryParseFailure(diagnostic, dbpfReadNanos = elapsed, totalNanos = elapsed))

  private def parseStandaloneExemplarMissesWithCheckpoints(
      misses: Vector[(Int, DbpfPackageIndex)],
      packedCache: ShardedCacheSession[PluginExemplarMetadataCacheRecord],
      interestingProperties: Set[Int],
      parallelism: Int,
      progress: String => Unit,
      cancelIfRequested: () => Unit
  ): StandaloneExemplarMissResult =
    val packageSnapshots = Vector.newBuilder[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))]
    val diagnostics = Vector.newBuilder[ScanDiagnostic]
    val planningStarted = System.nanoTime()
    val batches =
      CacheCheckpointBatches.byShard(
        misses,
        item => PluginExemplarMetadataCacheStore.recordKey(item._2.file.path),
        item => item._1,
        PluginExemplarMetadataCache.CheckpointShardGroupCount
      )
    val planningNanos = System.nanoTime() - planningStarted
    val parseTotals = ExemplarParseTotalsAccumulator()
    var stagingNanos = 0L
    var stagedRecords = 0
    var stagedSnapshots = 0
    var dirtyShardObservations = 0
    val checkpoints = CacheCheckpointReporter(packedCache, progress, cancelIfRequested)
    var completedBefore = 0
    batches.foreach { batch =>
      cancelIfRequested()
      val parsed = parseStandaloneExemplarMisses(batch, completedBefore, misses.size, interestingProperties, parallelism, progress, cancelIfRequested)
      val stagingStarted = System.nanoTime()
      parsed.foreach {
        case (ordinal, Right(parsedMiss)) =>
          parseTotals.success(parsedMiss.metrics, parsedMiss.entryCount, parsedMiss.snapshots.size,
            parsedMiss.totalNanos, parsedMiss.failures.size)
          packageSnapshots += ordinal -> (parsedMiss.packageIndex -> parsedMiss.snapshots)
          diagnostics ++= parsedMiss.failures.map(_.diagnostic(parsedMiss.packageIndex.file.path))
          if parsedMiss.failures.isEmpty then
            stagedRecords += 1
            stagedSnapshots += parsedMiss.snapshots.size
            packedCache.put(
              PluginExemplarMetadataCacheStore.recordKey(parsedMiss.packageIndex.file.path),
              PluginExemplarMetadataCacheRecord.fromSnapshots(parsedMiss.packageIndex, parsedMiss.snapshots)
            )
        case (_, Left(failure)) =>
          parseTotals.failure(failure.dbpfReadNanos, failure.totalNanos)
          diagnostics += failure.diagnostic
      }
      dirtyShardObservations += packedCache.dirtyShardCount
      stagingNanos += System.nanoTime() - stagingStarted
      completedBefore += batch.size
      checkpoints.flush(s"Checkpointing plugin exemplar metadata cache: $completedBefore of ${misses.size} packages")
    }
    val checkpointTotals = checkpoints.snapshot
    val totals = parseTotals.snapshot
    StandaloneExemplarMissResult(
      packageSnapshots = packageSnapshots.result(),
      diagnostics = diagnostics.result(),
      parsedCount = totals.parsedPackages,
      checkpointBatches = batches.size,
      flushFailures = checkpointTotals.failures,
      phaseTimings = Vector(
        span(
          "exemplar cache: miss checkpoint planning",
          planningNanos,
          "misses" -> misses.size,
          "checkpointBatches" -> batches.size,
          "checkpointShardGroupCount" -> PluginExemplarMetadataCache.CheckpointShardGroupCount
        ),
      ) ++ totals.spans(ExemplarReadAttribution.Standalone, misses.size, interestingProperties.size, parallelism) ++ Vector(
        span(
          "exemplar cache: miss record staging",
          stagingNanos,
          "records" -> stagedRecords,
          "snapshots" -> stagedSnapshots,
          "dirtyShardObservations" -> dirtyShardObservations
        ),
        checkpointTotals.span("exemplar cache: checkpoint flush")
      )
    )

  private def parseStandaloneExemplarMisses(
      misses: Vector[(Int, DbpfPackageIndex)],
      completedBefore: Int,
      totalMisses: Int,
      interestingProperties: Set[Int],
      parallelism: Int,
      progress: String => Unit,
      cancelIfRequested: () => Unit
  ): Vector[(Int, Either[ExemplarParseFailure, ParsedStandaloneExemplarMiss])] =
    if misses.isEmpty then Vector.empty
    else if parallelism <= 1 || misses.size <= 1 then
      misses.zipWithIndex.map { case ((ordinal, packageIndex), index) =>
        cancelIfRequested()
        val parsed = ordinal -> parseStandaloneExemplarMiss(packageIndex, interestingProperties)
        reportProgress(progress, "Parsing changed plugin exemplar metadata", completedBefore + index + 1, totalMisses, "packages")
        parsed
      }
    else
      ParallelTasks.mapOrderedWithProgress(misses, parallelism) { case (ordinal, packageIndex) =>
        cancelIfRequested()
        ordinal -> parseStandaloneExemplarMiss(packageIndex, interestingProperties)
      } { case (done, _) =>
        reportProgress(progress, "Parsing changed plugin exemplar metadata", completedBefore + done, totalMisses, "packages")
      }

  private def parseStandaloneExemplarMiss(
      packageIndex: DbpfPackageIndex,
      interestingProperties: Set[Int]
  ): Either[ExemplarParseFailure, ParsedStandaloneExemplarMiss] =
    val started = System.nanoTime()
    DbpfIndexReader.readExemplarSnapshotsProfiled(packageIndex.file.path, interestingProperties) match
      case Right(profile) =>
        Right(
          ParsedStandaloneExemplarMiss(
            packageIndex = packageIndex,
            snapshots = profile.snapshots,
            metrics = ExemplarParseMetrics.fromStandaloneProfile(profile),
            entryCount = profile.entryCount,
            failures = profile.failures,
            totalNanos = System.nanoTime() - started
          )
        )
      case Left(diagnostic) =>
        val elapsed = System.nanoTime() - started
        Left(ExemplarParseFailure(diagnostic, dbpfReadNanos = elapsed, totalNanos = elapsed))

  private def loadFreshDirectory(
      file: PluginFile,
      key: String,
      packedCache: ShardedCacheSession[PluginDirectoryCacheRecord]
  ): DirectoryLookup =
    packedCache.get(key) match
      case Some(record) if record.isFreshFor(file) =>
        DirectoryLookup.Hit(record.toPackage(file))
      case Some(_) =>
        packedCache.remove(key)
        DirectoryLookup.StaleOrUnreadable
      case None if packedCache.isShardCorrupt(key) =>
        DirectoryLookup.StaleOrUnreadable
      case None =>
        DirectoryLookup.Miss

  private def loadFreshExemplar(
      file: PluginFile,
      key: String,
      packedCache: ShardedCacheSession[PluginExemplarMetadataCacheRecord]
  ): ExemplarLookup =
    packedCache.get(key) match
      case Some(record) if record.isFreshFor(file) =>
        ExemplarLookup.Hit(record.snapshots)
      case Some(_) =>
        packedCache.remove(key)
        ExemplarLookup.StaleOrUnreadable
      case None if packedCache.isShardCorrupt(key) =>
        ExemplarLookup.StaleOrUnreadable
      case None =>
        ExemplarLookup.Miss

  private def hasExemplarMetadata(packageIndex: DbpfPackageIndex): Boolean =
    packageIndex.hasKind(ResourceKind.Exemplar) || packageIndex.hasKind(ResourceKind.Cohort)

  private def reportProgress(progress: String => Unit, label: String, done: Int, total: Int, unit: String): Unit =
    if total == 0 then ()
    else
      val interval = math.max(1, total / 40)
      if done == total || done % interval == 0 then progress(s"$label: $done of $total $unit")

  private def span(label: String, elapsedNanos: Long, details: (String, Any)*): PerformanceSpan =
    PerformanceSpan(label, Duration.fromNanos(elapsedNanos), details.map { case (key, value) => key -> String.valueOf(value) }.toVector)

  private val dbpfLikeKinds: Set[PluginFileKind] =
    Set(PluginFileKind.Dat, PluginFileKind.Sc4Lot, PluginFileKind.Sc4Desc, PluginFileKind.Sc4Model)

  private final case class KeyedFile(file: PluginFile, key: String)
  private final case class DirectoryLookupResult(ordinal: Int, file: PluginFile, key: String, lookup: DirectoryLookup)
  private final case class DirectoryMissTarget(
      ordinal: Int,
      file: PluginFile,
      directoryKey: String,
      exemplarLookup: ExemplarLookup = ExemplarLookup.Miss
  )

  private sealed trait ExemplarTarget:
    def ordinal: Int
    def key: String
  private final case class ExemplarHitPackageTarget(ordinal: Int, packageIndex: DbpfPackageIndex, key: String) extends ExemplarTarget
  private final case class ExemplarMissFileTarget(ordinal: Int, file: PluginFile, key: String) extends ExemplarTarget
  private final case class ExemplarLookupResult(ordinal: Int, target: ExemplarTarget, lookup: ExemplarLookup)

  private enum DirectoryLookup:
    case Hit(index: DbpfPackageIndex)
    case Miss
    case StaleOrUnreadable

  private enum ExemplarLookup:
    case Hit(snapshots: Vector[ExemplarPropertySnapshot])
    case Miss
    case StaleOrUnreadable

  private enum DirectoryMissExemplar:
    case CachedHit(snapshots: Vector[ExemplarPropertySnapshot])
    case Decoded(result: PackageExemplarDecode)

  private final case class ParsedDirectoryMiss(
      packageIndex: DbpfPackageIndex,
      dbpfReadNanos: Long,
      directoryDecodeNanos: Long,
      entryCount: Int,
      totalNanos: Long,
      exemplar: DirectoryMissExemplar
  )
  private final case class DirectoryParseFailure(diagnostic: ScanDiagnostic, dbpfReadNanos: Long, totalNanos: Long)
  private final case class ParsedDirectoryExemplarMiss(
      ordinal: Int,
      packageIndex: DbpfPackageIndex,
      snapshots: Vector[ExemplarPropertySnapshot]
  )
  private final case class CombinedDirectoryMissResult(
      directoryPackages: Vector[(Int, DbpfPackageIndex)],
      directoryDiagnostics: Vector[ScanDiagnostic],
      exemplarDiagnostics: Vector[ScanDiagnostic],
      exemplarHits: Vector[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))],
      exemplarMisses: Vector[ParsedDirectoryExemplarMiss],
      directoryParsedCount: Int,
      directoryCheckpointBatches: Int,
      directoryFlushFailures: Int,
      exemplarEligibleFromDirectoryMisses: Int,
      exemplarMissCount: Int,
      exemplarStaleOrUnreadable: Int,
      exemplarDecodedFromDirectoryReadCount: Int,
      exemplarCheckpointFlushes: Int,
      exemplarFlushFailures: Int,
      directoryPhaseTimings: Vector[PerformanceSpan],
      exemplarPhaseTimings: Vector[PerformanceSpan]
  )

  private final case class ParsedStandaloneExemplarMiss(
      packageIndex: DbpfPackageIndex,
      snapshots: Vector[ExemplarPropertySnapshot],
      metrics: ExemplarParseMetrics,
      entryCount: Int,
      totalNanos: Long,
      failures: Vector[DbpfResourceReadFailure]
  )
  private final case class ExemplarParseFailure(diagnostic: ScanDiagnostic, dbpfReadNanos: Long, totalNanos: Long)
  private final case class StandaloneExemplarMissResult(
      packageSnapshots: Vector[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))],
      diagnostics: Vector[ScanDiagnostic],
      parsedCount: Int,
      checkpointBatches: Int,
      flushFailures: Int,
      phaseTimings: Vector[PerformanceSpan]
  )
end PluginPackageMetadataCacheRefresh
