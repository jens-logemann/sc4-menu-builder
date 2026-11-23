package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot, DbpfResourceReadFailure}
import ch.jevans.sc4menu.menu.{FloraCycleIndex, SubmenuPackageDiscovery, VanillaMenuEntryIndexer}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, ScanDiagnostic}
import ch.jevans.sc4menu.util.{ParallelTasks, Parallelism}

import java.io.{DataInputStream, DataOutputStream, IOException}
import java.nio.file.{FileVisitResult, Files, Path, SimpleFileVisitor}
import java.nio.file.attribute.BasicFileAttributes
import java.security.MessageDigest
import scala.concurrent.duration.Duration
import scala.util.control.NonFatal

final case class PluginExemplarMetadataCacheStats(
    eligiblePackages: Int,
    cacheHits: Int,
    cacheMisses: Int,
    parsedPackages: Int,
    staleOrUnreadableRecords: Int,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty
):
  def hitRate: Double =
    if eligiblePackages == 0 then 0.0
    else cacheHits.toDouble / eligiblePackages.toDouble

final case class PluginExemplarMetadataCacheResult(
    packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
    diagnostics: Vector[ScanDiagnostic],
    stats: PluginExemplarMetadataCacheStats
)

final case class PluginExemplarMetadataCacheRecord(
    absolutePath: String,
    relativePath: String,
    kind: PluginFileKind,
    state: PluginFileState,
    sizeBytes: Long,
    modifiedMillis: Long,
    snapshots: Vector[ExemplarPropertySnapshot]
):
  def isFreshFor(file: PluginFile): Boolean =
    absolutePath == PluginExemplarMetadataCacheStore.absoluteKey(file.path) &&
      kind == file.kind &&
      state == file.state &&
      sizeBytes == file.sizeBytes &&
      modifiedMillis == file.modifiedMillis

object PluginExemplarMetadataCacheRecord:
  def fromSnapshots(
      packageIndex: DbpfPackageIndex,
      snapshots: Vector[ExemplarPropertySnapshot]
  ): PluginExemplarMetadataCacheRecord =
    val file = packageIndex.file
    PluginExemplarMetadataCacheRecord(
      absolutePath = PluginExemplarMetadataCacheStore.absoluteKey(file.path),
      relativePath = file.relativePath.toString,
      kind = file.kind,
      state = file.state,
      sizeBytes = file.sizeBytes,
      modifiedMillis = file.modifiedMillis,
      snapshots = snapshots
    )

final class PluginExemplarMetadataCache(
    val cacheRoot: Path = PluginExemplarMetadataCache.DefaultCacheRoot,
    parallelism: Int = PluginExemplarMetadataCache.defaultParallelism,
    val interestingProperties: Set[Int] = PluginExemplarMetadataCache.DefaultInterestingProperties
):
  def obsoletePaths: Vector[Path] =
    Vector(PluginExemplarMetadataCache.obsoletePerPackageRootFor(cacheRoot))

  def clear(): Unit =
    ShardedCacheStore.deleteTree(cacheRoot)
    val obsolete = PluginExemplarMetadataCache.obsoletePerPackageRootFor(cacheRoot)
    if obsolete != cacheRoot then PluginExemplarMetadataCacheStore.deleteTree(obsolete)

  def refresh(
      packages: Vector[DbpfPackageIndex],
      progress: String => Unit = _ => ()
  ): PluginExemplarMetadataCacheResult =
    val phases = PerformanceSpanRecorder()
    val candidates =
      phases.timeWith("exemplar cache: candidate filter") {
        packages.filter(packageIndex =>
          packageIndex.hasKind(ResourceKind.Exemplar) || packageIndex.hasKind(ResourceKind.Cohort)
        )
      }(values => Vector("packages" -> packages.size, "candidates" -> values.size))
    val candidatesWithKeys =
      phases.timeWith("exemplar cache: cache key build") {
        candidates.map(packageIndex =>
          PluginExemplarMetadataCache.KeyedPackage(packageIndex, PluginExemplarMetadataCacheStore.recordKey(packageIndex.file.path))
        )
      }(values => Vector("keys" -> values.size, "shards" -> values.iterator.map(value => ShardedCacheStore.shardId(value.key)).toSet.size))
    val packedCache =
      phases.timeWith("exemplar cache: packed shard load") {
        ShardedCacheStore.open(
          root = cacheRoot,
          layerMagic = PluginExemplarMetadataCache.PackedMagic,
          version = PluginExemplarMetadataCache.PackedVersion,
          keys = candidatesWithKeys.map(_.key),
          codec = PluginExemplarMetadataCacheStore,
          progressLabel = "Loading exemplar metadata cache shards",
          progress = progress
        )
      }(session => Vector("loadedShards" -> session.loadedShardCount, "records" -> session.recordCount))

    progress(s"Checking plugin exemplar metadata cache: 0 of ${candidates.size} packages")
    val lookups =
      phases.timeWith("exemplar cache: freshness lookup") {
        ParallelTasks.mapOrderedWithProgress(candidatesWithKeys.zipWithIndex, parallelism) { case (keyed, ordinal) =>
          PluginExemplarMetadataCache.CacheLookupResult(
            ordinal,
            keyed.packageIndex,
            loadFresh(keyed.packageIndex, keyed.key, packedCache)
          )
        } { case (done, _) =>
          reportProgress(progress, "Checking plugin exemplar metadata cache", done, candidates.size, "packages")
        }
      } { values =>
        val hitCount = values.count(_.lookup.isInstanceOf[PluginExemplarMetadataCache.CacheLookup.Hit])
        Vector("lookups" -> values.size, "hits" -> hitCount, "missesOrStale" -> (values.size - hitCount))
      }

    val hits = Vector.newBuilder[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))]
    val misses = Vector.newBuilder[(Int, DbpfPackageIndex)]
    var staleOrUnreadable = 0
    phases.time("exemplar cache: partition lookup results") {
      lookups.foreach {
        case PluginExemplarMetadataCache.CacheLookupResult(
              ordinal,
              packageIndex,
              PluginExemplarMetadataCache.CacheLookup.Hit(snapshots)
            ) =>
          hits += ordinal -> (packageIndex -> snapshots)
        case PluginExemplarMetadataCache.CacheLookupResult(ordinal, packageIndex, PluginExemplarMetadataCache.CacheLookup.Miss) =>
          misses += ordinal -> packageIndex
        case PluginExemplarMetadataCache.CacheLookupResult(
              ordinal,
              packageIndex,
              PluginExemplarMetadataCache.CacheLookup.StaleOrUnreadable
            ) =>
          staleOrUnreadable += 1
          misses += ordinal -> packageIndex
      }
    }

    val hitVector = hits.result()
    val missVector = misses.result()
    progress(s"Parsing changed plugin exemplar metadata: 0 of ${missVector.size} packages")
    val parsed =
      phases.timeWith("exemplar cache: parse misses") {
        parseMissesWithCheckpoints(missVector, packedCache, progress)
      }(value =>
        Vector(
          "misses" -> missVector.size,
          "parsed" -> value.parsedCount,
          "checkpointBatches" -> value.checkpointBatches,
          "flushFailures" -> value.flushFailures
        )
      )
    phases.addSpans(parsed.phaseTimings)
    val packageSnapshots = Vector.newBuilder[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))]
    val diagnostics = Vector.newBuilder[ScanDiagnostic]

    phases.time("exemplar cache: assemble snapshots") {
      hitVector.foreach(packageSnapshots += _)
      parsed.packageSnapshots.foreach(packageSnapshots += _)
      parsed.diagnostics.foreach(diagnostics += _)
    }
    val flushed =
      phases.time("exemplar cache: flush dirty shards") {
        packedCache.flush()
      }
    if !flushed then progress("Packed plugin exemplar metadata cache write failed; continuing without persistent update")

    val orderedSnapshots =
      phases.timeWith("exemplar cache: order snapshots") {
        packageSnapshots.result().sortBy(_._1).map(_._2)
      }(values => Vector("packages" -> values.size, "snapshots" -> values.map(_._2.size).sum))

    PluginExemplarMetadataCacheResult(
      packageSnapshots = orderedSnapshots,
      diagnostics = diagnostics.result(),
      stats = PluginExemplarMetadataCacheStats(
        eligiblePackages = candidates.size,
        cacheHits = hitVector.size,
        cacheMisses = missVector.size,
        parsedPackages = parsed.parsedCount,
        staleOrUnreadableRecords = staleOrUnreadable,
        phaseTimings = phases.result
      )
    )

  private def loadFresh(
      packageIndex: DbpfPackageIndex,
      key: String,
      packedCache: ShardedCacheSession[PluginExemplarMetadataCacheRecord]
  ): PluginExemplarMetadataCache.CacheLookup =
    packedCache.get(key) match
      case Some(record) if record.isFreshFor(packageIndex.file) =>
        PluginExemplarMetadataCache.CacheLookup.Hit(record.snapshots)
      case Some(_) =>
        packedCache.remove(key)
        PluginExemplarMetadataCache.CacheLookup.StaleOrUnreadable
      case None if packedCache.isShardCorrupt(key) =>
        PluginExemplarMetadataCache.CacheLookup.StaleOrUnreadable
      case None =>
        PluginExemplarMetadataCache.CacheLookup.Miss

  private def parseMissesWithCheckpoints(
      misses: Vector[(Int, DbpfPackageIndex)],
      packedCache: ShardedCacheSession[PluginExemplarMetadataCacheRecord],
      progress: String => Unit
  ): PluginExemplarMetadataCache.MissProcessingResult =
    val packageSnapshots = Vector.newBuilder[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))]
    val diagnostics = Vector.newBuilder[ScanDiagnostic]
    var parsedCount = 0
    var flushFailures = 0
    val planningStarted = System.nanoTime()
    val batches =
      CacheCheckpointBatches.byShard(
        misses,
        item => PluginExemplarMetadataCacheStore.recordKey(item._2.file.path),
        item => item._1,
        PluginExemplarMetadataCache.CheckpointShardGroupCount
      )
    val planningNanos = System.nanoTime() - planningStarted
    var dbpfReadNanos = 0L
    var exemplarDecodeNanos = 0L
    var exemplarContentDecodeNanos = 0L
    var exemplarPropertyExtractNanos = 0L
    var fastParserSnapshots = 0
    var scdbpfFallbackSnapshots = 0
    var fastParserFallbackReasons = Map.empty[String, Int]
    var parsedTaskNanos = 0L
    var decodedEntries = 0
    var candidateEntries = 0
    var snapshotCount = 0
    var diagnosticCount = 0
    var stagingNanos = 0L
    var stagedRecords = 0
    var stagedSnapshots = 0
    var stagingDirtyShardObservations = 0
    var checkpointFlushNanos = 0L
    var checkpointFlushes = 0
    var checkpointDirtyShards = 0
    var completedBefore = 0
    batches.foreach { batch =>
      val parsed = parseMisses(batch, completedBefore, misses.size, progress)
      val stagingStarted = System.nanoTime()
      parsed.foreach {
        case (ordinal, Right(parsedMiss)) =>
          dbpfReadNanos += parsedMiss.dbpfReadNanos
          exemplarDecodeNanos += parsedMiss.exemplarDecodeNanos
          exemplarContentDecodeNanos += parsedMiss.exemplarContentDecodeNanos
          exemplarPropertyExtractNanos += parsedMiss.exemplarPropertyExtractNanos
          fastParserSnapshots += parsedMiss.fastParserSnapshots
          scdbpfFallbackSnapshots += parsedMiss.scdbpfFallbackSnapshots
          fastParserFallbackReasons = ExemplarParseTimingDetails.merge(fastParserFallbackReasons, parsedMiss.fastParserFallbackReasons)
          parsedTaskNanos += parsedMiss.totalNanos
          decodedEntries += parsedMiss.entryCount
          candidateEntries += parsedMiss.candidateCount
          snapshotCount += parsedMiss.snapshots.size
          packageSnapshots += ordinal -> (parsedMiss.packageIndex -> parsedMiss.snapshots)
          parsedCount += 1
          diagnosticCount += parsedMiss.failures.size
          diagnostics ++= parsedMiss.failures.map(_.diagnostic(parsedMiss.packageIndex.file.path))
          if parsedMiss.failures.isEmpty then
            stagedRecords += 1
            stagedSnapshots += parsedMiss.snapshots.size
            save(parsedMiss.packageIndex, parsedMiss.snapshots, packedCache)
        case (_, Left(failure)) =>
          dbpfReadNanos += failure.dbpfReadNanos
          parsedTaskNanos += failure.totalNanos
          diagnosticCount += 1
          diagnostics += failure.diagnostic
      }
      stagingDirtyShardObservations += packedCache.dirtyShardCount
      stagingNanos += System.nanoTime() - stagingStarted
      completedBefore += batch.size
      if packedCache.dirtyShardCount > 0 then
        progress(s"Checkpointing plugin exemplar metadata cache: $completedBefore of ${misses.size} packages")
        val dirtyBeforeFlush = packedCache.dirtyShardCount
        val flushStarted = System.nanoTime()
        val flushed = packedCache.flush()
        checkpointFlushNanos += System.nanoTime() - flushStarted
        checkpointFlushes += 1
        checkpointDirtyShards += dirtyBeforeFlush
        if !flushed then flushFailures += 1
    }
    val phaseTimings =
      Vector(
        span(
          "exemplar cache: miss checkpoint planning",
          planningNanos,
          "misses" -> misses.size,
          "checkpointBatches" -> batches.size,
          "checkpointShardGroupCount" -> PluginExemplarMetadataCache.CheckpointShardGroupCount
        ),
        span(
          "exemplar cache: miss DBPF read task time",
          dbpfReadNanos,
          "packages" -> misses.size,
          "parsed" -> parsedCount,
          "diagnostics" -> diagnosticCount,
          "parallelism" -> parallelism,
          "taskTime" -> true
        ),
        span(
          "exemplar cache: miss exemplar decode task time",
          exemplarDecodeNanos,
          (
            Vector(
              "packages" -> parsedCount,
              "entries" -> decodedEntries,
              "candidateEntries" -> candidateEntries,
              "snapshots" -> snapshotCount,
              "fastParserSnapshots" -> fastParserSnapshots,
              "scdbpfFallbackSnapshots" -> scdbpfFallbackSnapshots,
              "interestingProperties" -> interestingProperties.size,
              "parallelism" -> parallelism,
              "taskTime" -> true,
              "totalParseTaskMs" -> Duration.fromNanos(parsedTaskNanos).toMillis
            ) ++ ExemplarParseTimingDetails.fallbackDetails(fastParserFallbackReasons)
          )*
        ),
        span(
          "exemplar cache: miss exemplar content conversion task time",
          exemplarContentDecodeNanos,
          "packages" -> parsedCount,
          "candidateEntries" -> candidateEntries,
          "snapshots" -> snapshotCount,
          "parallelism" -> parallelism,
          "taskTime" -> true
        ),
        span(
          "exemplar cache: miss exemplar property extraction task time",
          exemplarPropertyExtractNanos,
          "packages" -> parsedCount,
          "snapshots" -> snapshotCount,
          "interestingProperties" -> interestingProperties.size,
          "parallelism" -> parallelism,
          "taskTime" -> true
        ),
        span(
          "exemplar cache: miss record staging",
          stagingNanos,
          "records" -> stagedRecords,
          "snapshots" -> stagedSnapshots,
          "dirtyShardObservations" -> stagingDirtyShardObservations
        ),
        span(
          "exemplar cache: checkpoint flush",
          checkpointFlushNanos,
          "flushes" -> checkpointFlushes,
          "dirtyShards" -> checkpointDirtyShards,
          "status" -> (if flushFailures == 0 then "ok" else "failed"),
          "flushFailures" -> flushFailures
        )
      )
    PluginExemplarMetadataCache.MissProcessingResult(
      packageSnapshots.result(),
      diagnostics.result(),
      parsedCount,
      batches.size,
      flushFailures,
      phaseTimings
    )

  private def parseMisses(
      misses: Vector[(Int, DbpfPackageIndex)],
      completedBefore: Int,
      totalMisses: Int,
      progress: String => Unit
  ): Vector[(Int, Either[PluginExemplarMetadataCache.ParseFailure, PluginExemplarMetadataCache.ParsedMiss])] =
    if misses.isEmpty then Vector.empty
    else if parallelism <= 1 || misses.size <= 1 then
      misses.zipWithIndex.map { case ((ordinal, packageIndex), index) =>
        val parsed = ordinal -> parseOne(packageIndex)
        reportProgress(progress, "Parsing changed plugin exemplar metadata", completedBefore + index + 1, totalMisses, "packages")
        parsed
      }
    else
      ParallelTasks.mapOrderedWithProgress(misses, parallelism) { case (ordinal, packageIndex) =>
        ordinal -> parseOne(packageIndex)
      } { case (done, _) =>
        reportProgress(progress, "Parsing changed plugin exemplar metadata", completedBefore + done, totalMisses, "packages")
      }

  private def parseOne(packageIndex: DbpfPackageIndex): Either[PluginExemplarMetadataCache.ParseFailure, PluginExemplarMetadataCache.ParsedMiss] =
    val started = System.nanoTime()
    DbpfIndexReader.readExemplarSnapshotsProfiled(packageIndex.file.path, interestingProperties) match
      case Right(profile) =>
        Right(
          PluginExemplarMetadataCache.ParsedMiss(
            packageIndex,
            profile.snapshots,
            profile.dbpfReadNanos,
            profile.exemplarDecodeNanos,
            profile.exemplarContentDecodeNanos,
            profile.exemplarPropertyExtractNanos,
            profile.fastParserSnapshots,
            profile.scdbpfFallbackSnapshots,
            profile.fastParserFallbackReasons,
            profile.entryCount,
            profile.candidateCount,
            System.nanoTime() - started,
            profile.failures
          )
        )
      case Left(diagnostic) =>
        val elapsed = System.nanoTime() - started
        Left(PluginExemplarMetadataCache.ParseFailure(diagnostic, dbpfReadNanos = elapsed, totalNanos = elapsed))

  private def save(
      packageIndex: DbpfPackageIndex,
      snapshots: Vector[ExemplarPropertySnapshot],
      packedCache: ShardedCacheSession[PluginExemplarMetadataCacheRecord]
  ): Unit =
    packedCache.put(
      PluginExemplarMetadataCacheStore.recordKey(packageIndex.file.path),
      PluginExemplarMetadataCacheRecord.fromSnapshots(packageIndex, snapshots)
    )

  private def reportProgress(progress: String => Unit, label: String, done: Int, total: Int, unit: String): Unit =
    if total == 0 then ()
    else
      val interval = math.max(1, total / 40)
      if done == total || done % interval == 0 then progress(s"$label: $done of $total $unit")

  private def span(label: String, elapsedNanos: Long, details: (String, Any)*): PerformanceSpan =
    PerformanceSpan(label, Duration.fromNanos(elapsedNanos), details.map { case (key, value) => key -> String.valueOf(value) }.toVector)

object PluginExemplarMetadataCache:
  val DefaultCacheRoot: Path =
    AppPaths.cacheDirectory.resolve("plugin-exemplars-packed-v1")

  val ObsoletePerPackageCacheRoot: Path =
    AppPaths.cacheDirectory.resolve("plugin-exemplars-v1")

  private[cache] def obsoletePerPackageRootFor(cacheRoot: Path): Path =
    cacheRoot.resolveSibling(ObsoletePerPackageCacheRoot.getFileName)

  private[cache] val PackedMagic = "SC4MBEXMPACK"
  private[cache] val PackedVersion = 5
  private[cache] val CheckpointShardGroupCount = 16

  val defaultParallelism: Int =
    Parallelism.defaultDbpfParallelism

  val DefaultInterestingProperties: Set[Int] =
    VanillaMenuEntryIndexer.InterestingProperties ++ SubmenuPackageDiscovery.InterestingProperties ++ FloraCycleIndex.InterestingProperties

  private[cache] enum CacheLookup:
    case Hit(snapshots: Vector[ExemplarPropertySnapshot])
    case Miss
    case StaleOrUnreadable

  private[cache] final case class CacheLookupResult(
      ordinal: Int,
      packageIndex: DbpfPackageIndex,
      lookup: CacheLookup
  )

  private[cache] final case class KeyedPackage(packageIndex: DbpfPackageIndex, key: String)

  private[cache] final case class MissProcessingResult(
      packageSnapshots: Vector[(Int, (DbpfPackageIndex, Vector[ExemplarPropertySnapshot]))],
      diagnostics: Vector[ScanDiagnostic],
      parsedCount: Int,
      checkpointBatches: Int,
      flushFailures: Int,
      phaseTimings: Vector[PerformanceSpan]
  )

  private[cache] final case class ParsedMiss(
      packageIndex: DbpfPackageIndex,
      snapshots: Vector[ExemplarPropertySnapshot],
      dbpfReadNanos: Long,
      exemplarDecodeNanos: Long,
      exemplarContentDecodeNanos: Long,
      exemplarPropertyExtractNanos: Long,
      fastParserSnapshots: Int,
      scdbpfFallbackSnapshots: Int,
      fastParserFallbackReasons: Map[String, Int],
      entryCount: Int,
      candidateCount: Int,
      totalNanos: Long,
      failures: Vector[DbpfResourceReadFailure]
  )

  private[cache] final case class ParseFailure(
      diagnostic: ScanDiagnostic,
      dbpfReadNanos: Long,
      totalNanos: Long
  )

object PluginExemplarMetadataCacheStore extends ShardedCacheCodec[PluginExemplarMetadataCacheRecord]:
  private val Magic = "SC4MBEXM"
  private val Version = 10

  def read(path: Path): Either[String, PluginExemplarMetadataCacheRecord] =
    var input: DataInputStream = null
    try
      input = new DataInputStream(Files.newInputStream(path))
      Right(read(input))
    catch case NonFatal(error) => Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
    finally if input != null then input.close()

  override def read(input: DataInputStream): PluginExemplarMetadataCacheRecord =
    val magic = input.readUTF()
    val version = input.readInt()
    if magic != Magic then throw IOException(s"Unexpected cache magic: $magic")
    if version != Version then throw IOException(s"Unsupported cache version: $version")

    val absolutePath = input.readUTF()
    val relativePath = input.readUTF()
    val kind = PluginFileKind.valueOf(input.readUTF())
    val state = PluginFileState.valueOf(input.readUTF())
    val sizeBytes = input.readLong()
    val modifiedMillis = input.readLong()
    val snapshotCount = input.readInt()
    val snapshots = (0 until snapshotCount).map(_ => readSnapshot(input)).toVector
    PluginExemplarMetadataCacheRecord(
      absolutePath = absolutePath,
      relativePath = relativePath,
      kind = kind,
      state = state,
      sizeBytes = sizeBytes,
      modifiedMillis = modifiedMillis,
      snapshots = snapshots
    )

  def write(path: Path, record: PluginExemplarMetadataCacheRecord): Unit =
    Option(path.getParent).foreach(Files.createDirectories(_))
    var output: DataOutputStream = null
    try
      output = new DataOutputStream(Files.newOutputStream(path))
      write(output, record)
    finally if output != null then output.close()

  override def write(output: DataOutputStream, record: PluginExemplarMetadataCacheRecord): Unit =
    output.writeUTF(Magic)
    output.writeInt(Version)
    output.writeUTF(record.absolutePath)
    output.writeUTF(record.relativePath)
    output.writeUTF(record.kind.toString)
    output.writeUTF(record.state.toString)
    output.writeLong(record.sizeBytes)
    output.writeLong(record.modifiedMillis)
    output.writeInt(record.snapshots.size)
    record.snapshots.foreach(writeSnapshot(output, _))

  def deleteIfExists(path: Path): Unit =
    try Files.deleteIfExists(path)
    catch case NonFatal(_) => ()

  def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      Files.walkFileTree(
        root,
        new SimpleFileVisitor[Path]:
          override def visitFile(path: Path, attrs: BasicFileAttributes): FileVisitResult =
            deleteIfExists(path)
            FileVisitResult.CONTINUE

          override def postVisitDirectory(path: Path, error: java.io.IOException): FileVisitResult =
            deleteIfExists(path)
            FileVisitResult.CONTINUE
      )

  def recordKey(path: Path): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheSemanticVersions.updateDigest(md, "plugin-exemplar-metadata", Vector(CacheSemanticVersions.ExemplarSnapshotProperties))
    md.update(absoluteKey(path).getBytes(java.nio.charset.StandardCharsets.UTF_8))
    val digest = md.digest()
    digest.map(byte => f"${byte & 0xff}%02x").mkString

  def absoluteKey(path: Path): String =
    path.toAbsolutePath.normalize().toString

  private def readSnapshot(input: DataInputStream): ExemplarPropertySnapshot =
    val entryTgi = readTgi(input)
    val entryOrdinal = input.readInt()
    val isCohort = input.readBoolean()
    val parent = readTgi(input)
    val propertyCount = input.readInt()
    val properties =
      (0 until propertyCount).map { _ =>
        val propertyId = input.readInt()
        propertyId -> readPropertyValue(input)
      }.toMap
    ExemplarPropertySnapshot(entryTgi, isCohort, parent, properties, entryOrdinal)

  private def writeSnapshot(output: DataOutputStream, snapshot: ExemplarPropertySnapshot): Unit =
    writeTgi(output, snapshot.entryTgi)
    output.writeInt(snapshot.entryOrdinal)
    output.writeBoolean(snapshot.isCohort)
    writeTgi(output, snapshot.parent)
    val properties = snapshot.properties.toVector.sortBy(_._1)
    output.writeInt(properties.size)
    properties.foreach { case (propertyId, value) =>
      output.writeInt(propertyId)
      writePropertyValue(output, value)
    }

  private def readTgi(input: DataInputStream): TgiKey =
    TgiKey(input.readInt(), input.readInt(), input.readInt())

  private def writeTgi(output: DataOutputStream, tgi: TgiKey): Unit =
    output.writeInt(tgi.tid)
    output.writeInt(tgi.gid)
    output.writeInt(tgi.iid)

  private def readPropertyValue(input: DataInputStream): DbpfPropertyValue =
    input.readByte() match
      case 0 => DbpfPropertyValue.Single(input.readUTF())
      case 1 =>
        val size = input.readInt()
        DbpfPropertyValue.Multi((0 until size).map(_ => input.readUTF()).toVector)
      case other => throw IllegalArgumentException(s"Unknown property cache value kind: $other")

  private def writePropertyValue(output: DataOutputStream, value: DbpfPropertyValue): Unit =
    value match
      case DbpfPropertyValue.Single(atom) =>
        output.writeByte(0)
        output.writeUTF(atom)
      case DbpfPropertyValue.Multi(values) =>
        output.writeByte(1)
        output.writeInt(values.size)
        values.foreach(output.writeUTF)
