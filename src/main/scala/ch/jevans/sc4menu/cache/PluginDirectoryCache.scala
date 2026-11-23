package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfIndexReader, DbpfPackageIndex, DbpfPackageIndexResult}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, PluginLoadOrder, ScanDiagnostic}
import ch.jevans.sc4menu.util.{ParallelTasks, Parallelism}

import java.io.{DataInputStream, DataOutputStream, IOException}
import java.nio.file.{FileVisitResult, Files, Path, SimpleFileVisitor}
import java.nio.file.attribute.BasicFileAttributes
import java.security.MessageDigest
import scala.concurrent.duration.Duration
import scala.util.control.NonFatal

final case class PluginDirectoryCacheStats(
    totalFiles: Int,
    eligibleFiles: Int,
    cacheHits: Int,
    cacheMisses: Int,
    parsedFiles: Int,
    staleOrUnreadableRecords: Int,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty
):
  def hitRate: Double =
    if eligibleFiles == 0 then 0.0
    else cacheHits.toDouble / eligibleFiles.toDouble

final case class PluginDirectoryCacheResult(
    index: DbpfPackageIndexResult,
    stats: PluginDirectoryCacheStats
)

final case class PluginDirectoryCacheRecord(
    absolutePath: String,
    relativePath: String,
    kind: PluginFileKind,
    state: PluginFileState,
    sizeBytes: Long,
    modifiedMillis: Long,
    entries: Vector[DbpfEntryRef]
):
  def isFreshFor(file: PluginFile): Boolean =
    absolutePath == PluginDirectoryCacheStore.absoluteKey(file.path) &&
      kind == file.kind &&
      state == file.state &&
      sizeBytes == file.sizeBytes &&
      modifiedMillis == file.modifiedMillis

  def toPackage(file: PluginFile): DbpfPackageIndex =
    DbpfPackageIndex(file, DbpfIndex(entries))

object PluginDirectoryCacheRecord:
  def fromPackage(packageIndex: DbpfPackageIndex): PluginDirectoryCacheRecord =
    val file = packageIndex.file
    PluginDirectoryCacheRecord(
      absolutePath = PluginDirectoryCacheStore.absoluteKey(file.path),
      relativePath = file.relativePath.toString,
      kind = file.kind,
      state = file.state,
      sizeBytes = file.sizeBytes,
      modifiedMillis = file.modifiedMillis,
      entries = packageIndex.index.entries
    )

final class PluginDirectoryCache(
    val cacheRoot: Path = PluginDirectoryCache.DefaultCacheRoot,
    parallelism: Int = PluginDirectoryCache.defaultParallelism,
    progressSubject: String = "plugin"
):
  private val directoryLabel = s"$progressSubject DBPF directory"

  def obsoletePaths: Vector[Path] =
    Vector(PluginDirectoryCache.obsoletePerPackageRootFor(cacheRoot))

  def clear(): Unit =
    ShardedCacheStore.deleteTree(cacheRoot)
    val obsolete = PluginDirectoryCache.obsoletePerPackageRootFor(cacheRoot)
    if obsolete != cacheRoot then PluginDirectoryCacheStore.deleteTree(obsolete)

  def refresh(
      files: Vector[PluginFile],
      includeDisabled: Boolean,
      progress: String => Unit = _ => ()
  ): PluginDirectoryCacheResult =
    val orderedFiles = PluginLoadOrder.sortByPath(files)(_.relativePath)
    val phases = PerformanceSpanRecorder()
    val candidates =
      phases.timeWith("directory cache: candidate filter") {
        orderedFiles
          .filter(file => PluginDirectoryCache.dbpfLikeKinds.contains(file.kind))
          .filter(file => includeDisabled || file.state == PluginFileState.Enabled)
      }(values => Vector("files" -> orderedFiles.size, "candidates" -> values.size))
    val candidatesWithKeys =
      phases.timeWith("directory cache: cache key build") {
        candidates.map(file => PluginDirectoryCache.KeyedFile(file, PluginDirectoryCacheStore.recordKey(file.path)))
      }(values => Vector("keys" -> values.size, "shards" -> values.iterator.map(value => ShardedCacheStore.shardId(value.key)).toSet.size))

    val packedCache =
      phases.timeWith("directory cache: packed shard load") {
        ShardedCacheStore.open(
          root = cacheRoot,
          layerMagic = PluginDirectoryCache.PackedMagic,
          version = PluginDirectoryCache.PackedVersion,
          keys = candidatesWithKeys.map(_.key),
          codec = PluginDirectoryCacheStore,
          progressLabel = s"Loading $directoryLabel cache shards",
          progress = progress
        )
      }(session => Vector("loadedShards" -> session.loadedShardCount, "records" -> session.recordCount))

    progress(s"Checking $directoryLabel cache: 0 of ${candidates.size} files")
    val lookups =
      phases.timeWith("directory cache: freshness lookup") {
        ParallelTasks.mapOrderedWithProgress(candidatesWithKeys.zipWithIndex, parallelism) { case (keyed, ordinal) =>
          PluginDirectoryCache.CacheLookupResult(ordinal, keyed.file, loadFresh(keyed.file, keyed.key, packedCache))
        } { case (done, _) =>
          reportProgress(progress, s"Checking $directoryLabel cache", done, candidates.size, "files")
        }
      } { values =>
        val hitCount = values.count(_.lookup.isInstanceOf[PluginDirectoryCache.CacheLookup.Hit])
        Vector("lookups" -> values.size, "hits" -> hitCount, "missesOrStale" -> (values.size - hitCount))
      }

    val hits = Vector.newBuilder[(Int, DbpfPackageIndex)]
    val misses = Vector.newBuilder[(Int, PluginFile)]
    var staleOrUnreadable = 0
    phases.time("directory cache: partition lookup results") {
      lookups.foreach {
        case PluginDirectoryCache.CacheLookupResult(ordinal, _, PluginDirectoryCache.CacheLookup.Hit(index)) =>
          hits += ordinal -> index
        case PluginDirectoryCache.CacheLookupResult(ordinal, file, PluginDirectoryCache.CacheLookup.Miss) =>
          misses += ordinal -> file
        case PluginDirectoryCache.CacheLookupResult(ordinal, file, PluginDirectoryCache.CacheLookup.StaleOrUnreadable) =>
          staleOrUnreadable += 1
          misses += ordinal -> file
      }
    }

    val missVector = misses.result()
    val hitVector = hits.result()
    progress(s"Parsing changed $directoryLabel entries: 0 of ${missVector.size} files")
    val parsed =
      phases.timeWith("directory cache: parse misses") {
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
    val packages = Vector.newBuilder[(Int, DbpfPackageIndex)]
    val diagnostics = Vector.newBuilder[ScanDiagnostic]

    phases.time("directory cache: assemble packages") {
      hitVector.foreach(packages += _)
      parsed.packages.foreach(packages += _)
      parsed.diagnostics.foreach(diagnostics += _)
    }
    val flushed =
      phases.time("directory cache: flush dirty shards") {
        packedCache.flush()
      }
    if !flushed then progress("Packed plugin DBPF directory cache write failed; continuing without persistent update")

    val orderedPackages =
      phases.timeWith("directory cache: order packages") {
        packages.result().sortBy(_._1).map(_._2)
      }(values => Vector("packages" -> values.size))
    PluginDirectoryCacheResult(
      index = DbpfPackageIndexResult(orderedPackages, diagnostics.result()),
      stats = PluginDirectoryCacheStats(
        totalFiles = orderedFiles.size,
        eligibleFiles = candidates.size,
        cacheHits = hitVector.size,
        cacheMisses = missVector.size,
        parsedFiles = parsed.parsedCount,
        staleOrUnreadableRecords = staleOrUnreadable,
        phaseTimings = phases.result
      )
    )

  private def loadFresh(
      file: PluginFile,
      key: String,
      packedCache: ShardedCacheSession[PluginDirectoryCacheRecord]
  ): PluginDirectoryCache.CacheLookup =
    packedCache.get(key) match
      case Some(record) if record.isFreshFor(file) =>
        PluginDirectoryCache.CacheLookup.Hit(record.toPackage(file))
      case Some(_) =>
        packedCache.remove(key)
        PluginDirectoryCache.CacheLookup.StaleOrUnreadable
      case None if packedCache.isShardCorrupt(key) =>
        PluginDirectoryCache.CacheLookup.StaleOrUnreadable
      case None =>
        PluginDirectoryCache.CacheLookup.Miss

  private def parseMissesWithCheckpoints(
      misses: Vector[(Int, PluginFile)],
      packedCache: ShardedCacheSession[PluginDirectoryCacheRecord],
      progress: String => Unit
  ): PluginDirectoryCache.MissProcessingResult =
    val packages = Vector.newBuilder[(Int, DbpfPackageIndex)]
    val diagnostics = Vector.newBuilder[ScanDiagnostic]
    var parsedCount = 0
    var flushFailures = 0
    val planningStarted = System.nanoTime()
    val batches =
      CacheCheckpointBatches.byShard(
        misses,
        item => PluginDirectoryCacheStore.recordKey(item._2.path),
        item => item._1,
        PluginDirectoryCache.CheckpointShardGroupCount
      )
    val planningNanos = System.nanoTime() - planningStarted
    var dbpfReadNanos = 0L
    var directoryDecodeNanos = 0L
    var parsedTaskNanos = 0L
    var parsedEntries = 0
    var diagnosticCount = 0
    var stagingNanos = 0L
    var stagedRecords = 0
    var stagedEntries = 0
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
          directoryDecodeNanos += parsedMiss.directoryDecodeNanos
          parsedTaskNanos += parsedMiss.totalNanos
          parsedEntries += parsedMiss.entryCount
          packages += ordinal -> parsedMiss.packageIndex
          parsedCount += 1
          stagedRecords += 1
          stagedEntries += parsedMiss.entryCount
          save(parsedMiss.packageIndex, packedCache)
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
        progress(s"Checkpointing $directoryLabel cache: $completedBefore of ${misses.size} files")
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
          "directory cache: miss checkpoint planning",
          planningNanos,
          "misses" -> misses.size,
          "checkpointBatches" -> batches.size,
          "checkpointShardGroupCount" -> PluginDirectoryCache.CheckpointShardGroupCount
        ),
        span(
          "directory cache: miss DBPF read task time",
          dbpfReadNanos,
          "files" -> misses.size,
          "parsed" -> parsedCount,
          "diagnostics" -> diagnosticCount,
          "entries" -> parsedEntries,
          "parallelism" -> parallelism,
          "taskTime" -> true
        ),
        span(
          "directory cache: miss directory decode task time",
          directoryDecodeNanos,
          "files" -> parsedCount,
          "entries" -> parsedEntries,
          "parallelism" -> parallelism,
          "taskTime" -> true,
          "totalParseTaskMs" -> Duration.fromNanos(parsedTaskNanos).toMillis
        ),
        span(
          "directory cache: miss record staging",
          stagingNanos,
          "records" -> stagedRecords,
          "entries" -> stagedEntries,
          "dirtyShardObservations" -> stagingDirtyShardObservations
        ),
        span(
          "directory cache: checkpoint flush",
          checkpointFlushNanos,
          "flushes" -> checkpointFlushes,
          "dirtyShards" -> checkpointDirtyShards,
          "status" -> (if flushFailures == 0 then "ok" else "failed"),
          "flushFailures" -> flushFailures
        )
      )
    PluginDirectoryCache.MissProcessingResult(
      packages.result(),
      diagnostics.result(),
      parsedCount,
      batches.size,
      flushFailures,
      phaseTimings
    )

  private def parseMisses(
      misses: Vector[(Int, PluginFile)],
      completedBefore: Int,
      totalMisses: Int,
      progress: String => Unit
  ): Vector[(Int, Either[PluginDirectoryCache.ParseFailure, PluginDirectoryCache.ParsedMiss])] =
    if misses.isEmpty then Vector.empty
    else if parallelism <= 1 || misses.size <= 1 then
      misses.zipWithIndex.map { case ((ordinal, file), index) =>
        val parsed = ordinal -> parseOne(file)
        reportProgress(progress, s"Parsing changed $directoryLabel entries", completedBefore + index + 1, totalMisses, "files")
        parsed
      }
    else
      ParallelTasks.mapOrderedWithProgress(misses, parallelism) { case (ordinal, file) =>
        ordinal -> parseOne(file)
      } { case (done, _) =>
        reportProgress(progress, s"Parsing changed $directoryLabel entries", completedBefore + done, totalMisses, "files")
      }

  private def parseOne(file: PluginFile): Either[PluginDirectoryCache.ParseFailure, PluginDirectoryCache.ParsedMiss] =
    val started = System.nanoTime()
    DbpfIndexReader.readIndexProfiled(file.path) match
      case Right(profile) =>
        Right(
          PluginDirectoryCache.ParsedMiss(
            DbpfPackageIndex(file, profile.index),
            profile.dbpfReadNanos,
            profile.directoryDecodeNanos,
            profile.entryCount,
            System.nanoTime() - started
          )
        )
      case Left(diagnostic) =>
        val elapsed = System.nanoTime() - started
        Left(PluginDirectoryCache.ParseFailure(diagnostic, dbpfReadNanos = elapsed, totalNanos = elapsed))

  private def save(
      packageIndex: DbpfPackageIndex,
      packedCache: ShardedCacheSession[PluginDirectoryCacheRecord]
  ): Unit =
    packedCache.put(PluginDirectoryCacheStore.recordKey(packageIndex.file.path), PluginDirectoryCacheRecord.fromPackage(packageIndex))

  private def reportProgress(progress: String => Unit, label: String, done: Int, total: Int, unit: String): Unit =
    if total == 0 then ()
    else
      val interval = math.max(1, total / 40)
      if done == total || done % interval == 0 then progress(s"$label: $done of $total $unit")

  private def span(label: String, elapsedNanos: Long, details: (String, Any)*): PerformanceSpan =
    PerformanceSpan(label, Duration.fromNanos(elapsedNanos), details.map { case (key, value) => key -> String.valueOf(value) }.toVector)

object PluginDirectoryCache:
  val DefaultCacheRoot: Path =
    AppPaths.cacheDirectory.resolve("plugin-directory-packed-v1")

  val ObsoletePerPackageCacheRoot: Path =
    AppPaths.cacheDirectory.resolve("plugin-directory-v1")

  private[cache] def obsoletePerPackageRootFor(cacheRoot: Path): Path =
    cacheRoot.resolveSibling(ObsoletePerPackageCacheRoot.getFileName)

  private[cache] val PackedMagic = "SC4MBDIRPACK"
  private[cache] val PackedVersion = 1
  private[cache] val CheckpointShardGroupCount = 16

  val defaultParallelism: Int =
    Parallelism.defaultDbpfParallelism

  private[cache] final case class CacheLookupResult(
      ordinal: Int,
      file: PluginFile,
      lookup: CacheLookup
  )

  private[cache] final case class KeyedFile(file: PluginFile, key: String)

  private[cache] final case class MissProcessingResult(
      packages: Vector[(Int, DbpfPackageIndex)],
      diagnostics: Vector[ScanDiagnostic],
      parsedCount: Int,
      checkpointBatches: Int,
      flushFailures: Int,
      phaseTimings: Vector[PerformanceSpan]
  )

  private[cache] final case class ParsedMiss(
      packageIndex: DbpfPackageIndex,
      dbpfReadNanos: Long,
      directoryDecodeNanos: Long,
      entryCount: Int,
      totalNanos: Long
  )

  private[cache] final case class ParseFailure(
      diagnostic: ScanDiagnostic,
      dbpfReadNanos: Long,
      totalNanos: Long
  )

  private val dbpfLikeKinds: Set[PluginFileKind] =
    Set(PluginFileKind.Dat, PluginFileKind.Sc4Lot, PluginFileKind.Sc4Desc, PluginFileKind.Sc4Model)

  private[cache] enum CacheLookup:
    case Hit(index: DbpfPackageIndex)
    case Miss
    case StaleOrUnreadable

object PluginDirectoryCacheStore extends ShardedCacheCodec[PluginDirectoryCacheRecord]:
  private val Magic = "SC4MBDIR"
  private val Version = 1

  def read(path: Path): Either[String, PluginDirectoryCacheRecord] =
    var input: DataInputStream = null
    try
      input = new DataInputStream(Files.newInputStream(path))
      Right(read(input))
    catch case NonFatal(error) => Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
    finally if input != null then input.close()

  override def read(input: DataInputStream): PluginDirectoryCacheRecord =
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
    val entryCount = input.readInt()
    val entries =
      (0 until entryCount).map { _ =>
        DbpfEntryRef(
          TgiKey(input.readInt(), input.readInt(), input.readInt()),
          ResourceKind.valueOf(input.readUTF()),
          input.readUTF()
        )
      }.toVector
    PluginDirectoryCacheRecord(
      absolutePath = absolutePath,
      relativePath = relativePath,
      kind = kind,
      state = state,
      sizeBytes = sizeBytes,
      modifiedMillis = modifiedMillis,
      entries = entries
    )

  def write(path: Path, record: PluginDirectoryCacheRecord): Unit =
    Option(path.getParent).foreach(Files.createDirectories(_))
    var output: DataOutputStream = null
    try
      output = new DataOutputStream(Files.newOutputStream(path))
      write(output, record)
    finally if output != null then output.close()

  override def write(output: DataOutputStream, record: PluginDirectoryCacheRecord): Unit =
    output.writeUTF(Magic)
    output.writeInt(Version)
    output.writeUTF(record.absolutePath)
    output.writeUTF(record.relativePath)
    output.writeUTF(record.kind.toString)
    output.writeUTF(record.state.toString)
    output.writeLong(record.sizeBytes)
    output.writeLong(record.modifiedMillis)
    output.writeInt(record.entries.size)
    record.entries.foreach { entry =>
      output.writeInt(entry.tgi.tid)
      output.writeInt(entry.tgi.gid)
      output.writeInt(entry.tgi.iid)
      output.writeUTF(entry.kind.toString)
      output.writeUTF(entry.label)
    }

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
    val digest = MessageDigest.getInstance("SHA-256").digest(absoluteKey(path).getBytes(java.nio.charset.StandardCharsets.UTF_8))
    digest.map(byte => f"${byte & 0xff}%02x").mkString

  def absoluteKey(path: Path): String =
    path.toAbsolutePath.normalize().toString
