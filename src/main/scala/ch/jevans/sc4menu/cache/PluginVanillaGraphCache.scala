package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.{
  DbpfIndex,
  DbpfPackageIndex,
  DbpfPackageIndexResult,
  DbpfPropertyValue,
  ExemplarPropertySnapshot,
  TgiIndex,
  TgiIndexSource,
  TgiIndexSummary,
  TgiLookup,
  TgiOccurrence
}
import ch.jevans.sc4menu.dbpf.DbpfReadCompleteness
import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  CatalogLoadOrder,
  CatalogLotSize,
  EntryBlockedReason,
  FloraCycle,
  FloraCycleIndex,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuEntryIndex,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource
}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileState, ScanDiagnostic}

import java.io.{BufferedOutputStream, ByteArrayOutputStream, DataInputStream, DataOutputStream, EOFException, IOException}
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import scala.collection.mutable
import scala.concurrent.duration.Duration
import scala.util.control.NonFatal

enum PluginVanillaGraphCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt

final case class PluginVanillaGraph(
    pluginIndex: DbpfPackageIndexResult,
    pluginTgiIndexSource: TgiIndexSource,
    vanillaEntries: VanillaMenuEntryIndex,
    lotBindingIndex: CatalogLotBindingIndex,
    floraCycleIndex: FloraCycleIndex,
    nativeBuildingOrdering: NativeBuildingOrdering,
    nativeFloraOrdering: NativeFloraOrdering,
    diagnostics: Vector[ScanDiagnostic],
    displaySnapshotsByTgi: Map[TgiKey, ExemplarPropertySnapshot],
    displaySnapshotCoverage: DisplaySnapshotCoverage = DisplaySnapshotCoverage.All
)

final case class PluginVanillaGraphCacheLoad(
    status: PluginVanillaGraphCacheStatus,
    graph: Option[PluginVanillaGraph],
    message: Option[String],
    elapsed: Duration,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty
):
  def isHit: Boolean = status == PluginVanillaGraphCacheStatus.Hit

final class PluginVanillaGraphCache(val cachePath: Path = PluginVanillaGraphCache.DefaultPath):
  private val tgiSidecarPath: Path =
    PluginVanillaGraphCache.tgiSidecarPath(cachePath)
  private val displaySnapshotSidecarPath: Path =
    PluginVanillaGraphCache.displaySnapshotSidecarPath(cachePath)

  def obsoletePaths: Vector[Path] =
    PluginVanillaGraphCache.legacyPathsFor(cachePath)

  def load(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      coreFiles: Vector[PluginFile],
      localeFiles: Vector[PluginFile],
      displaySnapshotRequest: DisplaySnapshotRequest = DisplaySnapshotRequest.None
  ): PluginVanillaGraphCacheLoad =
    val started = System.nanoTime()
    GraphCachePublication.withOwnership(cachePath) {
      if !Files.exists(cachePath) then missing(started)
      else
        val expectedFingerprint =
          PluginVanillaGraphCache.fingerprint(pluginFiles, includeDisabled, coreFiles, localeFiles)
        try
          var input: DataInputStream = null
          try
            input = CacheBinaryCodecs.openFile(cachePath, PluginVanillaGraphCache.BufferSize)
            val magic = input.readUTF()
            val version = input.readInt()
            if magic != PluginVanillaGraphCache.Magic then corrupt(s"Unexpected plugin vanilla graph magic: $magic", started)
            else if version != PluginVanillaGraphCache.Version then corrupt(s"Unsupported plugin vanilla graph version: $version", started)
            else
              val storedFingerprint = CacheBinaryCodecs.readString(input)
              if storedFingerprint != expectedFingerprint then
                PluginVanillaGraphCacheLoad(
                  PluginVanillaGraphCacheStatus.Mismatch,
                  None,
                  Some("Plugin vanilla graph belongs to different plugin/core/locale file metadata"),
                  Duration.fromNanos(System.nanoTime() - started)
                )
              else
                PluginVanillaGraphCache.validateTgiSidecar(tgiSidecarPath, expectedFingerprint) match
                  case Left(message) => corrupt(message, started)
                  case Right(_) =>
                    val graphRead =
                      PluginVanillaGraphCache.readGraph(
                        input,
                        pluginFiles,
                        tgiSidecarPath,
                        displaySnapshotSidecarPath,
                        expectedFingerprint,
                        displaySnapshotRequest
                      )
                    PluginVanillaGraphCacheLoad(
                      PluginVanillaGraphCacheStatus.Hit,
                      Some(graphRead.graph),
                      None,
                      Duration.fromNanos(System.nanoTime() - started),
                      phaseTimings = graphRead.phaseTimings
                    )
          finally if input != null then input.close()
        catch
          case NonFatal(error) =>
            corrupt(Option(error.getMessage).getOrElse(error.getClass.getSimpleName), started)
    }

  def save(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      coreFiles: Vector[PluginFile],
      localeFiles: Vector[PluginFile],
      graph: PluginVanillaGraph
  ): Either[String, Boolean] =
    if !DbpfReadCompleteness.isComplete(graph.diagnostics) then return Right(false)
    val writeToken = CacheWriteFence.capture(cachePath)
    val staging = mutable.ArrayBuffer.empty[Path]
    def stage(destination: Path): Path =
      val absolute = destination.toAbsolutePath.normalize()
      val temp = Files.createTempFile(absolute.getParent, s"sc4-graph-${absolute.getFileName}-", ".tmp")
      staging += temp
      temp
    try
      Option(cachePath.getParent).foreach(Files.createDirectories(_))
      Option(tgiSidecarPath.getParent).foreach(Files.createDirectories(_))
      Option(displaySnapshotSidecarPath.getParent).foreach(Files.createDirectories(_))
      val temp = stage(cachePath)
      val sidecarTemp = stage(tgiSidecarPath)
      val displaySnapshotSidecarTemp = stage(displaySnapshotSidecarPath)
      val fingerprint = PluginVanillaGraphCache.fingerprint(pluginFiles, includeDisabled, coreFiles, localeFiles)
      PluginVanillaGraphCache.writeTgiSidecar(
        sidecarTemp,
        fingerprint,
        graph.pluginTgiIndexSource.materialize()
      )
      PluginVanillaGraphCache.writeDisplaySnapshotSidecar(displaySnapshotSidecarTemp, fingerprint, graph.displaySnapshotsByTgi)
      var output: DataOutputStream = null
      try
        output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(temp), PluginVanillaGraphCache.BufferSize))
        output.writeUTF(PluginVanillaGraphCache.Magic)
        output.writeInt(PluginVanillaGraphCache.Version)
        CacheBinaryCodecs.writeString(
          output,
          PluginVanillaGraphCache.fingerprint(pluginFiles, includeDisabled, coreFiles, localeFiles)
        )
        PluginVanillaGraphCache.writeGraph(output, graph)
      finally if output != null then output.close()
      val committed = GraphCachePublication.withOwnership(cachePath) {
        CacheWriteFence.commitIfCurrent(writeToken) {
          if !PluginVanillaGraphCache.materializeActiveTgiReaders(tgiSidecarPath) then
            throw IOException("Could not preserve an active plugin TGI cache reader before replacing its sidecar")
          // The main file is the commit marker. An interrupted replacement must
          // become a miss, even when old and new source fingerprints are equal.
          Files.deleteIfExists(cachePath)
          PluginVanillaGraphCache.moveIntoPlace(sidecarTemp, tgiSidecarPath)
          PluginVanillaGraphCache.moveIntoPlace(displaySnapshotSidecarTemp, displaySnapshotSidecarPath)
          PluginVanillaGraphCache.moveIntoPlace(temp, cachePath)
        }
      }
      if committed then Right(true)
      else Left("Cache write was invalidated by cache maintenance")
    catch
      case NonFatal(error) => Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
    finally staging.foreach(ShardedCacheStore.deleteIfExists)

  def clear(): Unit =
    GraphCachePublication.withOwnership(cachePath) {
      CacheWriteFence.invalidate(cachePath)
      val canDeleteTgiSidecar = PluginVanillaGraphCache.materializeActiveTgiReaders(tgiSidecarPath)
      ShardedCacheStore.deleteIfExists(cachePath)
      if canDeleteTgiSidecar then ShardedCacheStore.deleteIfExists(tgiSidecarPath)
      ShardedCacheStore.deleteIfExists(displaySnapshotSidecarPath)
      PluginVanillaGraphCache.legacyPathsFor(cachePath).foreach(ShardedCacheStore.deleteIfExists)
    }

  private def missing(started: Long): PluginVanillaGraphCacheLoad =
    PluginVanillaGraphCacheLoad(
      PluginVanillaGraphCacheStatus.Missing,
      None,
      None,
      Duration.fromNanos(System.nanoTime() - started)
    )

  private def corrupt(message: String, started: Long): PluginVanillaGraphCacheLoad =
    GraphCachePublication.withOwnership(cachePath) {
      CacheWriteFence.invalidate(cachePath)
      val canDeleteTgiSidecar = PluginVanillaGraphCache.materializeActiveTgiReaders(tgiSidecarPath)
      ShardedCacheStore.deleteIfExists(cachePath)
      if canDeleteTgiSidecar then ShardedCacheStore.deleteIfExists(tgiSidecarPath)
      ShardedCacheStore.deleteIfExists(displaySnapshotSidecarPath)
      PluginVanillaGraphCacheLoad(
        PluginVanillaGraphCacheStatus.Corrupt,
        None,
        Some(message),
        Duration.fromNanos(System.nanoTime() - started)
      )
    }

object PluginVanillaGraphCache:
  val Magic = "SC4MB_PLUGIN_VANILLA_GRAPH"
  val TgiSidecarMagic = "SC4MB_PLUGIN_VANILLA_GRAPH_TGI"
  val DisplaySnapshotSidecarMagic = "SC4MB_PLUGIN_VANILLA_GRAPH_DISPLAY_SNAPSHOTS"
  val Version = 16
  val DisplaySnapshotSidecarVersion = 1
  val RulesVersion = CacheSemanticVersions.VanillaPlacementRules.value
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v16.bin")
  val DefaultTgiSidecarPath: Path = AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v16.bin")
  val DefaultDisplaySnapshotSidecarPath: Path =
    AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v16.bin")
  private val LegacyPaths: Vector[Path] =
    Vector(
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v15.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v15.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v15.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v14.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v14.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v14.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v13.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v13.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v13.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v12.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v12.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v12.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v11.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v11.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v11.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v10.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v10.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v10.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v9.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v9.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v9.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v8.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v8.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v8.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v7.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v7.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-display-snapshots-v7.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v6.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v6.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v5.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v5.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v4.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-tgis-v4.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v3.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v2.bin"),
      AppPaths.cacheDirectory.resolve("plugin-vanilla-graph-v1.bin")
    )
  private[cache] val BufferSize = 1024 * 1024

  private final case class GraphReadResult(graph: PluginVanillaGraph, phaseTimings: Vector[PerformanceSpan])
  private final case class TgiIndexReadResult(index: TgiIndex, occurrenceCount: Long)
  private final case class DisplaySnapshotReadResult(
      snapshotsByTgi: Map[TgiKey, ExemplarPropertySnapshot],
      coverage: DisplaySnapshotCoverage,
      source: String,
      bucketCount: Int = 0,
      bucketsRead: Int = 0,
      payloadBytes: Long = 0L
  )
  private final case class BucketedDisplaySnapshotReadResult(
      snapshotsByTgi: Map[TgiKey, ExemplarPropertySnapshot],
      bucketCount: Int,
      bucketsRead: Int,
      payloadBytes: Long
  )
  private val TgiOccurrenceByteSize = 9
  private val TgiSidecarBucketCount = 65536
  private val DisplaySnapshotSidecarBucketCount = 65536
  private val activeTgiReaders = java.util.WeakHashMap[LazyGraphTgiIndexSource, java.lang.Boolean]()

  private def registerTgiReader(source: LazyGraphTgiIndexSource): Unit =
    activeTgiReaders.synchronized {
      activeTgiReaders.put(source, java.lang.Boolean.TRUE)
    }

  private def materializeActiveTgiReaders(sidecarPath: Path): Boolean =
    val readers =
      activeTgiReaders.synchronized {
        val iterator = activeTgiReaders.keySet().iterator()
        val result = Vector.newBuilder[LazyGraphTgiIndexSource]
        while iterator.hasNext do
          val reader = iterator.next()
          if reader.usesSidecar(sidecarPath) then result += reader
        result.result()
      }
    readers.forall { reader =>
      try
        reader.materialize()
        true
      catch case NonFatal(_) => false
    }

  private def moveIntoPlace(temp: Path, destination: Path): Unit =
    try Files.move(temp, destination, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
    catch case _: java.nio.file.AtomicMoveNotSupportedException =>
      Files.move(temp, destination, StandardCopyOption.REPLACE_EXISTING)

  private[sc4menu] def tgiSidecarPath(cachePath: Path): Path =
    if cachePath.getFileName != null && cachePath.getFileName.toString == DefaultPath.getFileName.toString then
      cachePath.resolveSibling(DefaultTgiSidecarPath.getFileName)
    else
      val fileName = Option(cachePath.getFileName).map(_.toString).getOrElse("plugin-vanilla-graph.bin")
      val sidecarName =
        if fileName.endsWith(".bin") then fileName.stripSuffix(".bin") + "-tgis.bin"
        else fileName + "-tgis.bin"
      cachePath.resolveSibling(sidecarName)

  private[sc4menu] def displaySnapshotSidecarPath(cachePath: Path): Path =
    if cachePath.getFileName != null && cachePath.getFileName.toString == DefaultPath.getFileName.toString then
      cachePath.resolveSibling(DefaultDisplaySnapshotSidecarPath.getFileName)
    else
      val fileName = Option(cachePath.getFileName).map(_.toString).getOrElse("plugin-vanilla-graph.bin")
      val sidecarName =
        if fileName.endsWith(".bin") then fileName.stripSuffix(".bin") + "-display-snapshots.bin"
        else fileName + "-display-snapshots.bin"
      cachePath.resolveSibling(sidecarName)

  private def legacyPathsFor(cachePath: Path): Vector[Path] =
    if cachePath.getFileName != null && cachePath.getFileName.toString == DefaultPath.getFileName.toString then
      LegacyPaths.map(path => cachePath.resolveSibling(path.getFileName))
    else Vector.empty

  def fingerprint(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      coreFiles: Vector[PluginFile],
      localeFiles: Vector[PluginFile]
  ): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheBinaryCodecs.updateDigest(md, Magic)
    CacheBinaryCodecs.updateDigest(md, Version.toString)
    CacheSemanticVersions.updateDigest(md, "plugin-vanilla-graph", CacheSemanticVersions.PluginVanillaGraphDependencies)
    CacheBinaryCodecs.updateDigest(md, includeDisabled.toString)
    CacheBinaryCodecs.updateDigest(md, "plugins")
    CacheBinaryCodecs.updateDigest(md, PluginMenuMetadataBundleCache.fingerprint(pluginFiles, includeDisabled))
    updateFileGroup(md, "core", coreFiles)
    updateFileGroup(md, "locale", localeFiles)
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private def readGraph(
      input: DataInputStream,
      pluginFiles: Vector[PluginFile],
      tgiSidecarPath: Path,
      displaySnapshotSidecarPath: Path,
      fingerprint: String,
      displaySnapshotRequest: DisplaySnapshotRequest
  ): GraphReadResult =
    val phases = PerformanceSpanRecorder()
    val filesByRelativePath = pluginFiles.map(file => file.relativePath.toString -> file).toMap
    readSectionHeader(input, "plugin-index")
    val pluginIndex =
      phases.timeWith("plugin vanilla graph: read plugin index") {
        readPluginIndex(input, filesByRelativePath)
      }(index => Vector("packages" -> index.packages.size, "diagnostics" -> index.diagnostics.size))
    readSectionHeader(input, "plugin-tgi-summary")
    val pluginTgiSummary =
      phases.timeWith("plugin vanilla graph: read TGI summary") {
        readTgiSummary(input)
      }(summary => Vector("uniqueTgis" -> summary.uniqueTgis, "occurrences" -> summary.occurrenceCount))
    val pluginTgiIndexSource =
      new LazyGraphTgiIndexSource(tgiSidecarPath, fingerprint, pluginIndex.packages, pluginTgiSummary)
    readSectionHeader(input, "vanilla-entries")
    val vanillaEntries =
      phases.timeWith("plugin vanilla graph: read vanilla entries") {
        readVanillaEntryIndex(input)
      }(index =>
        Vector(
          "entries" -> index.entries.size,
          "overwritten" -> index.overwrittenEntries.size,
          "blocked" -> index.blockedEntries.size,
          "diagnostics" -> index.diagnostics.size
        )
      )
    readSectionHeader(input, "lot-binding-index")
    val lotBindingIndex =
      phases.timeWith("plugin vanilla graph: read lot bindings") {
        readLotBindingIndex(input)
      }(index =>
        Vector(
          "lotBindings" -> index.buildingIidsByLotResourceKey.size,
          "lotSizes" -> index.lotSizesByLotResourceKey.size,
          "effectiveLotBindings" -> index.effectiveBuildingIidsByLotResourceKey.size,
          "invalidLots" -> index.invalidLotResourceKeys.size,
          "buildingLoadOrders" -> index.effectiveBuildingLoadOrderByTgi.size
        )
      )
    readSectionHeader(input, "flora-cycle-index")
    val floraCycleIndex =
      phases.timeWith("plugin vanilla graph: read flora cycles") {
        readFloraCycleIndex(input)
      }(index => Vector("cycles" -> index.cyclesByPrimary.size))
    readSectionHeader(input, "native-ordering")
    val nativeOrderings =
      phases.timeWith("plugin vanilla graph: read native ordering") {
        readNativeBuildingOrdering(input) -> readNativeFloraOrdering(input)
      } { case (building, flora) =>
        Vector("buildings" -> building.buildingCount, "buildingBuckets" -> building.bucketCount, "floraTargets" -> flora.orderByTarget.size)
      }
    val nativeBuildingOrdering = nativeOrderings._1
    val nativeFloraOrdering = nativeOrderings._2
    readSectionHeader(input, "diagnostics")
    val diagnostics =
      phases.timeWith("plugin vanilla graph: read diagnostics") {
        CacheBinaryCodecs.readDiagnostics(input)
      }(diagnostics => Vector("diagnostics" -> diagnostics.size))
    readSectionHeader(input, "display-snapshots")
    val displaySnapshotRead =
      phases.timeWith("plugin vanilla graph: read display snapshots") {
        readDisplaySnapshots(input, displaySnapshotRequest, displaySnapshotSidecarPath, fingerprint)
      }(result =>
        Vector(
          "request" -> displaySnapshotRequest.label,
          "requestedTargets" -> displaySnapshotRequest.targetCount,
          "coverage" -> result.coverage.label,
          "snapshots" -> result.snapshotsByTgi.size,
          "source" -> result.source,
          "bucketCount" -> result.bucketCount,
          "bucketsRead" -> result.bucketsRead,
          "payloadBytes" -> result.payloadBytes
        )
      )
    GraphReadResult(
      PluginVanillaGraph(
        pluginIndex = pluginIndex,
        pluginTgiIndexSource = pluginTgiIndexSource,
        vanillaEntries = vanillaEntries,
        lotBindingIndex = lotBindingIndex,
        floraCycleIndex = floraCycleIndex,
        nativeBuildingOrdering = nativeBuildingOrdering,
        nativeFloraOrdering = nativeFloraOrdering,
        diagnostics = diagnostics,
        displaySnapshotsByTgi = displaySnapshotRead.snapshotsByTgi,
        displaySnapshotCoverage = displaySnapshotRead.coverage
      ),
      phases.result
    )

  private[cache] def writeGraph(output: DataOutputStream, graph: PluginVanillaGraph): Unit =
    writeSectionHeader(output, "plugin-index")
    writePluginIndex(output, graph.pluginIndex)
    writeSectionHeader(output, "plugin-tgi-summary")
    writeTgiSummary(output, graph.pluginTgiIndexSource.summary)
    writeSectionHeader(output, "vanilla-entries")
    writeVanillaEntryIndex(output, graph.vanillaEntries)
    writeSectionHeader(output, "lot-binding-index")
    writeLotBindingIndex(output, graph.lotBindingIndex)
    writeSectionHeader(output, "flora-cycle-index")
    writeFloraCycleIndex(output, graph.floraCycleIndex)
    writeSectionHeader(output, "native-ordering")
    writeNativeBuildingOrdering(output, graph.nativeBuildingOrdering)
    writeNativeFloraOrdering(output, graph.nativeFloraOrdering)
    writeSectionHeader(output, "diagnostics")
    CacheBinaryCodecs.writeDiagnostics(output, graph.diagnostics)
    writeSectionHeader(output, "display-snapshots")
    writeDisplaySnapshots(output, graph.displaySnapshotsByTgi)

  private def updateFileGroup(md: MessageDigest, label: String, files: Vector[PluginFile]): Unit =
    CacheBinaryCodecs.updateDigest(md, label)
    CacheBinaryCodecs.updateDigest(md, files.size.toString)
    files.foreach { file =>
      CacheBinaryCodecs.updateDigest(md, file.path.toAbsolutePath.normalize().toString)
      CacheBinaryCodecs.updateDigest(md, file.relativePath.toString)
      CacheBinaryCodecs.updateDigest(md, file.kind.toString)
      CacheBinaryCodecs.updateDigest(md, file.state.toString)
      CacheBinaryCodecs.updateDigest(md, file.sizeBytes.toString)
      CacheBinaryCodecs.updateDigest(md, file.modifiedMillis.toString)
    }

  private def readPluginIndex(
      input: DataInputStream,
      filesByRelativePath: Map[String, PluginFile]
  ): DbpfPackageIndexResult =
    val packageCount = CacheBinaryCodecs.readCount(input, "plugin package count", 4)
    val packages = Iterator.fill(packageCount) {
      val relativePath = CacheBinaryCodecs.readString(input)
      val file =
        filesByRelativePath
          .get(relativePath)
          .getOrElse(throw IOException(s"Plugin vanilla graph referenced unknown package: $relativePath"))
      DbpfPackageIndex(file, DbpfIndex(Vector.empty))
    }
    DbpfPackageIndexResult(packages.toVector, CacheBinaryCodecs.readDiagnostics(input))

  private def writePluginIndex(output: DataOutputStream, index: DbpfPackageIndexResult): Unit =
    output.writeInt(index.packages.size)
    index.packages.foreach(packageIndex => CacheBinaryCodecs.writeString(output, packageIndex.file.relativePath.toString))
    CacheBinaryCodecs.writeDiagnostics(output, index.diagnostics)

  private def readTgiSummary(input: DataInputStream): TgiIndexSummary =
    TgiIndexSummary(
      uniqueTgis = CacheBinaryCodecs.readNonNegativeInt(input, "plugin vanilla graph unique TGI count"),
      occurrenceCount = input.readLong()
    )

  private def writeTgiSummary(output: DataOutputStream, summary: TgiIndexSummary): Unit =
    output.writeInt(summary.uniqueTgis)
    output.writeLong(summary.occurrenceCount)

  private def validateTgiSidecar(path: Path, expectedFingerprint: String): Either[String, Unit] =
    if !Files.exists(path) then Left(s"Plugin vanilla graph TGI sidecar is missing: $path")
    else
      try
        var input: DataInputStream = null
        try
          input = CacheBinaryCodecs.openFile(path, BufferSize)
          val bucketCount = readTgiSidecarHeader(input, expectedFingerprint)
          validateTgiSidecarBuckets(input, bucketCount)
          Right(())
        finally if input != null then input.close()
      catch
        case NonFatal(error) =>
          Left(s"Plugin vanilla graph TGI sidecar is unreadable: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")

  private def validateTgiSidecarBuckets(input: DataInputStream, bucketCount: Int): Unit =
    var bucketOrdinal = 0
    while bucketOrdinal < bucketCount do
      val payloadSize = CacheBinaryCodecs.readNonNegativeInt(input, s"plugin vanilla graph TGI bucket $bucketOrdinal payload size")
      skipFully(input, payloadSize)
      bucketOrdinal += 1
    if input.read() != -1 then
      throw IOException("Unexpected trailing data in plugin vanilla graph TGI sidecar")

  private def writeTgiSidecar(path: Path, fingerprint: String, index: TgiIndex): Unit =
    var output: DataOutputStream = null
    try
      output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(path), BufferSize))
      output.writeUTF(TgiSidecarMagic)
      output.writeInt(Version)
      CacheBinaryCodecs.writeString(output, fingerprint)
      output.writeInt(TgiSidecarBucketCount)
      writeBucketedTgiIndex(output, index)
    finally if output != null then output.close()

  private def writeDisplaySnapshotSidecar(
      path: Path,
      fingerprint: String,
      snapshots: Map[TgiKey, ExemplarPropertySnapshot]
  ): Unit =
    var output: DataOutputStream = null
    try
      output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(path), BufferSize))
      output.writeUTF(DisplaySnapshotSidecarMagic)
      output.writeInt(DisplaySnapshotSidecarVersion)
      CacheBinaryCodecs.writeString(output, fingerprint)
      output.writeInt(DisplaySnapshotSidecarBucketCount)
      writeBucketedDisplaySnapshots(output, snapshots)
    finally if output != null then output.close()

  private def readTgiSidecarHeader(input: DataInputStream, expectedFingerprint: String): Int =
    val magic = input.readUTF()
    val version = input.readInt()
    if magic != TgiSidecarMagic then throw IOException(s"Unexpected plugin vanilla graph TGI sidecar magic: $magic")
    if version != Version then throw IOException(s"Unsupported plugin vanilla graph TGI sidecar version: $version")
    val storedFingerprint = CacheBinaryCodecs.readString(input)
    if storedFingerprint != expectedFingerprint then
      throw IOException("Plugin vanilla graph TGI sidecar belongs to different plugin/core/locale file metadata")
    val bucketCount = CacheBinaryCodecs.readCount(input, "plugin vanilla graph TGI sidecar bucket count", 4)
    if bucketCount <= 0 then throw IOException(s"Invalid plugin vanilla graph TGI sidecar bucket count: $bucketCount")
    bucketCount

  private def readDisplaySnapshotSidecarHeader(input: DataInputStream, expectedFingerprint: String): Int =
    val magic = input.readUTF()
    val version = input.readInt()
    if magic != DisplaySnapshotSidecarMagic then throw IOException(s"Unexpected plugin vanilla graph display-snapshot sidecar magic: $magic")
    if version != DisplaySnapshotSidecarVersion then
      throw IOException(s"Unsupported plugin vanilla graph display-snapshot sidecar version: $version")
    val storedFingerprint = CacheBinaryCodecs.readString(input)
    if storedFingerprint != expectedFingerprint then
      throw IOException("Plugin vanilla graph display-snapshot sidecar belongs to different plugin/core/locale file metadata")
    val bucketCount = CacheBinaryCodecs.readCount(input, "plugin vanilla graph display-snapshot sidecar bucket count", 4)
    if bucketCount <= 0 then throw IOException(s"Invalid plugin vanilla graph display-snapshot sidecar bucket count: $bucketCount")
    bucketCount

  private def writeBucketedTgiIndex(output: DataOutputStream, index: TgiIndex): Unit =
    val buckets = Array.fill(TgiSidecarBucketCount)(Vector.newBuilder[(TgiKey, Vector[TgiOccurrence])])
    index.occurrencesByTgi.foreach { case (tgi, occurrences) =>
      buckets(bucketFor(tgi, TgiSidecarBucketCount)) += tgi -> occurrences
    }
    buckets.foreach { bucket =>
      val entries = bucket.result().sortBy { case (tgi, _) => tgiSortKey(tgi) }
      if entries.isEmpty then
        output.writeInt(Integer.BYTES)
        output.writeInt(0)
      else
        val bytes = ByteArrayOutputStream()
        val bucketOutput = DataOutputStream(bytes)
        bucketOutput.writeInt(entries.size)
        entries.foreach { case (tgi, occurrences) =>
          CacheBinaryCodecs.writeTgi(bucketOutput, tgi)
          val sorted = occurrences.sortBy(_.loadOrderKey)
          bucketOutput.writeInt(sorted.size)
          sorted.foreach { occurrence =>
            bucketOutput.writeInt(occurrence.packageOrdinal)
            bucketOutput.writeInt(occurrence.entryOrdinal)
            writeResourceKind(bucketOutput, occurrence.kind)
          }
        }
        bucketOutput.close()
        val payload = bytes.toByteArray
        output.writeInt(payload.length)
        output.write(payload)
    }

  private def writeBucketedDisplaySnapshots(output: DataOutputStream, snapshots: Map[TgiKey, ExemplarPropertySnapshot]): Unit =
    val buckets = Array.fill(DisplaySnapshotSidecarBucketCount)(Vector.newBuilder[(TgiKey, ExemplarPropertySnapshot)])
    snapshots.foreach { case (tgi, snapshot) =>
      buckets(bucketFor(tgi, DisplaySnapshotSidecarBucketCount)) += tgi -> snapshot
    }
    buckets.foreach { bucket =>
      val entries = bucket.result().sortBy { case (tgi, _) => tgiSortKey(tgi) }
      if entries.isEmpty then
        output.writeInt(Integer.BYTES)
        output.writeInt(0)
      else
        val bytes = ByteArrayOutputStream()
        val bucketOutput = DataOutputStream(bytes)
        bucketOutput.writeInt(entries.size)
        entries.foreach { case (tgi, snapshot) =>
          CacheBinaryCodecs.writeTgi(bucketOutput, tgi)
          CacheBinaryCodecs.writeSnapshot(bucketOutput, snapshot)
        }
        bucketOutput.close()
        val payload = bytes.toByteArray
        output.writeInt(payload.length)
        output.write(payload)
    }

  private def readSelectedTgiOccurrences(
      input: DataInputStream,
      packages: Vector[DbpfPackageIndex],
      requested: Set[TgiKey],
      bucketCount: Int
  ): Map[TgiKey, Vector[TgiOccurrence]] =
    val found = Map.newBuilder[TgiKey, Vector[TgiOccurrence]]
    val requestedByBucket =
      requested
        .groupBy(tgi => bucketFor(tgi, bucketCount))
        .view
        .mapValues(_.toVector.sortWith(compareTgiSortKey(_, _) < 0))
        .toMap
    var bucketOrdinal = 0
    while bucketOrdinal < bucketCount do
      val payloadSize = CacheBinaryCodecs.readNonNegativeInt(input, s"plugin vanilla graph TGI bucket $bucketOrdinal payload size")
      requestedByBucket.get(bucketOrdinal) match
        case Some(bucketTargets) =>
          val payload = readPayload(input, payloadSize)
          readSelectedTgiOccurrencesFromPayload(payload, packages, bucketTargets).foreach(found += _)
        case None =>
          skipFully(input, payloadSize)
      bucketOrdinal += 1
    found.result()

  private def readImageOccurrencesWithInstance(
      input: DataInputStream,
      packages: Vector[DbpfPackageIndex],
      normalizedPath: Path,
      instanceId: Int,
      bucketCount: Int
  ): Vector[TgiOccurrence] =
    val matches = Vector.newBuilder[TgiOccurrence]
    readTgiBuckets(input, bucketCount) { (_, payload) =>
      readImageOccurrencesWithInstanceFromPayload(payload, packages, normalizedPath, instanceId).foreach(matches += _)
    }
    matches.result().sortBy(_.loadOrderKey)

  private def readImageOccurrencesWithInstances(
      input: DataInputStream,
      packages: Vector[DbpfPackageIndex],
      requests: Set[(Path, Int)],
      bucketCount: Int
  ): Map[(Path, Int), Vector[TgiOccurrence]] =
    if requests.isEmpty then Map.empty
    else
      val normalizedRequests = requests.map { case (path, instanceId) => path.toAbsolutePath.normalize() -> instanceId }
      val instanceIds = normalizedRequests.iterator.map(_._2).toSet
      val matches = mutable.HashMap.empty[(Path, Int), mutable.Builder[TgiOccurrence, Vector[TgiOccurrence]]]
      readTgiBuckets(input, bucketCount) { (_, payload) =>
        readImageOccurrencesWithInstancesFromPayload(payload, packages, normalizedRequests, instanceIds, matches)
      }
      normalizedRequests.iterator
        .map { key =>
          val values = matches.get(key).map(_.result().sortBy(_.loadOrderKey)).getOrElse(Vector.empty)
          key -> values
        }
        .toMap

  private def readBucketedTgiIndexWithStats(
      input: DataInputStream,
      packages: Vector[DbpfPackageIndex],
      bucketCount: Int
  ): TgiIndexReadResult =
    val occurrencesByTgi = Map.newBuilder[TgiKey, Vector[TgiOccurrence]]
    var totalOccurrences = 0L
    readTgiBuckets(input, bucketCount) { (_, payload) =>
      val groupCount = CacheBinaryCodecs.readCount(payload, "plugin vanilla graph TGI bucket group count", 16)
      var groupOrdinal = 0
      while groupOrdinal < groupCount do
        val tgi = CacheBinaryCodecs.readTgi(payload)
        val occurrenceCount = CacheBinaryCodecs.readCount(payload, s"plugin vanilla graph TGI occurrence count for ${tgi.display}", 9)
        totalOccurrences += occurrenceCount
        occurrencesByTgi += tgi -> readTgiOccurrences(payload, packages, tgi, occurrenceCount)
        groupOrdinal += 1
    }
    TgiIndexReadResult(TgiIndex(occurrencesByTgi.result()), totalOccurrences)

  private def readSelectedTgiOccurrencesFromPayload(
      input: DataInputStream,
      packages: Vector[DbpfPackageIndex],
      requested: Vector[TgiKey]
  ): Map[TgiKey, Vector[TgiOccurrence]] =
    val groupCount = CacheBinaryCodecs.readCount(input, "plugin vanilla graph TGI bucket group count", 16)
    val found = Map.newBuilder[TgiKey, Vector[TgiOccurrence]]
    var requestedOrdinal = 0
    var groupOrdinal = 0
    while groupOrdinal < groupCount do
      if requestedOrdinal >= requested.size then
        skipFully(input, CacheBinaryCodecs.remainingBytes(input))
        groupOrdinal = groupCount
      else
        val tgi = CacheBinaryCodecs.readTgi(input)
        val occurrenceCount = CacheBinaryCodecs.readCount(input, s"plugin vanilla graph TGI occurrence count for ${tgi.display}", 9)
        while requestedOrdinal < requested.size && compareTgiSortKey(requested(requestedOrdinal), tgi) < 0 do
          requestedOrdinal += 1
        if requestedOrdinal < requested.size && requested(requestedOrdinal) == tgi then
          found += tgi -> readTgiOccurrences(input, packages, tgi, occurrenceCount)
          requestedOrdinal += 1
        else skipTgiOccurrences(input, occurrenceCount)
        groupOrdinal += 1
    found.result()

  private def readImageOccurrencesWithInstanceFromPayload(
      input: DataInputStream,
      packages: Vector[DbpfPackageIndex],
      normalizedPath: Path,
      instanceId: Int
  ): Vector[TgiOccurrence] =
    val groupCount = CacheBinaryCodecs.readCount(input, "plugin vanilla graph TGI bucket group count", 16)
    val matches = Vector.newBuilder[TgiOccurrence]
    var groupOrdinal = 0
    while groupOrdinal < groupCount do
      val tgi = CacheBinaryCodecs.readTgi(input)
      val occurrenceCount = CacheBinaryCodecs.readCount(input, s"plugin vanilla graph TGI occurrence count for ${tgi.display}", 9)
      if isImageTgi(tgi) && tgi.iid == instanceId then
        readTgiOccurrences(input, packages, tgi, occurrenceCount)
          .filter(occurrence => occurrence.file.path.toAbsolutePath.normalize() == normalizedPath)
          .foreach(matches += _)
      else skipTgiOccurrences(input, occurrenceCount)
      groupOrdinal += 1
    matches.result()

  private def readImageOccurrencesWithInstancesFromPayload(
      input: DataInputStream,
      packages: Vector[DbpfPackageIndex],
      requests: Set[(Path, Int)],
      instanceIds: Set[Int],
      matches: mutable.HashMap[(Path, Int), mutable.Builder[TgiOccurrence, Vector[TgiOccurrence]]]
  ): Unit =
    val groupCount = CacheBinaryCodecs.readCount(input, "plugin vanilla graph TGI bucket group count", 16)
    var groupOrdinal = 0
    while groupOrdinal < groupCount do
      val tgi = CacheBinaryCodecs.readTgi(input)
      val occurrenceCount = CacheBinaryCodecs.readCount(input, s"plugin vanilla graph TGI occurrence count for ${tgi.display}", 9)
      if isImageTgi(tgi) && instanceIds.contains(tgi.iid) then
        readTgiOccurrences(input, packages, tgi, occurrenceCount).foreach { occurrence =>
          val key = occurrence.file.path.toAbsolutePath.normalize() -> tgi.iid
          if requests.contains(key) then
            matches.getOrElseUpdate(key, Vector.newBuilder[TgiOccurrence]) += occurrence
        }
      else skipTgiOccurrences(input, occurrenceCount)
      groupOrdinal += 1

  private def readTgiBuckets(input: DataInputStream, bucketCount: Int)(consumePayload: (Int, DataInputStream) => Unit): Unit =
    var bucketOrdinal = 0
    while bucketOrdinal < bucketCount do
      val payloadSize = CacheBinaryCodecs.readNonNegativeInt(input, s"plugin vanilla graph TGI bucket $bucketOrdinal payload size")
      consumePayload(bucketOrdinal, readPayload(input, payloadSize))
      bucketOrdinal += 1

  private def readPayload(input: DataInputStream, payloadSize: Int): DataInputStream =
    CacheBinaryCodecs.payloadInput(CacheBinaryCodecs.readSizedBytes(input, payloadSize))

  private def readTgiOccurrences(
      input: DataInputStream,
      packages: Vector[DbpfPackageIndex],
      tgi: TgiKey,
      occurrenceCount: Int
  ): Vector[TgiOccurrence] =
    val builder = Vector.newBuilder[TgiOccurrence]
    var occurrenceOrdinal = 0
    while occurrenceOrdinal < occurrenceCount do
      builder += readTgiOccurrence(input, packages, tgi)
      occurrenceOrdinal += 1
    builder.result()

  private def skipTgiOccurrences(input: DataInputStream, occurrenceCount: Int): Unit =
    skipFully(input, occurrenceCount.toLong * TgiOccurrenceByteSize)

  private def skipFully(input: DataInputStream, byteCount: Long): Unit =
    CacheBinaryCodecs.requireRemaining(input, byteCount, "skip size")
    var remaining = byteCount
    while remaining > 0 do
      val skipped = input.skip(remaining)
      if skipped <= 0 then
        if input.read() == -1 then throw EOFException("Unexpected end of plugin vanilla graph TGI sidecar while skipping occurrences")
        remaining -= 1
      else remaining -= skipped

  private def readTgiOccurrence(input: DataInputStream, packages: Vector[DbpfPackageIndex], tgi: TgiKey): TgiOccurrence =
    val packageOrdinal = input.readInt()
    val entryOrdinal = input.readInt()
    if packageOrdinal < 0 || packageOrdinal >= packages.size then
      throw IOException(s"Plugin vanilla graph TGI occurrence references package ordinal $packageOrdinal outside 0..${packages.size - 1}")
    TgiOccurrence(
      tgi = tgi,
      kind = readResourceKind(input),
      file = packages(packageOrdinal).file,
      packageOrdinal = packageOrdinal,
      entryOrdinal = entryOrdinal
    )

  private final class LazyGraphTgiIndexSource(
      sidecarPath: Path,
      fingerprint: String,
      packages: Vector[DbpfPackageIndex],
      override val summary: TgiIndexSummary
  ) extends TgiIndexSource
      with TgiLookup:
    private val loadedOccurrences = mutable.HashMap.empty[TgiKey, Vector[TgiOccurrence]]
    private val loadedImageRequests = mutable.HashMap.empty[(Path, Int), Vector[TgiOccurrence]]
    private var fullIndex: Option[TgiIndex] = None

    def usesSidecar(path: Path): Boolean =
      sidecarPath.toAbsolutePath.normalize() == path.toAbsolutePath.normalize()

    override val lookup: TgiLookup =
      this

    override def hasImageOccurrenceIndex: Boolean =
      true

    // Registration happens only after the reader can be safely materialized.
    registerTgiReader(this)

    override def prefetch(tgis: Set[TgiKey]): Unit =
      if tgis.nonEmpty then synchronized {
        if fullIndex.isEmpty then
          val missing = tgis.filterNot(loadedOccurrences.contains)
          if missing.nonEmpty then
            val found = readFromSidecar((input, bucketCount) => readSelectedTgiOccurrences(input, packages, missing, bucketCount))
            missing.foreach(tgi => loadedOccurrences.update(tgi, found.getOrElse(tgi, Vector.empty)))
      }

    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      synchronized {
        fullIndex match
          case Some(index) => index.occurrences(tgi)
          case None =>
            if !loadedOccurrences.contains(tgi) then prefetch(Set(tgi))
            loadedOccurrences.getOrElse(tgi, Vector.empty)
      }

    override def occurrencesFor(tgis: Set[TgiKey]): Map[TgiKey, Vector[TgiOccurrence]] =
      synchronized {
        fullIndex match
          case Some(index) => index.occurrencesFor(tgis)
          case None =>
            prefetch(tgis)
            tgis.iterator.map(tgi => tgi -> loadedOccurrences.getOrElse(tgi, Vector.empty)).toMap
      }

    override def effectiveOccurrence(tgi: TgiKey): Option[TgiOccurrence] =
      occurrences(tgi).lastOption

    override def imageOccurrencesWithInstance(path: Path, instanceId: Int): Vector[TgiOccurrence] =
      val key = path.toAbsolutePath.normalize() -> instanceId
      synchronized {
        fullIndex match
          case Some(index) => index.imageOccurrencesWithInstance(path, instanceId)
          case None =>
            loadedImageRequests.getOrElseUpdate(
              key,
              readFromSidecar((input, bucketCount) =>
                readImageOccurrencesWithInstance(input, packages, key._1, instanceId, bucketCount)
              )
            )
      }

    override def imageOccurrencesWithInstances(requests: Set[(Path, Int)]): Map[(Path, Int), Vector[TgiOccurrence]] =
      val normalizedRequests = requests.map { case (path, instanceId) => path.toAbsolutePath.normalize() -> instanceId }
      synchronized {
        fullIndex match
          case Some(index) => index.imageOccurrencesWithInstances(normalizedRequests)
          case None =>
            val missing = normalizedRequests.filterNot(loadedImageRequests.contains)
            if missing.nonEmpty then
              val found = readFromSidecar((input, bucketCount) =>
                readImageOccurrencesWithInstances(input, packages, missing, bucketCount)
              )
              missing.foreach(key => loadedImageRequests.update(key, found.getOrElse(key, Vector.empty)))
            normalizedRequests.iterator
              .map(key => key -> loadedImageRequests.getOrElse(key, Vector.empty))
              .toMap
      }

    override def materialize(): TgiIndex =
      synchronized {
        fullIndex match
          case Some(index) => index
          case None =>
            val index = readFromSidecar((input, bucketCount) => readBucketedTgiIndexWithStats(input, packages, bucketCount).index)
            fullIndex = Some(index)
            loadedOccurrences.clear()
            loadedImageRequests.clear()
            index
      }

    private def readFromSidecar[A](body: (DataInputStream, Int) => A): A =
      var input: DataInputStream = null
      try
        input = CacheBinaryCodecs.openFile(sidecarPath, BufferSize)
        val bucketCount = readTgiSidecarHeader(input, fingerprint)
        body(input, bucketCount)
      finally if input != null then input.close()

  private def readVanillaEntryIndex(input: DataInputStream): VanillaMenuEntryIndex =
    VanillaMenuEntryIndex(
      entries = readVanillaEntries(input, "active vanilla entry count"),
      overwrittenEntries = readVanillaEntries(input, "overwritten vanilla entry count"),
      blockedEntries = readVanillaEntries(input, "blocked vanilla entry count"),
      diagnostics = CacheBinaryCodecs.readDiagnostics(input)
    )

  private def writeVanillaEntryIndex(output: DataOutputStream, index: VanillaMenuEntryIndex): Unit =
    writeVanillaEntries(output, index.entries)
    writeVanillaEntries(output, index.overwrittenEntries)
    writeVanillaEntries(output, index.blockedEntries)
    CacheBinaryCodecs.writeDiagnostics(output, index.diagnostics)

  private def readVanillaEntries(input: DataInputStream, label: String): Vector[VanillaMenuEntry] =
    val count = CacheBinaryCodecs.readCount(input, label, 4)
    Iterator.fill(count)(readVanillaEntry(input)).toVector

  private def writeVanillaEntries(output: DataOutputStream, entries: Vector[VanillaMenuEntry]): Unit =
    output.writeInt(entries.size)
    entries.foreach(writeVanillaEntry(output, _))

  private def readVanillaEntry(input: DataInputStream): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = CacheBinaryCodecs.readString(input),
      itemKind = PatchedItemKind.valueOf(input.readUTF()),
      placement = readPlacement(input),
      targetTgi = CacheBinaryCodecs.readTgi(input),
      sourcePath = Path.of(CacheBinaryCodecs.readString(input)),
      sourceFile = Path.of(CacheBinaryCodecs.readString(input)),
      sourceState = PluginFileState.valueOf(input.readUTF()),
      sourcePropertyId = input.readInt(),
      displayProperties = readPropertyMap(input),
      entryOrdinal = input.readInt(),
      userVisible = readOptionalBoolean(input),
      blockedReason = readOptionalBlockedReason(input)
    )

  private def writeVanillaEntry(output: DataOutputStream, entry: VanillaMenuEntry): Unit =
    CacheBinaryCodecs.writeString(output, entry.parentId)
    output.writeUTF(entry.itemKind.toString)
    writePlacement(output, entry.placement)
    CacheBinaryCodecs.writeTgi(output, entry.targetTgi)
    CacheBinaryCodecs.writeString(output, entry.sourcePath.toString)
    CacheBinaryCodecs.writeString(output, entry.sourceFile.toString)
    output.writeUTF(entry.sourceState.toString)
    output.writeInt(entry.sourcePropertyId)
    writePropertyMap(output, entry.displayProperties)
    output.writeInt(entry.entryOrdinal)
    writeOptionalBoolean(output, entry.userVisible)
    writeOptionalBlockedReason(output, entry.blockedReason)

  private def readPlacement(input: DataInputStream): VanillaMenuPlacement =
    VanillaMenuPlacement(
      menuId = CacheBinaryCodecs.readString(input),
      menuLabel = CacheBinaryCodecs.readString(input),
      source = VanillaMenuPlacementSource.valueOf(input.readUTF()),
      sourceValue = CacheBinaryCodecs.readString(input),
      sourcePropertyId = readOptionalInt(input)
    )

  private def writePlacement(output: DataOutputStream, placement: VanillaMenuPlacement): Unit =
    CacheBinaryCodecs.writeString(output, placement.menuId)
    CacheBinaryCodecs.writeString(output, placement.menuLabel)
    output.writeUTF(placement.source.toString)
    CacheBinaryCodecs.writeString(output, placement.sourceValue)
    writeOptionalInt(output, placement.sourcePropertyId)

  private def readLotBindingIndex(input: DataInputStream): CatalogLotBindingIndex =
    CatalogLotBindingIndex(
      buildingIidsByLotResourceKey = readIntSetMap(input, "lot building binding count"),
      lotSizesByLotResourceKey = readLotSizeMap(input),
      effectiveBuildingIidsByLotResourceKey = readIntSetMap(input, "effective building binding count"),
      invalidLotResourceKeys = readIntSet(input, "invalid lot resource count"),
      effectiveBuildingLoadOrderByTgi = readTgiLoadOrderMap(input),
      effectiveBuildingLoadOrderByLotResourceKey = readLotBuildingLoadOrderMap(input)
    )

  private def writeLotBindingIndex(output: DataOutputStream, index: CatalogLotBindingIndex): Unit =
    writeIntSetMap(output, index.buildingIidsByLotResourceKey)
    writeLotSizeMap(output, index.lotSizesByLotResourceKey)
    writeIntSetMap(output, index.effectiveBuildingIidsByLotResourceKey)
    writeIntSet(output, index.invalidLotResourceKeys)
    writeTgiLoadOrderMap(output, index.effectiveBuildingLoadOrderByTgi)
    writeLotBuildingLoadOrderMap(output, index.effectiveBuildingLoadOrderByLotResourceKey)

  private def readLotSizeMap(input: DataInputStream): Map[Int, CatalogLotSize] =
    val count = CacheBinaryCodecs.readCount(input, "lot size count", 12)
    (0 until count).iterator.map { _ =>
      input.readInt() -> CatalogLotSize(input.readInt(), input.readInt())
    }.toMap

  private def writeLotSizeMap(output: DataOutputStream, values: Map[Int, CatalogLotSize]): Unit =
    output.writeInt(values.size)
    values.toVector.sortBy(_._1).foreach { case (key, size) =>
      output.writeInt(key)
      output.writeInt(size.width)
      output.writeInt(size.depth)
    }

  private def readTgiLoadOrderMap(input: DataInputStream): Map[TgiKey, CatalogLoadOrder] =
    val count = CacheBinaryCodecs.readCount(input, "building load order count", 20)
    (0 until count).iterator.map { _ =>
      CacheBinaryCodecs.readTgi(input) -> readCatalogLoadOrder(input)
    }.toMap

  private def writeTgiLoadOrderMap(output: DataOutputStream, values: Map[TgiKey, CatalogLoadOrder]): Unit =
    output.writeInt(values.size)
    values.toVector.sortBy { case (tgi, _) => tgiSortKey(tgi) }.foreach { case (tgi, order) =>
      CacheBinaryCodecs.writeTgi(output, tgi)
      writeCatalogLoadOrder(output, order)
    }

  private def readLotBuildingLoadOrderMap(input: DataInputStream): Map[Int, Map[Int, CatalogLoadOrder]] =
    val count = CacheBinaryCodecs.readCount(input, "lot building load order count", 8)
    (0 until count).iterator.map { _ =>
      val lotResourceKey = input.readInt()
      val bindingCount = CacheBinaryCodecs.readCount(input, "lot building load order binding count", 12)
      val bindings =
        (0 until bindingCount).iterator.map { _ =>
          input.readInt() -> readCatalogLoadOrder(input)
        }.toMap
      lotResourceKey -> bindings
    }.toMap

  private def writeLotBuildingLoadOrderMap(output: DataOutputStream, values: Map[Int, Map[Int, CatalogLoadOrder]]): Unit =
    output.writeInt(values.size)
    values.toVector.sortBy(_._1).foreach { case (lotResourceKey, bindings) =>
      output.writeInt(lotResourceKey)
      output.writeInt(bindings.size)
      bindings.toVector.sortBy(_._1).foreach { case (buildingIid, order) =>
        output.writeInt(buildingIid)
        writeCatalogLoadOrder(output, order)
      }
    }

  private def readCatalogLoadOrder(input: DataInputStream): CatalogLoadOrder =
    CatalogLoadOrder(input.readInt(), input.readInt())

  private def writeCatalogLoadOrder(output: DataOutputStream, order: CatalogLoadOrder): Unit =
    output.writeInt(order.packageOrdinal)
    output.writeInt(order.entryOrdinal)

  private def readFloraCycleIndex(input: DataInputStream): FloraCycleIndex =
    val count = CacheBinaryCodecs.readCount(input, "flora cycle count", 16)
    val cycles = Iterator.fill(count) {
      val primary = CacheBinaryCodecs.readTgi(input)
      val memberCount = CacheBinaryCodecs.readCount(input, s"flora cycle member count for ${primary.display}", 12)
      FloraCycle(primary, Iterator.fill(memberCount)(CacheBinaryCodecs.readTgi(input)).toVector)
    }
    FloraCycleIndex.fromCycles(cycles.toVector)

  private def writeFloraCycleIndex(output: DataOutputStream, index: FloraCycleIndex): Unit =
    val cycles = index.cyclesByPrimary.toVector.sortBy { case (primary, _) => tgiSortKey(primary) }.map(_._2)
    output.writeInt(cycles.size)
    cycles.foreach { cycle =>
      CacheBinaryCodecs.writeTgi(output, cycle.primary)
      output.writeInt(cycle.members.size)
      cycle.members.foreach(CacheBinaryCodecs.writeTgi(output, _))
    }

  private def readNativeBuildingOrdering(input: DataInputStream): NativeBuildingOrdering =
    NativeBuildingOrdering(
      buildingCount = CacheBinaryCodecs.readNonNegativeInt(input, "native building count"),
      bucketCount = CacheBinaryCodecs.readNonNegativeInt(input, "native building bucket count")
    )

  private def writeNativeBuildingOrdering(output: DataOutputStream, ordering: NativeBuildingOrdering): Unit =
    output.writeInt(ordering.buildingCount)
    output.writeInt(ordering.bucketCount)

  private def readNativeFloraOrdering(input: DataInputStream): NativeFloraOrdering =
    val count = CacheBinaryCodecs.readCount(input, "native flora ordering count", 20)
    NativeFloraOrdering(
      (0 until count).iterator.map { _ =>
        CacheBinaryCodecs.readTgi(input) -> input.readLong()
      }.toMap
    )

  private def writeNativeFloraOrdering(output: DataOutputStream, ordering: NativeFloraOrdering): Unit =
    output.writeInt(ordering.orderByTarget.size)
    ordering.orderByTarget.toVector.sortBy { case (tgi, _) => tgiSortKey(tgi) }.foreach { case (tgi, order) =>
      CacheBinaryCodecs.writeTgi(output, tgi)
      output.writeLong(order)
    }

  private def readDisplaySnapshots(
      input: DataInputStream,
      request: DisplaySnapshotRequest,
      sidecarPath: Path,
      fingerprint: String
  ): DisplaySnapshotReadResult =
    request match
      case DisplaySnapshotRequest.None =>
        DisplaySnapshotReadResult(Map.empty, DisplaySnapshotCoverage.None, source = "none")
      case DisplaySnapshotRequest.All =>
        DisplaySnapshotReadResult(readAllDisplaySnapshots(input), DisplaySnapshotCoverage.All, source = "main")
      case DisplaySnapshotRequest.Targeted(targets) =>
        readSelectedDisplaySnapshotsFromSidecar(sidecarPath, fingerprint, targets) match
          case Some(result) =>
            DisplaySnapshotReadResult(
              result.snapshotsByTgi,
              DisplaySnapshotCoverage.Targeted(targets),
              source = "sidecar",
              bucketCount = result.bucketCount,
              bucketsRead = result.bucketsRead,
              payloadBytes = result.payloadBytes
            )
          case None =>
            DisplaySnapshotReadResult(readSelectedDisplaySnapshots(input, targets), DisplaySnapshotCoverage.Targeted(targets), source = "main")

  private def readAllDisplaySnapshots(input: DataInputStream): Map[TgiKey, ExemplarPropertySnapshot] =
    val count = CacheBinaryCodecs.readCount(input, "display snapshot count", 45)
    (0 until count).iterator.map { _ =>
      val key = CacheBinaryCodecs.readTgi(input)
      key -> CacheBinaryCodecs.readSnapshot(input)
    }.toMap

  private def readSelectedDisplaySnapshots(input: DataInputStream, requested: Set[TgiKey]): Map[TgiKey, ExemplarPropertySnapshot] =
    val count = CacheBinaryCodecs.readCount(input, "display snapshot count", 45)
    val sortedRequested = requested.toVector.sortWith(compareTgiSortKey(_, _) < 0)
    val found = Map.newBuilder[TgiKey, ExemplarPropertySnapshot]
    var requestedOrdinal = 0
    var snapshotOrdinal = 0
    while snapshotOrdinal < count do
      if requestedOrdinal >= sortedRequested.size then
        // The display-snapshots section is terminal in graph v5, so the caller can close the stream.
        snapshotOrdinal = count
      else
        val key = CacheBinaryCodecs.readTgi(input)
        while requestedOrdinal < sortedRequested.size && compareTgiSortKey(sortedRequested(requestedOrdinal), key) < 0 do
          requestedOrdinal += 1
        if requestedOrdinal < sortedRequested.size && sortedRequested(requestedOrdinal) == key then
          found += key -> CacheBinaryCodecs.readSnapshot(input)
          requestedOrdinal += 1
        else skipDisplaySnapshot(input)
        snapshotOrdinal += 1
    found.result()

  private def readSelectedDisplaySnapshotsFromSidecar(
      path: Path,
      fingerprint: String,
      requested: Set[TgiKey]
  ): Option[BucketedDisplaySnapshotReadResult] =
    if !Files.exists(path) then None
    else
      var input: DataInputStream = null
      try
        input = CacheBinaryCodecs.openFile(path, BufferSize)
        val bucketCount = readDisplaySnapshotSidecarHeader(input, fingerprint)
        Some(readSelectedDisplaySnapshotsFromBuckets(input, requested, bucketCount))
      catch
        case NonFatal(_) =>
          ShardedCacheStore.deleteIfExists(path)
          None
      finally if input != null then input.close()

  private def readSelectedDisplaySnapshotsFromBuckets(
      input: DataInputStream,
      requested: Set[TgiKey],
      bucketCount: Int
  ): BucketedDisplaySnapshotReadResult =
    val found = Map.newBuilder[TgiKey, ExemplarPropertySnapshot]
    val requestedByBucket =
      requested
        .groupBy(tgi => bucketFor(tgi, bucketCount))
        .view
        .mapValues(_.toVector.sortWith(compareTgiSortKey(_, _) < 0))
        .toMap
    var bucketOrdinal = 0
    var bucketsRead = 0
    var payloadBytes = 0L
    while bucketOrdinal < bucketCount do
      val payloadSize = CacheBinaryCodecs.readNonNegativeInt(input, s"plugin vanilla graph display-snapshot bucket $bucketOrdinal payload size")
      requestedByBucket.get(bucketOrdinal) match
        case Some(bucketTargets) =>
          bucketsRead += 1
          payloadBytes += payloadSize
          readSelectedDisplaySnapshotsFromPayload(readPayload(input, payloadSize), bucketTargets).foreach(found += _)
        case None =>
          skipFully(input, payloadSize)
      bucketOrdinal += 1
    BucketedDisplaySnapshotReadResult(found.result(), bucketCount, bucketsRead, payloadBytes)

  private def readSelectedDisplaySnapshotsFromPayload(
      input: DataInputStream,
      requested: Vector[TgiKey]
  ): Map[TgiKey, ExemplarPropertySnapshot] =
    val groupCount = CacheBinaryCodecs.readCount(input, "plugin vanilla graph display-snapshot bucket group count", 45)
    val found = Map.newBuilder[TgiKey, ExemplarPropertySnapshot]
    var requestedOrdinal = 0
    var groupOrdinal = 0
    while groupOrdinal < groupCount do
      if requestedOrdinal >= requested.size then
        skipFully(input, CacheBinaryCodecs.remainingBytes(input))
        groupOrdinal = groupCount
      else
        val key = CacheBinaryCodecs.readTgi(input)
        while requestedOrdinal < requested.size && compareTgiSortKey(requested(requestedOrdinal), key) < 0 do
          requestedOrdinal += 1
        if requestedOrdinal < requested.size && requested(requestedOrdinal) == key then
          found += key -> CacheBinaryCodecs.readSnapshot(input)
          requestedOrdinal += 1
        else skipDisplaySnapshot(input)
        groupOrdinal += 1
    found.result()

  private def skipDisplaySnapshot(input: DataInputStream): Unit =
    CacheBinaryCodecs.readTgi(input)
    input.readInt()
    input.readBoolean()
    CacheBinaryCodecs.readTgi(input)
    skipPropertyMap(input)

  private def skipPropertyMap(input: DataInputStream): Unit =
    val count = CacheBinaryCodecs.readCount(input, "display snapshot property count", 9)
    var ordinal = 0
    while ordinal < count do
      input.readInt()
      skipPropertyValue(input)
      ordinal += 1

  private def skipPropertyValue(input: DataInputStream): Unit =
    input.readByte() match
      case 0 => skipCachedBytes(input, "single-property value")
      case 1 =>
        val size = CacheBinaryCodecs.readCount(input, "multi-property value count", 4)
        var ordinal = 0
        while ordinal < size do
          skipCachedBytes(input, "multi-property value")
          ordinal += 1
      case other => throw IOException(s"Unknown property cache value kind in plugin vanilla graph display snapshot: $other")

  private def skipCachedBytes(input: DataInputStream, label: String): Unit =
    skipFully(input, CacheBinaryCodecs.readNonNegativeInt(input, s"$label byte size"))

  private def writeDisplaySnapshots(output: DataOutputStream, snapshots: Map[TgiKey, ExemplarPropertySnapshot]): Unit =
    output.writeInt(snapshots.size)
    snapshots.toVector.sortBy { case (tgi, _) => tgiSortKey(tgi) }.foreach { case (tgi, snapshot) =>
      CacheBinaryCodecs.writeTgi(output, tgi)
      CacheBinaryCodecs.writeSnapshot(output, snapshot)
    }

  private def readIntSetMap(input: DataInputStream, label: String): Map[Int, Set[Int]] =
    val count = CacheBinaryCodecs.readCount(input, label, 8)
    (0 until count).iterator.map { _ =>
      val key = input.readInt()
      val valueCount = CacheBinaryCodecs.readCount(input, s"$label values for $key", 4)
      key -> (0 until valueCount).iterator.map(_ => input.readInt()).toSet
    }.toMap

  private def writeIntSetMap(output: DataOutputStream, values: Map[Int, Set[Int]]): Unit =
    output.writeInt(values.size)
    values.toVector.sortBy(_._1).foreach { case (key, set) =>
      output.writeInt(key)
      val sorted = set.toVector.sorted
      output.writeInt(sorted.size)
      sorted.foreach(output.writeInt)
    }

  private def readIntSet(input: DataInputStream, label: String): Set[Int] =
    val count = CacheBinaryCodecs.readCount(input, label, 4)
    (0 until count).iterator.map(_ => input.readInt()).toSet

  private def writeIntSet(output: DataOutputStream, values: Set[Int]): Unit =
    output.writeInt(values.size)
    values.toVector.sorted.foreach(output.writeInt)

  private def readPropertyMap(input: DataInputStream): Map[Int, DbpfPropertyValue] =
    val count = CacheBinaryCodecs.readCount(input, "property map count", 9)
    (0 until count).iterator.map { _ =>
      input.readInt() -> CacheBinaryCodecs.readPropertyValue(input)
    }.toMap

  private def writePropertyMap(output: DataOutputStream, properties: Map[Int, DbpfPropertyValue]): Unit =
    output.writeInt(properties.size)
    properties.toVector.sortBy(_._1).foreach { case (propertyId, value) =>
      output.writeInt(propertyId)
      CacheBinaryCodecs.writePropertyValue(output, value)
    }

  private def readResourceKind(input: DataInputStream): ResourceKind =
    input.readUnsignedByte() match
      case 0 => ResourceKind.Exemplar
      case 1 => ResourceKind.Cohort
      case 2 => ResourceKind.LText
      case 3 => ResourceKind.PngImage
      case 4 => ResourceKind.FshImage
      case 5 => ResourceKind.DbdfDirectory
      case 6 => ResourceKind.Unknown
      case other => throw IOException(s"Unknown resource kind code in plugin vanilla graph: $other")

  private def writeResourceKind(output: DataOutputStream, kind: ResourceKind): Unit =
    val code =
      kind match
        case ResourceKind.Exemplar      => 0
        case ResourceKind.Cohort        => 1
        case ResourceKind.LText         => 2
        case ResourceKind.PngImage      => 3
        case ResourceKind.FshImage      => 4
        case ResourceKind.DbdfDirectory => 5
        case ResourceKind.Unknown       => 6
    output.writeByte(code)

  private def readOptionalInt(input: DataInputStream): Option[Int] =
    Option.when(input.readBoolean())(input.readInt())

  private def writeOptionalInt(output: DataOutputStream, value: Option[Int]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(output.writeInt)

  private def readOptionalBoolean(input: DataInputStream): Option[Boolean] =
    Option.when(input.readBoolean())(input.readBoolean())

  private def writeOptionalBoolean(output: DataOutputStream, value: Option[Boolean]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(output.writeBoolean)

  private def readOptionalBlockedReason(input: DataInputStream): Option[EntryBlockedReason] =
    Option.when(input.readBoolean())(EntryBlockedReason.valueOf(input.readUTF()))

  private def writeOptionalBlockedReason(output: DataOutputStream, value: Option[EntryBlockedReason]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(reason => output.writeUTF(reason.toString))

  private def isImageTgi(tgi: TgiKey): Boolean =
    tgi.tid == TgiKey.PngType || tgi.tid == TgiKey.FshType

  private def bucketFor(tgi: TgiKey, bucketCount: Int): Int =
    val mixed =
      (Integer.toUnsignedLong(tgi.tid) * 31L * 31L +
        Integer.toUnsignedLong(tgi.gid) * 31L +
        Integer.toUnsignedLong(tgi.iid)).toInt
    Math.floorMod(mixed, bucketCount)

  private def writeSectionHeader(output: DataOutputStream, name: String): Unit =
    CacheBinaryCodecs.writeString(output, name)

  private def readSectionHeader(input: DataInputStream, expected: String): Unit =
    val actual = CacheBinaryCodecs.readString(input)
    if actual != expected then throw IOException(s"Expected plugin vanilla graph section '$expected' but found '$actual'")

  private def tgiSortKey(tgi: TgiKey): (Long, Long, Long) =
    (Integer.toUnsignedLong(tgi.tid), Integer.toUnsignedLong(tgi.gid), Integer.toUnsignedLong(tgi.iid))

  private def compareTgiSortKey(left: TgiKey, right: TgiKey): Int =
    val typeCompare = Integer.compareUnsigned(left.tid, right.tid)
    if typeCompare != 0 then typeCompare
    else
      val groupCompare = Integer.compareUnsigned(left.gid, right.gid)
      if groupCompare != 0 then groupCompare
      else Integer.compareUnsigned(left.iid, right.iid)
