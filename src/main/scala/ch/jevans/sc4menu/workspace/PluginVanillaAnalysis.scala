package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.cache.{
  CoreExemplarMetadataCache,
  DisplaySnapshotCoverage,
  DisplaySnapshotRequest,
  PluginDirectoryCache,
  PluginDirectoryCacheStats,
  PluginExemplarMetadataCache,
  PluginExemplarMetadataCacheStats,
  PluginPackageMetadataCacheRefresh,
  PluginVanillaGraph
}
import ch.jevans.sc4menu.dbpf.{
  CompositeTgiLookup,
  DbpfPackageIndex,
  DbpfPackageIndexResult,
  ExemplarPropertyResolver,
  ExemplarPropertySnapshot,
  TgiIndex,
  TgiIndexSource,
  TgiLookup
}
import ch.jevans.sc4menu.menu.{CatalogLotBindingIndex, FloraCycleIndex, NativeBuildingOrdering, NativeFloraOrdering, VanillaMenuEntryIndex, VanillaMenuEntryIndexer}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.scan.{PluginFile, PluginLoadOrder, ScanDiagnostic}

import java.nio.file.Path
import scala.concurrent.duration.Duration
import scala.collection.mutable

final case class PluginVanillaAnalysis(
    pluginIndex: DbpfPackageIndexResult,
    pluginTgiIndexSource: TgiIndexSource,
    tgiIndex: TgiLookup,
    vanillaEntries: VanillaMenuEntryIndex,
    lotBindingIndex: CatalogLotBindingIndex,
    floraCycleIndex: FloraCycleIndex,
    nativeBuildingOrdering: NativeBuildingOrdering,
    nativeFloraOrdering: NativeFloraOrdering,
    directoryStats: PluginDirectoryCacheStats,
    exemplarStats: PluginExemplarMetadataCacheStats,
    diagnostics: Vector[ScanDiagnostic],
    elapsed: Duration,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty,
    displaySnapshotsByTgi: Map[TgiKey, ExemplarPropertySnapshot] = Map.empty,
    displaySnapshotCoverage: DisplaySnapshotCoverage = DisplaySnapshotCoverage.None
):
  def pluginTgiIndex: TgiIndex =
    pluginTgiIndexSource.materialize()

  def pluginTgiUniqueCount: Int =
    pluginTgiIndexSource.summary.uniqueTgis

  def pluginTgiOccurrenceCount: Long =
    pluginTgiIndexSource.summary.occurrenceCount

object PluginVanillaAnalysis:
  final case class CoreSnapshotMetadata(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      diagnostics: Vector[ScanDiagnostic]
  )

  def build(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      corePackages: Vector[DbpfPackageIndex],
      parallelism: Int = PluginDirectoryCache.defaultParallelism,
      directoryCache: Option[PluginDirectoryCache] = None,
      exemplarCache: Option[PluginExemplarMetadataCache] = None,
      progress: String => Unit = _ => ()
  ): PluginVanillaAnalysis =
    val orderedPluginFiles = PluginLoadOrder.sortByPath(pluginFiles)(_.relativePath)
    val started = System.nanoTime()
    val directory = directoryCache.getOrElse(PluginDirectoryCache(parallelism = parallelism))
    val exemplars = exemplarCache.getOrElse(PluginExemplarMetadataCache(parallelism = parallelism))
    val setupPhases = PerformanceSpanRecorder()
    progress(s"Reading full plugin DBPF package metadata cache for ${orderedPluginFiles.size} files...")
    val packageMetadata =
      setupPhases.timeWith("plugin vanilla: package cache refresh") {
        PluginPackageMetadataCacheRefresh.refresh(
          files = orderedPluginFiles,
          includeDisabled = includeDisabled,
          directoryCache = directory,
          exemplarCache = exemplars,
          parallelism = parallelism,
          progress = progress
        )
      } { result =>
        Vector(
          "directoryHits" -> result.directory.stats.cacheHits,
          "directoryMisses" -> result.directory.stats.cacheMisses,
          "directoryParsed" -> result.directory.stats.parsedFiles,
          "exemplarHits" -> result.exemplars.stats.cacheHits,
          "exemplarMisses" -> result.exemplars.stats.cacheMisses,
          "exemplarParsed" -> result.exemplars.stats.parsedPackages,
          "snapshotPackages" -> result.exemplars.packageSnapshots.size
        )
      }
    val directoryResult = packageMetadata.directory
    val exemplarResult = packageMetadata.exemplars
    progress(
      s"Plugin directory cache: ${directoryResult.stats.cacheHits} hits, " +
        s"${directoryResult.stats.cacheMisses} misses; rebuilding TGI index..."
    )
    val pluginTgiIndex =
      setupPhases.timeWith("plugin vanilla: plugin TGI index") {
        TgiIndex.fromPackages(directoryResult.index.packages)
      }(index => tgiIndexDetails(directoryResult.index.packages.size, index))
    val combinedTgiIndex: TgiLookup =
      setupPhases.timeWith("plugin vanilla: combined TGI lookup") {
        val coreTgiIndex = TgiIndex.fromPackages(corePackages)
        if corePackages.isEmpty then pluginTgiIndex
        else CompositeTgiLookup(coreTgiIndex, pluginTgiIndex, corePackages.size)
      }(_ =>
        Vector(
          "corePackages" -> corePackages.size,
          "pluginPackages" -> directoryResult.index.packages.size,
          "pluginUniqueTgis" -> pluginTgiIndex.size,
          "pluginOccurrences" -> pluginTgiIndex.occurrenceCount
        )
      )
    progress(
      s"Plugin exemplar cache: ${exemplarResult.stats.cacheHits} hits, " +
        s"${exemplarResult.stats.cacheMisses} misses; deriving lot bindings..."
    )
    val coreSnapshots = readCoreSnapshots(corePackages)
    deriveFromSnapshots(
      pluginIndex = directoryResult.index,
      pluginTgiIndex = pluginTgiIndex,
      combinedTgiIndex = combinedTgiIndex,
      coreSnapshots = coreSnapshots.packageSnapshots,
      pluginSnapshots = exemplarResult.packageSnapshots,
      directoryStats = directoryResult.stats,
      exemplarStats = exemplarResult.stats,
      diagnosticsBeforeVanilla = directoryResult.index.diagnostics ++ exemplarResult.diagnostics ++ coreSnapshots.diagnostics,
      started = started,
      parallelism = parallelism,
      progress = progress,
      phaseTimingsBefore = setupPhases.result
    )

  def fromMetadata(
      metadata: PluginMenuMetadataAnalysis,
      corePackages: Vector[DbpfPackageIndex],
      parallelism: Int = PluginDirectoryCache.defaultParallelism,
      progress: String => Unit = _ => ()
  ): PluginVanillaAnalysis =
    fromMetadata(
      metadata = metadata,
      corePackages = corePackages,
      coreSnapshots = readCoreSnapshots(corePackages),
      parallelism = parallelism,
      progress = progress
    )

  def fromMetadata(
      metadata: PluginMenuMetadataAnalysis,
      corePackages: Vector[DbpfPackageIndex],
      coreSnapshots: CoreSnapshotMetadata,
      parallelism: Int,
      progress: String => Unit
  ): PluginVanillaAnalysis =
    val started = System.nanoTime()
    progress("Reusing startup plugin metadata; preparing combined TGI lookup...")
    val setupPhases = PerformanceSpanRecorder()
    val (_, combinedTgiIndex) =
      setupPhases.timeWith("plugin vanilla: combined TGI lookup") {
        val coreTgiIndex = TgiIndex.fromPackages(corePackages)
        val combinedTgiIndex: TgiLookup =
          if corePackages.isEmpty then metadata.pluginTgiIndex
          else CompositeTgiLookup(coreTgiIndex, metadata.pluginTgiIndex, corePackages.size)
        coreTgiIndex -> combinedTgiIndex
      } { case (coreIndex, _) =>
        compositeTgiLookupDetails(
          corePackageCount = corePackages.size,
          coreIndex = coreIndex,
          pluginPackageCount = metadata.pluginIndex.packages.size,
          pluginIndex = metadata.pluginTgiIndex
        )
      }
    progress(
      s"Resolving ${metadata.packageSnapshots.size} cached plugin exemplar packages with " +
        s"${coreSnapshots.packageSnapshots.size} cached core exemplar packages..."
    )
    deriveFromSnapshots(
      pluginIndex = metadata.pluginIndex,
      pluginTgiIndex = metadata.pluginTgiIndex,
      combinedTgiIndex = combinedTgiIndex,
      coreSnapshots = coreSnapshots.packageSnapshots,
      pluginSnapshots = metadata.packageSnapshots,
      directoryStats = metadata.directoryStats,
      exemplarStats = metadata.exemplarStats,
      diagnosticsBeforeVanilla = metadata.diagnostics ++ coreSnapshots.diagnostics,
      started = started,
      parallelism = parallelism,
      progress = progress,
      phaseTimingsBefore = setupPhases.result
    )

  def fromMetadataTargets(
      metadata: PluginMenuMetadataAnalysis,
      corePackages: Vector[DbpfPackageIndex],
      coreSnapshots: CoreSnapshotMetadata,
      targetTgis: Set[TgiKey],
      progress: String => Unit = _ => (),
      cancelIfRequested: () => Unit = () => ()
  ): PluginVanillaAnalysis =
    val started = System.nanoTime()
    val phases = PerformanceSpanRecorder()
    progress(s"Preparing targeted plugin metadata for ${targetTgis.size} entries...")
    cancelIfRequested()
    val (_, combinedTgiIndex) =
      phases.timeWith("plugin vanilla targeted: combined TGI lookup") {
        val coreTgiIndex = TgiIndex.fromPackages(corePackages)
        val combinedTgiIndex: TgiLookup =
          if corePackages.isEmpty then metadata.pluginTgiIndex
          else CompositeTgiLookup(coreTgiIndex, metadata.pluginTgiIndex, corePackages.size)
        coreTgiIndex -> combinedTgiIndex
      } { case (coreIndex, _) =>
        compositeTgiLookupDetails(
          corePackageCount = corePackages.size,
          coreIndex = coreIndex,
          pluginPackageCount = metadata.pluginIndex.packages.size,
          pluginIndex = metadata.pluginTgiIndex
        )
      }
    cancelIfRequested()
    val allPackageSnapshots = coreSnapshots.packageSnapshots ++ metadata.packageSnapshots
    val pluginPackagePaths =
      metadata.pluginIndex.packages.iterator.map(pkg => normalizedPath(pkg.file.path)).toSet
    val snapshotLookup =
      phases.timeWith("plugin vanilla targeted: snapshot lookup") {
        buildSnapshotLookup(allPackageSnapshots)
      }(lookup => Vector("snapshots" -> lookup.size, "targets" -> targetTgis.size))
    cancelIfRequested()
    val resolvedTargets =
      phases.timeWith("plugin vanilla targeted: exemplar property inheritance") {
        resolveTargetSnapshots(targetTgis, snapshotLookup, combinedTgiIndex, cancelIfRequested)
      }(values =>
        Vector(
          "targets" -> targetTgis.size,
          "resolvedTargets" -> values.size
        )
      )
    cancelIfRequested()
    val targetedDisplaySnapshots =
      phases.timeWith("plugin vanilla targeted: display snapshot index") {
        resolvedTargets.iterator.map(target => target.snapshot.entryTgi -> target.snapshot).toMap
      }(snapshots => Vector("snapshots" -> snapshots.size, "targets" -> targetTgis.size))
    val targetedPluginSnapshots =
      phases.timeWith("plugin vanilla targeted: vanilla snapshot filter") {
        resolvedTargets
          .filter(target => pluginPackagePaths.contains(normalizedPath(target.packageIndex.file.path)))
          .groupBy(_.packageIndex)
          .iterator
          .map { case (pkg, targets) => pkg -> targets.map(_.snapshot).toVector }
          .toVector
          .sortBy { case (pkg, _) => pkg.file.relativePath.toString }
      }(snapshots => Vector("packages" -> snapshots.size, "snapshots" -> snapshotCount(snapshots)))
    val vanillaEntries =
      phases.timeWith("plugin vanilla targeted: vanilla entry index") {
        VanillaMenuEntryIndexer(1).indexResolvedSnapshots(
          targetedPluginSnapshots,
          combinedTgiIndex,
          CatalogLotBindingIndex.Unresolved
        )
      }(index =>
        Vector(
          "entries" -> index.entries.size,
          "overwritten" -> index.overwrittenEntries.size,
          "blocked" -> index.blockedEntries.size,
          "diagnostics" -> index.diagnostics.size
        )
      )
    PluginVanillaAnalysis(
      pluginIndex = metadata.pluginIndex,
      pluginTgiIndexSource = TgiIndexSource.eager(metadata.pluginTgiIndex),
      tgiIndex = combinedTgiIndex,
      vanillaEntries = vanillaEntries,
      lotBindingIndex = CatalogLotBindingIndex.Unresolved,
      floraCycleIndex = metadata.floraCycleIndex,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      directoryStats = metadata.directoryStats,
      exemplarStats = metadata.exemplarStats,
      diagnostics = metadata.diagnostics ++ coreSnapshots.diagnostics ++ vanillaEntries.diagnostics,
      elapsed = Duration.fromNanos(System.nanoTime() - started),
      phaseTimings = metadata.phaseTimings ++ phases.result,
      displaySnapshotsByTgi = targetedDisplaySnapshots,
      displaySnapshotCoverage = DisplaySnapshotCoverage.Targeted(targetTgis)
    )

  private final case class SnapshotLocation(packageIndex: DbpfPackageIndex, snapshot: ExemplarPropertySnapshot)

  private def buildSnapshotLookup(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])]
  ): Map[(Path, Int), SnapshotLocation] =
    val lookup = Map.newBuilder[(Path, Int), SnapshotLocation]
    packageSnapshots.foreach { case (packageIndex, snapshots) =>
      val path = normalizedPath(packageIndex.file.path)
      snapshots.foreach(snapshot => lookup += (path -> snapshot.entryOrdinal) -> SnapshotLocation(packageIndex, snapshot))
    }
    lookup.result()

  private def resolveTargetSnapshots(
      targetTgis: Set[TgiKey],
      snapshotLookup: Map[(Path, Int), SnapshotLocation],
      tgiIndex: TgiLookup,
      cancelIfRequested: () => Unit
  ): Vector[SnapshotLocation] =
    val memo = mutable.Map.empty[TgiKey, Option[SnapshotLocation]]

    def effectiveLocation(tgi: TgiKey): Option[SnapshotLocation] =
      tgiIndex.effectiveOccurrence(tgi).flatMap(occurrence =>
        snapshotLookup.get(normalizedPath(occurrence.file.path) -> occurrence.entryOrdinal)
      )

    def resolveEffective(tgi: TgiKey, seen: Set[TgiKey]): Option[SnapshotLocation] =
      if seen.contains(tgi) then None
      else
        memo.getOrElseUpdate(
          tgi, {
            cancelIfRequested()
            effectiveLocation(tgi).map { location =>
              val parentProperties =
                resolveEffective(location.snapshot.parent, seen + tgi)
                  .map(_.snapshot.properties)
                  .getOrElse(Map.empty)
              location.copy(snapshot = location.snapshot.copy(properties = parentProperties ++ location.snapshot.properties))
            }
          }
        )

    targetTgis.iterator.flatMap(tgi => resolveEffective(tgi, Set.empty)).toVector

  private def normalizedPath(path: Path): Path =
    path.toAbsolutePath.normalize()

  def fromGraph(
      graph: PluginVanillaGraph,
      corePackageCount: Int,
      coreTgiIndex: TgiIndex,
      pluginFileCount: Int,
      elapsed: Duration,
      cachePhaseTimings: Vector[PerformanceSpan] = Vector.empty
  ): PluginVanillaAnalysis =
    val combinedTgiIndex: TgiLookup =
      if corePackageCount == 0 then graph.pluginTgiIndexSource.lookup
      else CompositeTgiLookup(coreTgiIndex, graph.pluginTgiIndexSource.lookup, corePackageCount)
    PluginVanillaAnalysis(
      pluginIndex = graph.pluginIndex,
      pluginTgiIndexSource = graph.pluginTgiIndexSource,
      tgiIndex = combinedTgiIndex,
      vanillaEntries = graph.vanillaEntries,
      lotBindingIndex = graph.lotBindingIndex,
      floraCycleIndex = graph.floraCycleIndex,
      nativeBuildingOrdering = graph.nativeBuildingOrdering,
      nativeFloraOrdering = graph.nativeFloraOrdering,
      directoryStats = PluginDirectoryCacheStats(
        totalFiles = pluginFileCount,
        eligibleFiles = graph.pluginIndex.packages.size,
        cacheHits = graph.pluginIndex.packages.size,
        cacheMisses = 0,
        parsedFiles = 0,
        staleOrUnreadableRecords = 0
      ),
      exemplarStats = PluginExemplarMetadataCacheStats(
        eligiblePackages = graph.pluginIndex.packages.size,
        cacheHits = graph.pluginIndex.packages.size,
        cacheMisses = 0,
        parsedPackages = 0,
        staleOrUnreadableRecords = 0
      ),
      diagnostics = graph.diagnostics,
      elapsed = elapsed,
      phaseTimings = Vector(
        PerformanceSpan(
          "plugin vanilla: graph cache hit",
          elapsed,
          Vector(
            "packages" -> graph.pluginIndex.packages.size.toString,
            "uniqueTgis" -> graph.pluginTgiIndexSource.summary.uniqueTgis.toString,
            "tgiOccurrences" -> graph.pluginTgiIndexSource.summary.occurrenceCount.toString,
            "entries" -> graph.vanillaEntries.entries.size.toString,
            "overwritten" -> graph.vanillaEntries.overwrittenEntries.size.toString,
            "blocked" -> graph.vanillaEntries.blockedEntries.size.toString,
            "displaySnapshots" -> graph.displaySnapshotsByTgi.size.toString,
            "displaySnapshotCoverage" -> graph.displaySnapshotCoverage.label
          )
        )
      ) ++ cachePhaseTimings,
      displaySnapshotsByTgi = graph.displaySnapshotsByTgi,
      displaySnapshotCoverage = graph.displaySnapshotCoverage
    )

  def toGraph(analysis: PluginVanillaAnalysis, pluginTgiIndex: TgiIndex): PluginVanillaGraph =
    if !analysis.displaySnapshotCoverage.satisfies(DisplaySnapshotRequest.All) then
      throw IllegalArgumentException("Cannot save plugin vanilla graph from partial display snapshot analysis")
    PluginVanillaGraph(
      pluginIndex = analysis.pluginIndex,
      pluginTgiIndexSource = TgiIndexSource.eager(pluginTgiIndex),
      vanillaEntries = analysis.vanillaEntries,
      lotBindingIndex = analysis.lotBindingIndex,
      floraCycleIndex = analysis.floraCycleIndex,
      nativeBuildingOrdering = analysis.nativeBuildingOrdering,
      nativeFloraOrdering = analysis.nativeFloraOrdering,
      diagnostics = analysis.diagnostics,
      displaySnapshotsByTgi = analysis.displaySnapshotsByTgi,
      displaySnapshotCoverage = DisplaySnapshotCoverage.All
    )

  private def deriveFromSnapshots(
      pluginIndex: DbpfPackageIndexResult,
      pluginTgiIndex: TgiIndex,
      combinedTgiIndex: TgiLookup,
      coreSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      pluginSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      directoryStats: PluginDirectoryCacheStats,
      exemplarStats: PluginExemplarMetadataCacheStats,
      diagnosticsBeforeVanilla: Vector[ScanDiagnostic],
      started: Long,
      parallelism: Int,
      progress: String => Unit,
      phaseTimingsBefore: Vector[PerformanceSpan] = Vector.empty
  ): PluginVanillaAnalysis =
    val phases = PerformanceSpanRecorder()
    val resolvedSnapshots =
      phases.timeWith("plugin vanilla: exemplar property inheritance") {
        ExemplarPropertyResolver.resolve(coreSnapshots ++ pluginSnapshots, combinedTgiIndex)
      } { values =>
        Vector(
          "packages" -> values.size,
          "snapshots" -> snapshotCount(values)
        )
      }
    val resolvedPluginSnapshots = resolvedSnapshots.drop(coreSnapshots.size)
    val displaySnapshotsByTgi =
      phases.timeWith("plugin vanilla: display snapshot index") {
        effectiveSnapshotsByTgi(resolvedSnapshots)
      }(snapshots => Vector("snapshots" -> snapshots.size))
    val floraCycleIndex =
      phases.timeWith("plugin vanilla: flora cycle index") {
        FloraCycleIndex.fromSnapshots(resolvedSnapshots, combinedTgiIndex)
      }(index => Vector("cycles" -> index.size))
    val lotBindingIndex =
      phases.timeWith("plugin vanilla: lot binding index") {
        CatalogLotBindingIndex.fromSnapshots(resolvedSnapshots, combinedTgiIndex)
      } { index =>
        Vector(
          "lotBindings" -> index.buildingIidsByLotResourceKey.size,
          "lotSizes" -> index.lotSizesByLotResourceKey.size,
          "effectiveLotBindings" -> index.effectiveBuildingIidsByLotResourceKey.size,
          "invalidLots" -> index.invalidLotResourceKeys.size,
          "buildingLoadOrders" -> index.effectiveBuildingLoadOrderByTgi.size
        )
      }
    val nativeBuildingOrdering =
      phases.timeWith("plugin vanilla: native building ordering") {
        NativeBuildingOrdering.fromResolvedSnapshots(resolvedSnapshots, combinedTgiIndex)
      }(ordering => Vector("buildings" -> ordering.buildingCount, "buckets" -> ordering.bucketCount))
    val nativeFloraOrdering =
      phases.timeWith("plugin vanilla: native flora ordering") {
        NativeFloraOrdering.fromResolvedSnapshots(resolvedSnapshots, combinedTgiIndex)
      }(ordering => Vector("targets" -> ordering.orderByTarget.size))
    progress(s"Lot bindings: ${lotBindingIndex.buildingIidsByLotResourceKey.size} effective lots; deriving vanilla menu entries...")
    val vanillaEntries =
      phases.timeWith("plugin vanilla: vanilla entry index") {
        VanillaMenuEntryIndexer(parallelism).indexResolvedSnapshots(
          resolvedPluginSnapshots,
          combinedTgiIndex,
          lotBindingIndex
        )
      } { index =>
        Vector(
          "entries" -> index.entries.size,
          "overwritten" -> index.overwrittenEntries.size,
          "blocked" -> index.blockedEntries.size,
          "diagnostics" -> index.diagnostics.size
        )
      }

    PluginVanillaAnalysis(
      pluginIndex = pluginIndex,
      pluginTgiIndexSource = TgiIndexSource.eager(pluginTgiIndex),
      tgiIndex = combinedTgiIndex,
      vanillaEntries = vanillaEntries,
      lotBindingIndex = lotBindingIndex,
      floraCycleIndex = floraCycleIndex,
      nativeBuildingOrdering = nativeBuildingOrdering,
      nativeFloraOrdering = nativeFloraOrdering,
      directoryStats = directoryStats,
      exemplarStats = exemplarStats,
      diagnostics = diagnosticsBeforeVanilla ++ vanillaEntries.diagnostics,
      elapsed = Duration.fromNanos(System.nanoTime() - started),
      phaseTimings = phaseTimingsBefore ++ phases.result,
      displaySnapshotsByTgi = displaySnapshotsByTgi,
      displaySnapshotCoverage = DisplaySnapshotCoverage.All
    )

  private def snapshotCount(values: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])]): Int =
    values.foldLeft(0)(_ + _._2.size)

  private def effectiveSnapshotsByTgi(
      values: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])]
  ): Map[TgiKey, ExemplarPropertySnapshot] =
    val snapshots = Map.newBuilder[TgiKey, ExemplarPropertySnapshot]
    values.foreach { case (_, packageSnapshots) =>
      packageSnapshots.foreach(snapshot => snapshots += snapshot.entryTgi -> snapshot)
    }
    snapshots.result()

  private def tgiIndexDetails(packageCount: Int, index: TgiIndex): Vector[(String, Any)] =
    Vector(
      "packages" -> packageCount,
      "uniqueTgis" -> index.size,
      "occurrences" -> index.occurrenceCount,
      "overwritten" -> overwrittenCount(index)
    )

  private def overwrittenCount(index: TgiIndex): Int =
    index.occurrencesByTgi.valuesIterator.map(occurrences => math.max(0, occurrences.size - 1)).sum

  private def compositeTgiLookupDetails(
      corePackageCount: Int,
      coreIndex: TgiIndex,
      pluginPackageCount: Int,
      pluginIndex: TgiIndex
  ): Vector[(String, Any)] =
    Vector(
      "lookup" -> "composite",
      "packages" -> (corePackageCount + pluginPackageCount),
      "coreUniqueTgis" -> coreIndex.size,
      "coreOccurrences" -> coreIndex.occurrenceCount,
      "pluginUniqueTgis" -> pluginIndex.size,
      "pluginOccurrences" -> pluginIndex.occurrenceCount
    )

  def readCoreSnapshots(
      corePackages: Vector[DbpfPackageIndex],
      cache: CoreExemplarMetadataCache = CoreExemplarMetadataCache(),
      progress: String => Unit = _ => ()
  ): CoreSnapshotMetadata =
    val result = cache.refresh(corePackages, progress)
    CoreSnapshotMetadata(
      packageSnapshots = result.packageSnapshots,
      diagnostics = result.diagnostics
    )
