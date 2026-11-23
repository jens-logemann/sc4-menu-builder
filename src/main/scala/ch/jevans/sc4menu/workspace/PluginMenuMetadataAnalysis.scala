package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.cache.{
  PluginDirectoryCache,
  PluginDirectoryCacheStats,
  PluginExemplarMetadataCache,
  PluginExemplarMetadataCacheStats,
  PluginPackageMetadataCacheRefresh,
  PluginMenuMetadataBundleCache
}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, DbpfPackageIndexResult, ExemplarPropertyResolver, ExemplarPropertySnapshot, TgiIndex}
import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuDefinitionFacts, SubmenuPackageFacts}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.scan.{PluginFile, PluginLoadOrder, ScanDiagnostic}

import java.util.concurrent.{Callable, Executors}
import scala.concurrent.duration.Duration

final case class PluginMenuMetadataAnalysis(
    pluginIndex: DbpfPackageIndexResult,
    pluginTgiIndex: TgiIndex,
    packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
    menuPackageIndex: DbpfPackageIndexResult,
    menuTgiIndex: TgiIndex,
    submenuFacts: Vector[SubmenuPackageFacts],
    floraCycleIndex: FloraCycleIndex,
    directoryStats: PluginDirectoryCacheStats,
    exemplarStats: PluginExemplarMetadataCacheStats,
    diagnostics: Vector[ScanDiagnostic],
    elapsed: Duration,
    phaseTimings: Vector[PerformanceSpan] = Vector.empty
)

object PluginMenuMetadataAnalysis:
  def build(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      parallelism: Int = PluginDirectoryCache.defaultParallelism,
      directoryCache: Option[PluginDirectoryCache] = None,
      exemplarCache: Option[PluginExemplarMetadataCache] = None,
      metadataBundleCache: Option[PluginMenuMetadataBundleCache] = Some(PluginMenuMetadataBundleCache()),
      progress: String => Unit = _ => (),
      cancelIfRequested: () => Unit = () => ()
  ): PluginMenuMetadataAnalysis =
    val orderedPluginFiles = PluginLoadOrder.sortByPath(pluginFiles)(_.relativePath)
    val started = System.nanoTime()
    val phases = PerformanceSpanRecorder()
    val bundleCache = metadataBundleCache
    progress("Checking plugin metadata bundle cache...")
    cancelIfRequested()
    val bundleLoad =
      phases.timeWith("plugin metadata: bundle cache load") {
        cancelIfRequested()
        bundleCache.map(_.load(orderedPluginFiles, includeDisabled, cancelIfRequested))
      }(load =>
        Vector(
          "status" -> load.map(_.status.toString).getOrElse("disabled"),
          "packages" -> load.flatMap(_.bundle).map(_.pluginIndex.packages.size).getOrElse(0),
          "uniqueTgis" -> load.flatMap(_.bundle).map(_.pluginTgiIndex.size).getOrElse(0),
          "tgiOccurrences" -> load.flatMap(_.bundle).map(_.pluginTgiIndex.occurrenceCount).getOrElse(0),
          "snapshotPackages" -> load.flatMap(_.bundle).map(_.packageSnapshots.size).getOrElse(0),
          "message" -> load.flatMap(_.message).getOrElse("")
        ).filter(_._2.toString.nonEmpty)
      )
    bundleLoad.flatMap(_.bundle) match
      case Some(bundle) =>
        progress(s"Plugin metadata bundle cache hit: ${bundle.pluginIndex.packages.size} packages; deriving menu definitions...")
        deriveFromLoadedMetadata(
          pluginIndex = bundle.pluginIndex,
          packageSnapshots = bundle.packageSnapshots,
          exemplarDiagnostics = bundle.exemplarDiagnostics,
          directoryStats = PluginDirectoryCacheStats(
            totalFiles = orderedPluginFiles.size,
            eligibleFiles = bundle.pluginIndex.packages.size,
            cacheHits = bundle.pluginIndex.packages.size,
            cacheMisses = 0,
            parsedFiles = 0,
            staleOrUnreadableRecords = 0
          ),
          exemplarStats = PluginExemplarMetadataCacheStats(
            eligiblePackages = bundle.packageSnapshots.size,
            cacheHits = bundle.packageSnapshots.size,
            cacheMisses = 0,
            parsedPackages = 0,
            staleOrUnreadableRecords = 0
          ),
          started = started,
          phases = phases,
          precomputedPluginTgi = Some(
            TimedValue(
              bundle.pluginTgiIndex,
              PerformanceSpan(
                "plugin metadata: plugin TGI index cache hit",
                Duration.Zero,
                Vector(
                  "uniqueTgis" -> bundle.pluginTgiIndex.size.toString,
                  "overwritten" -> overwrittenCount(bundle.pluginTgiIndex).toString
                )
              )
            )
          ),
          progress = progress,
          cancelIfRequested = cancelIfRequested
        )
      case None =>
        cancelIfRequested()
        buildFromPackageCaches(
          pluginFiles = orderedPluginFiles,
          includeDisabled = includeDisabled,
          parallelism = parallelism,
          directoryCache = directoryCache,
          exemplarCache = exemplarCache,
          metadataBundleCache = metadataBundleCache,
          started = started,
          phases = phases,
          progress = progress,
          cancelIfRequested = cancelIfRequested
        )

  private def buildFromPackageCaches(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      parallelism: Int,
      directoryCache: Option[PluginDirectoryCache],
      exemplarCache: Option[PluginExemplarMetadataCache],
      metadataBundleCache: Option[PluginMenuMetadataBundleCache],
      started: Long,
      phases: PerformanceSpanRecorder,
      progress: String => Unit,
      cancelIfRequested: () => Unit
  ): PluginMenuMetadataAnalysis =
    val directory = directoryCache.getOrElse(PluginDirectoryCache(parallelism = parallelism))
    val exemplars = exemplarCache.getOrElse(PluginExemplarMetadataCache(parallelism = parallelism))

    progress(s"Reading full plugin DBPF package metadata cache for ${pluginFiles.size} files...")
    val packageMetadata =
      phases.timeWith("plugin metadata: package cache refresh") {
        cancelIfRequested()
        PluginPackageMetadataCacheRefresh.refresh(
          files = pluginFiles,
          includeDisabled = includeDisabled,
          directoryCache = directory,
          exemplarCache = exemplars,
          parallelism = parallelism,
          progress = progress,
          cancelIfRequested = cancelIfRequested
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
    progress(
      s"Plugin directory cache: ${directoryResult.stats.cacheHits} hits, " +
        s"${directoryResult.stats.cacheMisses} misses; reading exemplar metadata..."
    )
    val tgiExecutor = Executors.newVirtualThreadPerTaskExecutor()
    val pluginTgiFuture =
      tgiExecutor.submit(new Callable[PluginMenuMetadataAnalysis.TimedValue[TgiIndex]]:
        override def call(): PluginMenuMetadataAnalysis.TimedValue[TgiIndex] =
          PluginMenuMetadataAnalysis.timed("plugin metadata: plugin TGI index") {
            cancelIfRequested()
            TgiIndex.fromPackages(directoryResult.index.packages)
          }(index => Vector("uniqueTgis" -> index.size, "overwritten" -> overwrittenCount(index)))
      )
    val exemplarResult =
      try
        cancelIfRequested()
        packageMetadata.exemplars
      catch
        case error: Throwable =>
          pluginTgiFuture.cancel(true)
          throw error
      finally tgiExecutor.shutdown()
    progress(
      s"Plugin exemplar cache: ${exemplarResult.stats.cacheHits} hits, " +
        s"${exemplarResult.stats.cacheMisses} misses; deriving menu definitions..."
    )
    val pluginTgiTimed =
      phases.timeWith("plugin metadata: plugin TGI index join") {
        cancelIfRequested()
        pluginTgiFuture.get()
      }(timed => timed.span.details)
    val bundleSave =
      phases.timeWith("plugin metadata: bundle cache save") {
        cancelIfRequested()
        metadataBundleCache match
          case Some(cache) =>
            cache.save(
              pluginFiles = pluginFiles,
              includeDisabled = includeDisabled,
              pluginIndex = directoryResult.index,
              pluginTgiIndex = pluginTgiTimed.value,
              packageSnapshots = exemplarResult.packageSnapshots,
              exemplarDiagnostics = exemplarResult.diagnostics
            )
          case None => Right(false)
      } {
        case Right(saved)  => Vector("status" -> metadataBundleCache.map(_ => if saved then "saved" else "skipped-incomplete").getOrElse("disabled"))
        case Left(message) => Vector("status" -> "failed", "message" -> message)
      }

    val metadata =
      deriveFromLoadedMetadata(
        pluginIndex = directoryResult.index,
        packageSnapshots = exemplarResult.packageSnapshots,
        exemplarDiagnostics = exemplarResult.diagnostics,
        directoryStats = directoryResult.stats,
        exemplarStats = exemplarResult.stats,
        started = started,
        phases = phases,
        precomputedPluginTgi = Some(pluginTgiTimed),
        progress = progress,
        cancelIfRequested = cancelIfRequested
      )

    bundleSave match
      case Right(_) => metadata
      case Left(message) =>
        metadata.copy(
          diagnostics = metadata.diagnostics :+
            ScanDiagnostic(
              metadataBundleCache.map(_.cachePath),
              ch.jevans.sc4menu.scan.DiagnosticSeverity.Warning,
              s"Could not save plugin metadata bundle cache: $message"
            )
        )

  private def deriveFromLoadedMetadata(
      pluginIndex: DbpfPackageIndexResult,
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      exemplarDiagnostics: Vector[ScanDiagnostic],
      directoryStats: PluginDirectoryCacheStats,
      exemplarStats: PluginExemplarMetadataCacheStats,
      started: Long,
      phases: PerformanceSpanRecorder,
      precomputedPluginTgi: Option[TimedValue[TgiIndex]] = None,
      progress: String => Unit,
      cancelIfRequested: () => Unit = () => ()
  ): PluginMenuMetadataAnalysis =
    cancelIfRequested()
    val pluginTgiTimed =
      precomputedPluginTgi.getOrElse {
        PluginMenuMetadataAnalysis.timed("plugin metadata: plugin TGI index") {
          cancelIfRequested()
          TgiIndex.fromPackages(pluginIndex.packages)
        }(index => Vector("uniqueTgis" -> index.size, "overwritten" -> overwrittenCount(index)))
      }
    val pluginTgiIndex = pluginTgiTimed.value
    cancelIfRequested()
    val resolvedSnapshots =
      phases.timeWith("plugin metadata: exemplar property resolution") {
        cancelIfRequested()
        ExemplarPropertyResolver.resolve(packageSnapshots, pluginTgiIndex)
      }(snapshots => Vector("packages" -> snapshots.size, "snapshots" -> snapshots.map(_._2.size).sum))
    val submenuFacts =
      phases.timeWith("plugin metadata: submenu facts") {
        cancelIfRequested()
        menuFacts(resolvedSnapshots)
      }(facts => Vector("packages" -> facts.size, "buttons" -> facts.map(_.submenuButtonCount).sum, "patches" -> facts.map(_.patchCohortCount).sum))
    val floraCycleIndex =
      phases.timeWith("plugin metadata: flora cycle index") {
        cancelIfRequested()
        FloraCycleIndex.fromSnapshots(resolvedSnapshots, pluginTgiIndex)
      }(_ => Vector.empty)
    val menuPackageIndex =
      phases.timeWith("plugin metadata: menu package index") {
        cancelIfRequested()
        DbpfPackageIndexResult(
          packages = submenuFacts.map(_.packageIndex),
          diagnostics = pluginIndex.diagnostics
        )
      }(index => Vector("packages" -> index.packages.size, "diagnostics" -> index.diagnostics.size))
    val menuTgiIndex =
      phases.timeWith("plugin metadata: menu TGI index") {
        cancelIfRequested()
        TgiIndex.fromPackages(menuPackageIndex.packages)
      }(index => Vector("uniqueTgis" -> index.size, "overwritten" -> overwrittenCount(index)))
    val elapsed = Duration.fromNanos(System.nanoTime() - started)

    PluginMenuMetadataAnalysis(
      pluginIndex = pluginIndex,
      pluginTgiIndex = pluginTgiIndex,
      packageSnapshots = packageSnapshots,
      menuPackageIndex = menuPackageIndex,
      menuTgiIndex = menuTgiIndex,
      submenuFacts = submenuFacts,
      floraCycleIndex = floraCycleIndex,
      directoryStats = directoryStats,
      exemplarStats = exemplarStats,
      diagnostics = pluginIndex.diagnostics ++ exemplarDiagnostics,
      elapsed = elapsed,
      phaseTimings = phases.result ++ Vector(pluginTgiTimed.span) ++ directoryStats.phaseTimings ++ exemplarStats.phaseTimings
    )

  def menuFacts(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])]
  ): Vector[SubmenuPackageFacts] =
    MenuDefinitionFacts.fromPackageSnapshots(packageSnapshots)

  private final case class TimedValue[A](value: A, span: PerformanceSpan)

  private def timed[A](label: String)(body: => A)(details: A => IterableOnce[(String, Any)]): TimedValue[A] =
    val started = System.nanoTime()
    val value = body
    val elapsed = Duration.fromNanos(System.nanoTime() - started)
    TimedValue(value, PerformanceSpan(label, elapsed, stringify(details(value))))

  private def stringify(values: IterableOnce[(String, Any)]): Vector[(String, String)] =
    values.iterator.map { case (key, value) => key -> String.valueOf(value) }.toVector

  private def overwrittenCount(index: TgiIndex): Int =
    index.occurrencesByTgi.valuesIterator.map(occurrences => math.max(0, occurrences.size - 1)).sum
