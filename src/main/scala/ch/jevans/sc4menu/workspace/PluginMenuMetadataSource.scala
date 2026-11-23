package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.cache.{
  PluginDirectoryCacheStats,
  PluginExemplarMetadataCacheStats
}
import ch.jevans.sc4menu.perf.PerformanceSpan
import ch.jevans.sc4menu.scan.{PluginFile, ScanDiagnostic}

final case class PluginMenuMetadataStatsView(
    directoryStats: PluginDirectoryCacheStats,
    exemplarStats: PluginExemplarMetadataCacheStats,
    summary: String
)

trait PluginMenuMetadataSource:
  def pluginPackageCount: Int
  def diagnostics: Vector[ScanDiagnostic]
  def statsView: PluginMenuMetadataStatsView
  def phaseTimings: Vector[PerformanceSpan]
  def isLoaded: Boolean
  def loadedMetadata: Option[PluginMenuMetadataAnalysis]
  def load(progress: String => Unit = _ => (), cancelIfRequested: () => Unit = () => ()): PluginMenuMetadataAnalysis

object PluginMenuMetadataSource:
  def eager(metadata: PluginMenuMetadataAnalysis): PluginMenuMetadataSource =
    EagerPluginMenuMetadataSource(metadata)

  def lazyFromStartupGraph(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      pluginPackageCountValue: Int,
      initialDiagnostics: Vector[ScanDiagnostic]
  ): PluginMenuMetadataSource =
    LazyPluginMenuMetadataSource(
      pluginFiles = pluginFiles,
      includeDisabled = includeDisabled,
      pluginPackageCountValue = pluginPackageCountValue,
      initialDiagnostics = initialDiagnostics
    )

private final case class EagerPluginMenuMetadataSource(metadata: PluginMenuMetadataAnalysis) extends PluginMenuMetadataSource:
  override def pluginPackageCount: Int = metadata.pluginIndex.packages.size
  override def diagnostics: Vector[ScanDiagnostic] = metadata.diagnostics
  override def statsView: PluginMenuMetadataStatsView =
    PluginMenuMetadataStatsView(
      directoryStats = metadata.directoryStats,
      exemplarStats = metadata.exemplarStats,
      summary =
        s"directory ${metadata.directoryStats.cacheHits} hits/${metadata.directoryStats.cacheMisses} misses, " +
          s"exemplars ${metadata.exemplarStats.cacheHits} hits/${metadata.exemplarStats.cacheMisses} misses"
    )
  override def phaseTimings: Vector[PerformanceSpan] = metadata.phaseTimings
  override def isLoaded: Boolean = true
  override def loadedMetadata: Option[PluginMenuMetadataAnalysis] = Some(metadata)
  override def load(progress: String => Unit, cancelIfRequested: () => Unit): PluginMenuMetadataAnalysis = metadata

private final class LazyPluginMenuMetadataSource(
    pluginFiles: Vector[PluginFile],
    includeDisabled: Boolean,
    pluginPackageCountValue: Int,
    initialDiagnostics: Vector[ScanDiagnostic]
) extends PluginMenuMetadataSource:
  @volatile private var loaded: Option[PluginMenuMetadataAnalysis] = None
  private val lock = new Object

  override def pluginPackageCount: Int =
    loaded.map(_.pluginIndex.packages.size).getOrElse(pluginPackageCountValue)

  override def diagnostics: Vector[ScanDiagnostic] =
    loaded.map(_.diagnostics).getOrElse(initialDiagnostics)

  override def statsView: PluginMenuMetadataStatsView =
    loaded match
      case Some(metadata) =>
        EagerPluginMenuMetadataSource(metadata).statsView
      case None =>
        PluginMenuMetadataStatsView(
          directoryStats = PluginDirectoryCacheStats(
            totalFiles = pluginFiles.size,
            eligibleFiles = pluginPackageCountValue,
            cacheHits = pluginPackageCountValue,
            cacheMisses = 0,
            parsedFiles = 0,
            staleOrUnreadableRecords = 0
          ),
          exemplarStats = PluginExemplarMetadataCacheStats(
            eligiblePackages = 0,
            cacheHits = 0,
            cacheMisses = 0,
            parsedPackages = 0,
            staleOrUnreadableRecords = 0
          ),
          summary = "startup graph cache hit; full metadata hydrates in the background"
        )

  override def phaseTimings: Vector[PerformanceSpan] =
    loaded.map(_.phaseTimings).getOrElse(Vector.empty)

  override def isLoaded: Boolean = loaded.nonEmpty
  override def loadedMetadata: Option[PluginMenuMetadataAnalysis] = loaded

  override def load(progress: String => Unit, cancelIfRequested: () => Unit): PluginMenuMetadataAnalysis =
    loaded match
      case Some(metadata) => metadata
      case None =>
        lock.synchronized {
          loaded match
            case Some(metadata) => metadata
            case None =>
              cancelIfRequested()
              progress("Hydrating full plugin metadata from bundle cache...")
              val metadata =
                PluginMenuMetadataAnalysis.build(
                  pluginFiles = pluginFiles,
                  includeDisabled = includeDisabled,
                  progress = progress,
                  cancelIfRequested = cancelIfRequested
                )
              loaded = Some(metadata)
              metadata
        }
