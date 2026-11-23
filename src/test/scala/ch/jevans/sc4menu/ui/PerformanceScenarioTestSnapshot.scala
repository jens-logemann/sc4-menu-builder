package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.{ButtonIconResolution, ButtonResourceResolution, CoreMenuIconResolution, FloraCycleIndex, MenuAssignmentIndex, MenuTopology}
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}
import java.nio.file.Path
import scala.concurrent.duration.Duration

private[ui] object PerformanceScenarioTestSnapshot:
  def snapshot(
      root: Path,
      pluginsScan: PluginScanResult = PluginScanResult(Vector.empty, Vector.empty)
  ): MenuBuilderSnapshot =
    val emptyIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val emptyScan = PluginScanResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(
      pluginIndex = emptyIndex,
      pluginTgiIndex = TgiIndex.Empty,
      packageSnapshots = Vector.empty,
      menuPackageIndex = emptyIndex,
      menuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
    MenuBuilderSnapshot(
      AppConfig.Default.copy(
        pluginsFolder = root,
        outputFolder = root.resolve("899-submenus").resolve("zz_sc4-menu-builder"),
        gameDataFolder = Some(root),
        localeDatFile = Some(root.resolve("SimCityLocale.dat")),
        canonicalTreeSourceFolder = None
      ),
      emptyScan,
      emptyScan,
      emptyIndex,
      CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
      pluginsScan,
      PluginMenuMetadataSource.eager(metadata),
      emptyIndex,
      TgiIndex.Empty,
      Vector.empty,
      ButtonResourceResolution(Vector.empty, Vector.empty),
      ButtonIconResolution(Vector.empty, Vector.empty),
      MenuAssignmentIndex.Empty,
      None,
      MenuTopology.fromFacts(Vector.empty),
      Duration.Zero
    )
