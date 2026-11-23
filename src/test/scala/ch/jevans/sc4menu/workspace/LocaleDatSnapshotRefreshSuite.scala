package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonResourceResolution,
  CoreMenuIconResolution,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuTopology,
  SubmenuPackageFacts
}
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{LocaleDatSnapshotRefresh, MenuBuilderSnapshot, PluginMenuMetadataAnalysis, PluginMenuMetadataSource}

import java.nio.file.Files
import scala.concurrent.duration.Duration

class LocaleDatSnapshotRefreshSuite extends munit.FunSuite:
  test("recognizes settings changes limited to UI language and locale DAT") {
    val base = AppConfig.Default.copy(
      uiLanguageTag = "en",
      localeDatFile = Some(java.nio.file.Path.of("/game/English/SimCityLocale.dat"))
    )
    val localeOnly = base.copy(
      uiLanguageTag = "de",
      localeDatFile = Some(java.nio.file.Path.of("/game/German/SimCityLocale.dat"))
    )

    assert(LocaleDatSnapshotRefresh.canRefreshLocaleOnly(base, localeOnly))
    assert(!LocaleDatSnapshotRefresh.canRefreshLocaleOnly(base, localeOnly.copy(pluginsFolder = java.nio.file.Path.of("/other/Plugins"))))
  }

  test("refresh scans only the configured locale DAT and preserves loaded core/plugin structures") {
    val root = Files.createTempDirectory("sc4-locale-refresh")
    val germanFolder = root.resolve("German")
    val germanLocale = germanFolder.resolve("SimCityLocale.dat")
    try
      Files.createDirectories(germanFolder)
      Files.write(germanLocale, Array[Byte](1, 2, 3))
      val baseConfig = AppConfig.Default.copy(
        pluginsFolder = root.resolve("Plugins"),
        gameDataFolder = Some(root),
        localeDatFile = Some(root.resolve("English").resolve("SimCityLocale.dat")),
        outputFolder = root.resolve("Plugins").resolve("zz_sc4-menu-builder"),
        canonicalTreeSourceFolder = None,
        buttonOverlaySourceFolder = None,
        uiLanguageTag = "en"
      )
      val snapshot = emptySnapshot(baseConfig)
      val nextConfig = baseConfig.copy(uiLanguageTag = "de", localeDatFile = Some(germanLocale))
      val progress = Vector.newBuilder[String]

      val refreshed = LocaleDatSnapshotRefresh.refresh(snapshot, nextConfig, message => progress += message)

      assertEquals(refreshed.config, nextConfig)
      assertEquals(refreshed.localeScan.files.map(_.path), Vector(germanLocale))
      assertEquals(progress.result(), Vector(I18n.text("startup.status.scanningLocaleResources")))
      assert(refreshed.coreGameScan.asInstanceOf[AnyRef] eq snapshot.coreGameScan.asInstanceOf[AnyRef])
      assert(refreshed.coreMenuIconIndex.asInstanceOf[AnyRef] eq snapshot.coreMenuIconIndex.asInstanceOf[AnyRef])
      assert(refreshed.pluginsScan.asInstanceOf[AnyRef] eq snapshot.pluginsScan.asInstanceOf[AnyRef])
      assert(refreshed.menuMetadataSource.asInstanceOf[AnyRef] eq snapshot.menuMetadataSource.asInstanceOf[AnyRef])
      assert(refreshed.assignmentIndex.asInstanceOf[AnyRef] eq snapshot.assignmentIndex.asInstanceOf[AnyRef])
    finally
      Files.deleteIfExists(germanLocale)
      Files.deleteIfExists(germanFolder)
      Files.deleteIfExists(root.resolve("Plugins").resolve("zz_sc4-menu-builder"))
      Files.deleteIfExists(root.resolve("Plugins"))
      Files.deleteIfExists(root)
  }

  private def emptySnapshot(config: AppConfig): MenuBuilderSnapshot =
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
      config = config,
      coreGameScan = emptyScan,
      localeScan = emptyScan,
      coreMenuIconIndex = emptyIndex,
      coreMenuIcons = CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
      pluginsScan = emptyScan,
      menuMetadataSource = PluginMenuMetadataSource.eager(metadata),
      submenuIndex = emptyIndex,
      submenuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty[SubmenuPackageFacts],
      buttonTexts = ButtonResourceResolution(Vector.empty, Vector.empty),
      buttonIcons = ButtonIconResolution(Vector.empty, Vector.empty),
      assignmentIndex = MenuAssignmentIndex.Empty,
      canonicalTree = None,
      topology = MenuTopology.fromFacts(Vector.empty),
      elapsed = Duration.Zero
    )
end LocaleDatSnapshotRefreshSuite
