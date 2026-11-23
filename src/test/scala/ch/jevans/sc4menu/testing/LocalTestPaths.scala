package ch.jevans.sc4menu.testing

import ch.jevans.sc4menu.config.{AppConfig, SettingsPathDiscovery}

import java.nio.file.Path

object LocalTestPaths:
  private lazy val discovered = SettingsPathDiscovery.discoverDefaults()

  def floraPatchSamples: Option[Path] =
    configuredPath("sc4.test.floraPatchSamples", "SC4_TEST_FLORA_PATCH_SAMPLES")

  def pluginsFolder: Path =
    configuredPath("sc4.test.plugins", "SC4_TEST_PLUGINS")
      .orElse(discovered.pluginsFolder)
      .getOrElse(AppConfig.Default.pluginsFolder)

  def gameDataFolder: Path =
    configuredPath("sc4.test.gameData", "SC4_TEST_GAME_DATA")
      .orElse(discovered.gameDataFolder)
      .getOrElse(AppConfig.DefaultGameDataFolder)

  def localeDatFile: Path =
    configuredPath("sc4.test.localeDat", "SC4_TEST_LOCALE_DAT")
      .orElse(discovered.localeDatFile)
      .getOrElse(AppConfig.defaultLocaleDatFile(gameDataFolder))

  def plugin(relativePath: String): Path =
    pluginsFolder.resolve(relativePath)

  private def configuredPath(systemProperty: String, environmentVariable: String): Option[Path] =
    sys.props
      .get(systemProperty)
      .orElse(sys.env.get(environmentVariable))
      .map(_.trim)
      .filter(_.nonEmpty)
      .map(Path.of(_))
end LocalTestPaths
