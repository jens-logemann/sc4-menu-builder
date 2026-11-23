package ch.jevans.sc4menu.config

import ch.jevans.sc4menu.config.SettingsPathDiscovery
import ch.jevans.sc4menu.i18n.UiLanguage

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.jdk.CollectionConverters.*

class SettingsPathDiscoverySuite extends munit.FunSuite:
  test("detects common Plugins, GOG game data, locale, canonical tree, and overlay candidates") {
    val root = Files.createTempDirectory("sc4-settings-discovery")
    try
      val plugins = Files.createDirectories(root.resolve("Users").resolve("Mayor").resolve("Documents").resolve("SimCity 4").resolve("Plugins"))
      val gameData =
        Files.createDirectories(
          root.resolve("Program Files (x86)")
            .resolve("GOG Galaxy")
            .resolve("Games")
            .resolve("SimCity 4 Deluxe Edition")
        )
      createCoreDatFiles(gameData)
      val locale = Files.createDirectories(gameData.resolve("English")).resolve("SimCityLocale.dat")
      Files.writeString(locale, "locale")
      val collection =
        Files.createDirectories(
          root.resolve("SimCity 4 Modding")
            .resolve("Mods")
            .resolve("899-submenus")
            .resolve("Scoty_SubMenus_Collection_3")
        )
      val canonical = Files.createDirectories(collection.resolve("scoty_Submenus_Gen"))
      val mask = Files.createDirectories(collection.resolve("Scoty_Submenus_Mask"))

      val discovered = SettingsPathDiscovery.discoverKnownCandidates(Vector(root))

      assertEquals(discovered.pluginsFolder, Some(plugins))
      assertEquals(discovered.gameDataFolder, Some(gameData))
      assertEquals(discovered.localeDatFile, Some(locale))
      assertEquals(discovered.canonicalTreeSourceFolder, Some(canonical))
      assertEquals(discovered.buttonOverlaySourceFolder, Some(mask))
    finally
      deleteTree(root)
  }

  test("detects Steam game-data candidates") {
    val root = Files.createTempDirectory("sc4-settings-discovery")
    try
      val gameData =
        Files.createDirectories(
          root.resolve("Program Files")
            .resolve("Steam")
            .resolve("steamapps")
            .resolve("common")
            .resolve("SimCity 4 Deluxe")
        )
      createCoreDatFiles(gameData)

      val discovered = SettingsPathDiscovery.discoverKnownCandidates(Vector(root))

      assertEquals(discovered.gameDataFolder, Some(gameData))
    finally
      deleteTree(root)
  }

  test("selects JVM language Locale DAT without inferring UI language from SC4 folders") {
    val previousLocale = Locale.getDefault
    val root = Files.createTempDirectory("sc4-settings-discovery")
    Locale.setDefault(Locale.forLanguageTag("de-CH"))
    try
      val gameData =
        Files.createDirectories(
          root.resolve("Program Files")
            .resolve("Steam")
            .resolve("steamapps")
            .resolve("common")
            .resolve("SimCity 4 Deluxe")
        )
      createCoreDatFiles(gameData)
      Files.writeString(Files.createDirectories(gameData.resolve("English")).resolve(UiLanguage.LocaleDatFileName), "locale")
      val locale = Files.createDirectories(gameData.resolve("German")).resolve(UiLanguage.LocaleDatFileName)
      Files.writeString(locale, "locale")

      val discovered = SettingsPathDiscovery.discoverKnownCandidates(Vector(root))

      assertEquals(discovered.gameDataFolder, Some(gameData))
      assertEquals(discovered.localeDatFile, Some(locale))
    finally
      Locale.setDefault(previousLocale)
      deleteTree(root)
  }

  test("bounded root scan finds non-standard locations beneath the selected root") {
    val root = Files.createTempDirectory("sc4-settings-discovery")
    try
      val plugins = Files.createDirectories(root.resolve("Games").resolve("MayorData").resolve("Plugins"))
      val gameData = Files.createDirectories(root.resolve("Games").resolve("SC4").resolve("Install"))
      createCoreDatFiles(gameData)
      val locale = Files.createDirectories(gameData.resolve("English")).resolve("SimCityLocale.dat")
      Files.writeString(locale, "locale")
      val collection = Files.createDirectories(root.resolve("Modding").resolve("Scoty_SubMenus_Collection_3"))
      val canonical = Files.createDirectories(collection.resolve("scoty_Submenus_Gen"))
      val mask = Files.createDirectories(collection.resolve("Scoty_Submenus_Mask"))
      Files.createDirectories(collection.resolve("Scoty_SubMenus_Collection"))

      val discovered = SettingsPathDiscovery.discoverFromRoot(root)

      assertEquals(discovered.pluginsFolder, Some(plugins))
      assertEquals(discovered.gameDataFolder, Some(gameData))
      assertEquals(discovered.localeDatFile, Some(locale))
      assertEquals(discovered.canonicalTreeSourceFolder, Some(canonical))
      assertEquals(discovered.buttonOverlaySourceFolder, Some(mask))
      assert(discovered.diagnostics.exists(_.startsWith("Checked ")))
    finally
      deleteTree(root)
  }

  test("canonical collection parent resolves to generated tree child and overlay source") {
    val root = Files.createTempDirectory("sc4-settings-discovery")
    try
      val collection = Files.createDirectories(root.resolve("Scoty_SubMenus_Collection_3"))
      val canonical = Files.createDirectories(collection.resolve("scoty_Submenus_Gen"))
      val mask = Files.createDirectories(collection.resolve("Scoty_Submenus_Mask"))

      assertEquals(SettingsPathDiscovery.canonicalTreeSourceFor(collection), Some(canonical))
      assertEquals(SettingsPathDiscovery.buttonOverlaySourceFor(collection), Some(mask))
    finally
      deleteTree(root)
  }

  test("auto-detect finds collection folders directly under the selected root") {
    val root = Files.createTempDirectory("sc4-settings-discovery")
    try
      val collection = Files.createDirectories(root.resolve("Scoty_SubMenus_Collection_3"))
      val canonical = Files.createDirectories(collection.resolve("scoty_Submenus_Gen"))
      val mask = Files.createDirectories(collection.resolve("Scoty_Submenus_Mask"))
      Files.createDirectories(collection.resolve("Scoty_SubMenus_Collection"))

      val discovered = SettingsPathDiscovery.discoverKnownCandidates(Vector(root))

      assertEquals(discovered.canonicalTreeSourceFolder, Some(canonical))
      assertEquals(discovered.buttonOverlaySourceFolder, Some(mask))
    finally
      deleteTree(root)
  }

  private def createCoreDatFiles(gameData: Path): Unit =
    (1 to 5).foreach(index => Files.writeString(gameData.resolve(s"SimCity_$index.dat"), "dat"))

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
end SettingsPathDiscoverySuite
