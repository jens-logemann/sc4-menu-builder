package ch.jevans.sc4menu.config

import ch.jevans.sc4menu.config.{AppConfig, UiPreferences, UiSearchPreferences}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class AppConfigSuite extends munit.FunSuite:
  test("suggested output folder uses direct generated folder before legacy nested folder") {
    val root = Files.createTempDirectory("sc4-app-config")
    try
      val plugins = Files.createDirectories(root.resolve("Plugins"))
      val direct = Files.createDirectories(plugins.resolve(AppConfig.OutputFolderName))
      Files.createDirectories(plugins.resolve("899-submenus").resolve(AppConfig.OutputFolderName))

      assertEquals(AppConfig.suggestedOutputFolder(plugins), direct)
    finally
      deleteTree(root)
  }

  test("suggested output folder falls back to existing legacy nested folder") {
    val root = Files.createTempDirectory("sc4-app-config")
    try
      val plugins = Files.createDirectories(root.resolve("Plugins"))
      val legacy = Files.createDirectories(plugins.resolve("899-submenus").resolve(AppConfig.OutputFolderName))

      assertEquals(AppConfig.suggestedOutputFolder(plugins), legacy)
    finally
      deleteTree(root)
  }

  test("suggested output folder scans for generated folder below Plugins") {
    val root = Files.createTempDirectory("sc4-app-config")
    try
      val plugins = Files.createDirectories(root.resolve("Plugins"))
      val nested = Files.createDirectories(plugins.resolve("menus").resolve("generated").resolve(AppConfig.OutputFolderName))

      assertEquals(AppConfig.suggestedOutputFolder(plugins), nested)
    finally
      deleteTree(root)
  }

  test("suggested output folder defaults to direct generated folder and can create it") {
    val root = Files.createTempDirectory("sc4-app-config")
    try
      val plugins = Files.createDirectories(root.resolve("Plugins"))
      val output = AppConfig.suggestedOutputFolder(plugins)

      assertEquals(output, plugins.resolve(AppConfig.OutputFolderName))
      assertEquals(AppConfig.ensureOutputFolder(output), Right(()))
      assert(Files.isDirectory(output))
    finally
      deleteTree(root)
  }

  test("default output check accepts current and legacy generated output folders") {
    val plugins = Path.of("/tmp/Plugins")

    assert(AppConfig.isDefaultOutputFolder(AppConfig.defaultOutputFolder(plugins), plugins))
    assert(AppConfig.isDefaultOutputFolder(AppConfig.legacyDefaultOutputFolder(plugins), plugins))
    assert(!AppConfig.isDefaultOutputFolder(plugins.resolve("custom-output"), plugins))
  }

  test("aligns a standard Locale DAT path with the configured UI language") {
    val root = Files.createTempDirectory("sc4-menu-config")
    try
      val gameData = Files.createDirectories(root.resolve("Game"))
      val englishLocale = writeLocale(gameData, "English")
      val germanLocale = writeLocale(gameData, "German")
      val config = AppConfig.Default.copy(
        gameDataFolder = Some(gameData),
        localeDatFile = Some(englishLocale),
        uiLanguageTag = "de"
      )

      assertEquals(AppConfig.localeDatForUiLanguageIfStandardMismatch(config), Some(germanLocale))
      assertEquals(AppConfig.alignedStandardLocaleDatWithUiLanguage(config).localeDatFile, Some(germanLocale))
    finally
      deleteTree(root)
  }

  test("preserves custom Locale DAT paths even when their folder name looks language-like") {
    val root = Files.createTempDirectory("sc4-menu-config")
    try
      val gameData = Files.createDirectories(root.resolve("Game"))
      writeLocale(gameData, "English")
      writeLocale(gameData, "German")
      val customLocale = writeLocale(Files.createDirectories(root.resolve("CustomGameData")), "English")
      val config = AppConfig.Default.copy(
        gameDataFolder = Some(gameData),
        localeDatFile = Some(customLocale),
        uiLanguageTag = "de"
      )

      assertEquals(AppConfig.localeDatForUiLanguageIfStandardMismatch(config), None)
      assertEquals(AppConfig.alignedStandardLocaleDatWithUiLanguage(config).localeDatFile, Some(customLocale))
    finally
      deleteTree(root)
  }

  test("preserves the current standard Locale DAT when the matching language DAT is unavailable") {
    val root = Files.createTempDirectory("sc4-menu-config")
    try
      val gameData = Files.createDirectories(root.resolve("Game"))
      val englishLocale = writeLocale(gameData, "English")
      val config = AppConfig.Default.copy(
        gameDataFolder = Some(gameData),
        localeDatFile = Some(englishLocale),
        uiLanguageTag = "de"
      )

      assertEquals(AppConfig.localeDatForUiLanguageIfStandardMismatch(config), None)
      assertEquals(AppConfig.alignedStandardLocaleDatWithUiLanguage(config).localeDatFile, Some(englishLocale))
    finally
      deleteTree(root)
  }

  test("UI default reset preserves dismissed tutorial topics") {
    val current = UiPreferences.Default.copy(
      mainDividerLocation = Some(420),
      selectedMainTab = Some("export"),
      searches = UiSearchPreferences(tree = "flora", entries = "seasonal"),
      dismissedHelpTopics = Set("welcome", "entries")
    )

    assertEquals(
      UiPreferences.defaultPreservingHelpTopics(current),
      UiPreferences.Default.copy(dismissedHelpTopics = Set("welcome", "entries"))
    )
  }

  test("tutorial reset clears only dismissed tutorial topics") {
    val current = UiPreferences.Default.copy(
      mainDividerLocation = Some(420),
      selectedMainTab = Some("export"),
      searches = UiSearchPreferences(tree = "flora", entries = "seasonal"),
      dismissedHelpTopics = Set("welcome", "entries")
    )

    assertEquals(
      UiPreferences.resetHelpTopics(current),
      current.copy(dismissedHelpTopics = Set.empty)
    )
  }

  private def writeLocale(gameData: Path, folder: String): Path =
    val locale = Files.createDirectories(gameData.resolve(folder)).resolve("SimCityLocale.dat")
    Files.writeString(locale, "locale")
    locale

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
end AppConfigSuite
