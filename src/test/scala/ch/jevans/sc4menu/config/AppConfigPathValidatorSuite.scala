package ch.jevans.sc4menu.config

import ch.jevans.sc4menu.config.{AppConfig, AppConfigPathValidator}

import java.nio.file.Files

class AppConfigPathValidatorSuite extends munit.FunSuite:
  test("reports load-blocking configured paths that are no longer available") {
    val root = Files.createTempDirectory("sc4-menu-builder-paths")
    try
      val plugins = root.resolve("Plugins")
      val game = root.resolve("Game")
      val locale = game.resolve("English").resolve("SimCityLocale.dat")
      val config = AppConfig.Default.copy(
        pluginsFolder = plugins,
        gameDataFolder = Some(game),
        localeDatFile = Some(locale),
        outputFolder = plugins.resolve("899-submenus").resolve("zz_sc4-menu-builder")
      )

      val issues = AppConfigPathValidator.loadBlockingIssues(config)

      assertEquals(issues.map(_.label), Vector("Plugins folder", "Core game data folder", "Locale DAT file"))
      assert(issues.forall(_.message.contains("was not found")))
    finally
      Files.deleteIfExists(root)
  }

  test("does not require the output folder for loading") {
    val root = Files.createTempDirectory("sc4-menu-builder-paths")
    try
      val plugins = Files.createDirectories(root.resolve("Plugins"))
      val game = Files.createDirectories(root.resolve("Game"))
      val localeDir = Files.createDirectories(game.resolve("English"))
      val locale = Files.createFile(localeDir.resolve("SimCityLocale.dat"))
      val config = AppConfig.Default.copy(
        pluginsFolder = plugins,
        gameDataFolder = Some(game),
        localeDatFile = Some(locale),
        outputFolder = plugins.resolve("missing-output").resolve("zz_sc4-menu-builder")
      )

      assertEquals(AppConfigPathValidator.loadBlockingIssues(config), Vector.empty)
    finally
      deleteRecursively(root)
  }

  private def deleteRecursively(path: java.nio.file.Path): Unit =
    if Files.exists(path) then
      val stream = Files.walk(path)
      try
        stream
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally stream.close()
end AppConfigPathValidatorSuite
