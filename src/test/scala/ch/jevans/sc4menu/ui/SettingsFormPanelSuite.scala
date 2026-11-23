package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig

import java.nio.file.{Files, Path}
import javax.swing.JTextField
import scala.jdk.CollectionConverters.*

class SettingsFormPanelSuite extends munit.FunSuite:
  test("readConfig normalizes collection parent and default output folder") {
    val root = Files.createTempDirectory("sc4-settings-form")
    try
      val plugins = Files.createDirectories(root.resolve("Plugins"))
      val collection = Files.createDirectories(root.resolve("Scoty_SubMenus_Collection_3"))
      val canonical = Files.createDirectories(collection.resolve("scoty_Submenus_Gen"))
      val overlay = Files.createDirectories(collection.resolve("Scoty_Submenus_Mask"))
      val base = AppConfig.Default.copy(
        pluginsFolder = root.resolve("old-plugins"),
        outputFolder = root.resolve("old-output"),
        canonicalTreeSourceFolder = None,
        buttonOverlaySourceFolder = None
      )
      val fields = SettingsPathDiscoveryUi.Fields(
        language = UiLanguageSelection.combo(base.uiLanguageTag),
        plugins = JTextField(plugins.toString),
        gameData = JTextField(""),
        localeDat = JTextField(""),
        output = JTextField(""),
        canonicalTree = JTextField(collection.toString),
        buttonOverlaySource = JTextField("")
      )

      val result = SettingsFormPanel.readConfig(base, fields).toOption.get

      assertEquals(result.pluginsFolder, plugins)
      assertEquals(result.outputFolder, AppConfig.suggestedOutputFolder(plugins))
      assertEquals(result.canonicalTreeSourceFolder, Some(canonical))
      assertEquals(result.buttonOverlaySourceFolder, Some(overlay))
    finally
      deleteTree(root)
  }

  private def deleteTree(path: Path): Unit =
    if Files.exists(path) then
      val stream = Files.walk(path)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
end SettingsFormPanelSuite
