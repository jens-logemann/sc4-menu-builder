package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, DiscoveredSettingsPaths, SettingsPathDiscovery}
import ch.jevans.sc4menu.i18n.{I18n, UiLanguage}

import java.nio.file.{Files, InvalidPathException, Path}
import javax.swing.{JButton, JComboBox, JLabel, JTextField, SwingWorker}
import scala.util.control.NonFatal

object SettingsPathDiscoveryUi:
  final case class Fields(
      language: JComboBox[UiLanguage],
      plugins: JTextField,
      gameData: JTextField,
      localeDat: JTextField,
      output: JTextField,
      canonicalTree: JTextField,
      buttonOverlaySource: JTextField
  )

  def installAutoDetect(
      owner: java.awt.Window,
      config: () => AppConfig,
      detect: JButton,
      status: JLabel,
      fields: Fields
  ): Unit =
    detect.addActionListener { _ =>
      chooseSearchRoot(owner, config()).foreach { root =>
        start(root, detect, status, fields)
      }
    }

  def normalizeCanonicalSelection(fields: Fields): Unit =
    currentPath(fields.canonicalTree).foreach { selected =>
      val canonical = SettingsPathDiscovery.canonicalTreeSourceFor(selected)
      canonical.foreach(path => fields.canonicalTree.setText(path.toString))
      if fields.buttonOverlaySource.getText.trim.isEmpty then
        SettingsPathDiscovery.buttonOverlaySourceFor(selected)
          .orElse(canonical.flatMap(SettingsPathDiscovery.buttonOverlaySourceFor))
          .foreach(path => fields.buttonOverlaySource.setText(path.toString))
    }

  private def chooseSearchRoot(owner: java.awt.Window, config: AppConfig): Option[Path] =
    NativeFileChooser.chooseDirectory(
      owner,
      I18n.text("settings.discovery.chooseRoot.title"),
      Some(config.pluginsFolder).flatMap(path => Option(path.getRoot)).orElse(pathFromString(System.getProperty("user.home", "")))
    )

  private def start(root: Path, detect: JButton, status: JLabel, fields: Fields): Unit =
    detect.setEnabled(false)
    status.setText(I18n.text("settings.discovery.searching", root))
    val worker = new SwingWorker[DiscoveredSettingsPaths, Unit]:
      override def doInBackground(): DiscoveredSettingsPaths =
        SettingsPathDiscovery.discoverFromRoot(root)

      override def done(): Unit =
        detect.setEnabled(true)
        try
          val discovered = get()
          applyDiscoveredSettings(discovered, fields)
          status.setText(summary(discovered))
          status.setToolTipText(tooltip(discovered))
        catch
          case error: InterruptedException =>
            Thread.currentThread().interrupt()
            showFailure(status, error)
          case NonFatal(error) =>
            showFailure(status, Option(error.getCause).filter(_ != null).getOrElse(error))
    worker.execute()

  private def applyDiscoveredSettings(discovered: DiscoveredSettingsPaths, fields: Fields): Unit =
    val previousPlugins = currentPath(fields.plugins)
    discovered.pluginsFolder.foreach { path =>
      fields.plugins.setText(path.toString)
      val previousOutput = fields.output.getText.trim
      val shouldResetOutput =
        previousOutput.isEmpty || previousPlugins.exists(old => pathFromString(previousOutput).exists(AppConfig.isDefaultOutputFolder(_, old)))
      if shouldResetOutput then fields.output.setText(AppConfig.suggestedOutputFolder(path).toString)
    }
    discovered.gameDataFolder.foreach { path =>
      fields.gameData.setText(path.toString)
      val selectedLocale = UiLanguageSelection.selectedLanguage(fields.language).preferredLocaleDatFile(path)
      val locale =
        Some(selectedLocale).filter(Files.isRegularFile(_))
          .orElse(discovered.localeDatFile)
          .orElse(Some(AppConfig.defaultLocaleDatFile(path)).filter(Files.isRegularFile(_)))
      locale.foreach(found => fields.localeDat.setText(found.toString))
    }
    if discovered.gameDataFolder.isEmpty then
      discovered.localeDatFile.foreach(path => fields.localeDat.setText(path.toString))
    discovered.canonicalTreeSourceFolder.foreach(path => fields.canonicalTree.setText(path.toString))
    discovered.buttonOverlaySourceFolder.foreach(path => fields.buttonOverlaySource.setText(path.toString))

  private def summary(discovered: DiscoveredSettingsPaths): String =
    val labels = Vector(
      discovered.pluginsFolder.map(_ => I18n.text("settings.discovery.found.plugins")),
      discovered.gameDataFolder.map(_ => I18n.text("settings.discovery.found.gameData")),
      discovered.localeDatFile.map(_ => I18n.text("settings.discovery.found.localeDat")),
      discovered.canonicalTreeSourceFolder.map(_ => I18n.text("settings.discovery.found.canonicalTree")),
      discovered.buttonOverlaySourceFolder.map(_ => I18n.text("settings.discovery.found.buttonOverlays"))
    ).flatten
    if labels.isEmpty then I18n.text("settings.discovery.none")
    else I18n.text("settings.discovery.detected", labels.mkString(", "))

  private def tooltip(discovered: DiscoveredSettingsPaths): String =
    HtmlTooltips.rich(
      title = I18n.text("settings.discovery.tooltip.detectedTitle"),
      facts = Vector(
        I18n.text("settings.path.plugins.label") -> discovered.pluginsFolder.map(_.toString).getOrElse(I18n.text("common.notFound")),
        I18n.text("settings.path.gameData.label") -> discovered.gameDataFolder.map(_.toString).getOrElse(I18n.text("common.notFound")),
        I18n.text("settings.path.localeDat.label") -> discovered.localeDatFile.map(_.toString).getOrElse(I18n.text("common.notFound")),
        I18n.text("settings.path.canonicalTree.label") -> discovered.canonicalTreeSourceFolder.map(_.toString).getOrElse(I18n.text("common.notFound")),
        I18n.text("settings.path.buttonOverlay.label") -> discovered.buttonOverlaySourceFolder.map(_.toString).getOrElse(I18n.text("common.notFound"))
      ),
      notes = discovered.diagnostics
    )

  private def showFailure(status: JLabel, error: Throwable): Unit =
    val message = Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
    status.setText(I18n.text("settings.discovery.failed", message))
    status.setToolTipText(HtmlTooltips.simple(I18n.text("settings.discovery.failed.title"), message))

  private def currentPath(target: JTextField): Option[Path] =
    pathFromString(target.getText)

  private def pathFromString(value: String): Option[Path] =
    try Option(value.trim).filter(_.nonEmpty).map(Path.of(_))
    catch case _: InvalidPathException => None
end SettingsPathDiscoveryUi
