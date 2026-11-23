package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.i18n.I18n

import java.awt.{Dimension, GraphicsEnvironment, GridBagConstraints, GridBagLayout, Insets, Window}
import java.nio.file.{InvalidPathException, Path}
import javax.swing.*

final class SettingsFormPanel(
    owner: Window,
    configProvider: () => AppConfig,
    intro: Option[JComponent] = None
) extends JPanel(GridBagLayout()):
  private val initialConfig = configProvider()
  private val language = UiLanguageSelection.combo(initialConfig.uiLanguageTag)
  private val plugins = JTextField(initialConfig.pluginsFolder.toString, 34)
  private val gameData = JTextField(initialConfig.gameDataFolder.map(_.toString).getOrElse(""), 34)
  private val localeDat = JTextField(initialConfig.localeDatFile.map(_.toString).getOrElse(""), 34)
  private val output = JTextField(initialConfig.outputFolder.toString, 34)
  private val canonicalTree = JTextField(initialConfig.canonicalTreeSourceFolder.map(_.toString).getOrElse(""), 34)
  private val buttonOverlaySource = JTextField(initialConfig.buttonOverlaySourceFolder.map(_.toString).getOrElse(""), 34)
  private val fields =
    SettingsPathDiscoveryUi.Fields(language, plugins, gameData, localeDat, output, canonicalTree, buttonOverlaySource)

  setBorder(BorderFactory.createEmptyBorder(18, 20, 12, 20))
  build()

  def readConfig(): Either[String, AppConfig] =
    SettingsFormPanel.readConfig(configProvider(), fields)

  def scrollPane: JScrollPane =
    SettingsFormPanel.scrollPane(this)

  private def build(): Unit =
    intro.foreach { component =>
      val c = GridBagConstraints()
      c.gridx = 0
      c.gridy = 0
      c.gridwidth = 3
      c.anchor = GridBagConstraints.WEST
      c.fill = GridBagConstraints.HORIZONTAL
      c.weightx = 1.0
      c.insets = Insets(0, 2, 16, 2)
      add(component, c)
    }

    language.addActionListener(_ => updateLocaleDatForSelectedLanguage(force = false))
    addLanguageRow(0)
    addAutoDetectRow(1)
    addPathRow(
      2,
      "plugins",
      plugins,
      () =>
        if chooseDirectory(plugins) && output.getText.trim.isEmpty then
          output.setText(AppConfig.suggestedOutputFolder(Path.of(plugins.getText.trim)).toString)
    )
    addPathRow(
      3,
      "gameData",
      gameData,
      () =>
        if chooseDirectory(gameData) then
          updateLocaleDatForSelectedLanguage(force = localeDat.getText.trim.isEmpty)
    )
    addPathRow(4, "localeDat", localeDat, () => chooseFile(localeDat))
    addPathRow(5, "output", output, () => chooseDirectory(output))
    addPathRow(
      6,
      "canonicalTree",
      canonicalTree,
      () =>
        if chooseDirectory(canonicalTree) then
          SettingsPathDiscoveryUi.normalizeCanonicalSelection(fields)
    )
    addPathRow(7, "buttonOverlay", buttonOverlaySource, () => chooseDirectory(buttonOverlaySource))

  private def addLanguageRow(row: Int): Unit =
    val c = rowConstraints(row)
    c.gridx = 0
    add(UiDialogSupport.labelFor(I18n.text("settings.language.label"), language), c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.HORIZONTAL
    language.setMinimumSize(Dimension(280, language.getPreferredSize.height))
    add(language, c)

  private def addPathRow(row: Int, key: String, field: JTextField, onBrowse: () => Unit): Unit =
    val label = I18n.text(s"settings.path.$key.label")
    val pathTooltip = HtmlTooltips.simple(
      I18n.text(s"settings.path.$key.tooltip.title"),
      I18n.text(s"settings.path.$key.tooltip.text")
    )
    val c = rowConstraints(row)
    c.gridx = 0
    val pathLabel = UiDialogSupport.labelFor(label, field)
    pathLabel.setToolTipText(pathTooltip)
    add(pathLabel, c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.HORIZONTAL
    field.setMinimumSize(Dimension(280, field.getPreferredSize.height))
    UiDialogSupport.setAccessible(field, label, HtmlTooltips.plainText(pathTooltip))
    field.setToolTipText(pathTooltip)
    add(field, c)
    c.gridx = 2
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    val browse = JButton(I18n.text("common.browse"))
    UiDialogSupport.setAccessible(browse, I18n.text("settings.path.browse.accessible", label), I18n.text("settings.path.browse.tooltip"))
    browse.setToolTipText(HtmlTooltips.simple(I18n.text("settings.path.browse.accessible", label), I18n.text("settings.path.browse.tooltip")))
    browse.addActionListener(_ => onBrowse())
    add(browse, c)

  private def addAutoDetectRow(row: Int): Unit =
    val c = rowConstraints(row)
    c.insets = Insets(10, 4, 8, 4)
    c.gridx = 0
    add(JLabel(I18n.text("settings.discovery.label")), c)
    val detectStatus = JLabel(I18n.text("settings.discovery.status.chooseRoot"))
    detectStatus.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("settings.discovery.tooltip.title"),
        I18n.text("settings.discovery.tooltip.text")
      )
    )
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.HORIZONTAL
    add(detectStatus, c)
    val detect = JButton(I18n.text("settings.discovery.button"))
    UiDialogSupport.setAccessible(detect, I18n.text("settings.discovery.button.accessible"), I18n.text("settings.discovery.button.tooltip"))
    detect.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("settings.discovery.tooltip.title"),
        I18n.text("settings.discovery.button.tooltip")
      )
    )
    SettingsPathDiscoveryUi.installAutoDetect(owner, configProvider, detect, detectStatus, fields)
    c.gridx = 2
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    add(detect, c)

  private def rowConstraints(row: Int): GridBagConstraints =
    val c = GridBagConstraints()
    c.gridy = row + intro.size
    c.insets = Insets(4, 4, 4, 4)
    c.anchor = GridBagConstraints.WEST
    c

  private def gameDataPathFromField: Option[Path] =
    pathFromString(gameData.getText)

  private def localeDatIsAutoManaged: Boolean =
    val text = localeDat.getText.trim
    if text.isEmpty then true
    else
      try
        val path = Path.of(text)
        gameDataPathFromField.exists(AppConfig.isStandardLocaleDatFile(path, _)) ||
          initialConfig.gameDataFolder.exists(AppConfig.isStandardLocaleDatFile(path, _))
      catch case _: InvalidPathException => false

  private def updateLocaleDatForSelectedLanguage(force: Boolean): Unit =
    gameDataPathFromField.foreach { gameDataFolder =>
      if force || localeDatIsAutoManaged then
        val selected = UiLanguageSelection.selectedLanguage(language)
        localeDat.setText(selected.preferredLocaleDatFile(gameDataFolder).toString)
    }

  private def chooseDirectory(target: JTextField): Boolean =
    choosePath(target, NativeFileChooser.chooseDirectory(owner, I18n.text("common.chooseFolder"), currentPath(target)))

  private def chooseFile(target: JTextField): Boolean =
    choosePath(target, NativeFileChooser.openFile(owner, I18n.text("common.chooseFile"), initial = currentPath(target)))

  private def choosePath(target: JTextField, selectedPath: Option[Path]): Boolean =
    selectedPath match
      case Some(selected) =>
        target.setText(selected.toString)
        true
      case None =>
        false

  private def currentPath(target: JTextField): Option[Path] =
    pathFromString(target.getText)

  private def pathFromString(value: String): Option[Path] =
    try Option(value.trim).filter(_.nonEmpty).map(Path.of(_))
    catch case _: InvalidPathException => None
end SettingsFormPanel

object SettingsFormPanel:
  def readConfig(baseConfig: AppConfig, fields: SettingsPathDiscoveryUi.Fields): Either[String, AppConfig] =
    requiredPath(I18n.text("settings.path.plugins.label"), fields.plugins.getText).flatMap { pluginsPath =>
      optionalPath(I18n.text("settings.path.gameData.label"), fields.gameData.getText).flatMap { gameDataPath =>
        optionalPath(I18n.text("settings.path.localeDat.label"), fields.localeDat.getText).flatMap { localeDatPath =>
          optionalPath(I18n.text("settings.path.canonicalTree.label"), fields.canonicalTree.getText).flatMap { canonicalTreePath =>
            optionalPath(I18n.text("settings.path.buttonOverlay.label"), fields.buttonOverlaySource.getText).flatMap { buttonOverlaySourcePath =>
              val outputPath =
                if fields.output.getText.trim.isEmpty then Right(AppConfig.suggestedOutputFolder(pluginsPath))
                else requiredPath(I18n.text("settings.path.output.label"), fields.output.getText)
              outputPath.map { path =>
                val normalizedCanonicalTreePath =
                  canonicalTreePath.map(path => ch.jevans.sc4menu.config.SettingsPathDiscovery.canonicalTreeSourceFor(path).getOrElse(path))
                val normalizedButtonOverlaySourcePath =
                  buttonOverlaySourcePath.orElse(canonicalTreePath.flatMap(ch.jevans.sc4menu.config.SettingsPathDiscovery.buttonOverlaySourceFor))
                baseConfig.copy(
                  pluginsFolder = pluginsPath,
                  gameDataFolder = gameDataPath,
                  localeDatFile = localeDatPath,
                  outputFolder = path,
                  canonicalTreeSourceFolder = normalizedCanonicalTreePath,
                  buttonOverlaySourceFolder = normalizedButtonOverlaySourcePath,
                  uiLanguageTag = UiLanguageSelection.selectedTag(fields.language)
                )
              }
            }
          }
        }
      }
    }

  def scrollPane(content: JComponent): JScrollPane =
    val scroll = JScrollPane(content)
    scroll.setBorder(BorderFactory.createEmptyBorder())
    scroll.setViewportBorder(BorderFactory.createEmptyBorder())
    scroll.getVerticalScrollBar.setUnitIncrement(18)
    val bounds = GraphicsEnvironment.getLocalGraphicsEnvironment.getMaximumWindowBounds
    val preferred = content.getPreferredSize
    val maxWidth = math.max(760, bounds.width - 140)
    val maxHeight = math.max(460, bounds.height - 170)
    scroll.setPreferredSize(
      Dimension(
        math.min(math.max(preferred.width + 6, 820), maxWidth),
        math.min(preferred.height + 6, maxHeight)
      )
    )
    scroll

  private def requiredPath(label: String, text: String): Either[String, Path] =
    val trimmed = text.trim
    if trimmed.isEmpty then Left(I18n.text("settings.path.required", label))
    else parsePath(label, trimmed)

  private def optionalPath(label: String, text: String): Either[String, Option[Path]] =
    val trimmed = text.trim
    if trimmed.isEmpty then Right(None)
    else parsePath(label, trimmed).map(Some(_))

  private def parsePath(label: String, text: String): Either[String, Path] =
    try Right(Path.of(text))
    catch
      case error: InvalidPathException =>
        Left(I18n.text("settings.path.invalid", label, error.getMessage))
end SettingsFormPanel
