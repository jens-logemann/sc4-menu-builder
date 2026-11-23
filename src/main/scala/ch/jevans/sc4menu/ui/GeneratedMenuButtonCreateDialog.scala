package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.GeneratedMenuButtonSpec
import ch.jevans.sc4menu.resource.{Sc4IconStrip, ButtonOverlayAsset}

import java.awt.{BorderLayout, Color, Dialog, Dimension, FlowLayout, GridBagConstraints, GridBagLayout, Insets, Window}
import java.nio.file.Files
import javax.swing.*
import scala.util.control.NonFatal

final class GeneratedMenuButtonCreateDialog(
    owner: Window,
    parentId: Int,
    parentLabel: String,
    defaultItemOrder: Int,
    iconSources: () => Vector[IconBuilderSource] = () => Vector.empty,
    iconSourceContext: IconBuilderSourceContext = IconBuilderSourceContext(),
    buttonOverlayAssets: () => Vector[ButtonOverlayAsset] = () => Vector.empty,
    menuButtonOverlayLabel: Option[String] = None,
    onMenuButtonOverlayAccepted: Option[String] => Unit = _ => (),
    onStatus: String => Unit
) extends JDialog(owner, I18n.text("generatedButton.dialogTitle"), Dialog.ModalityType.APPLICATION_MODAL):
  private var selectedIconPng: Option[Vector[Byte]] = None
  private var result: Option[GeneratedMenuButtonSpec] = None

  private val statusLabel = JLabel(I18n.text("generatedButton.status.initial"))
  private val nameField = JTextField(30)
  private val descriptionArea = JTextArea(I18n.text("generatedButton.defaultDescription"), 5, 36)
  private val parentField = JTextField(parentLabel)
  private val orderSpinner = JSpinner(SpinnerNumberModel(defaultItemOrder, Int.MinValue, Int.MaxValue, 1))
  private val iconLabel = JLabel()
  private val importStripButton = JButton(I18n.text("displayEditor.importStrip"))
  private val buildIconButton = JButton(I18n.text("displayEditor.buildIcon"))
  private val createButton = JButton(I18n.text("common.create"))
  private val cancelButton = JButton(I18n.text("common.cancel"))

  setDefaultCloseOperation(WindowConstants.DISPOSE_ON_CLOSE)
  setContentPane(content())
  UiDialogSupport.onTextChanged(nameField)(updateCreateActionState())
  updateCreateActionState()
  getRootPane.setDefaultButton(createButton)
  UiDialogSupport.bindEscape(this)(dispose())

  def showDialog(): Option[GeneratedMenuButtonSpec] =
    updateIcon()
    updateCreateActionState()
    pack()
    setMinimumSize(Dimension(560, 410))
    setLocationRelativeTo(owner)
    SwingUtilities.invokeLater(() =>
      nameField.requestFocusInWindow()
      nameField.selectAll()
    )
    setVisible(true)
    result

  private def content(): JComponent =
    val panel = JPanel(BorderLayout(0, 16))
    panel.setBorder(BorderFactory.createEmptyBorder(18, 20, 16, 20))
    panel.setBackground(UIManager.getColor("Panel.background"))
    panel.add(header(), BorderLayout.NORTH)
    panel.add(tabs(), BorderLayout.CENTER)
    panel.add(buttons(), BorderLayout.SOUTH)
    panel

  private def header(): JComponent =
    val title = JLabel(I18n.text("generatedButton.title"))
    title.setFont(title.getFont.deriveFont(java.awt.Font.BOLD, title.getFont.getSize2D + 2f))
    statusLabel.setForeground(UIManager.getColor("Label.disabledForeground"))
    val panel = JPanel(BorderLayout(0, 4))
    panel.setOpaque(false)
    panel.add(title, BorderLayout.NORTH)
    panel.add(statusLabel, BorderLayout.SOUTH)
    panel

  private def tabs(): JComponent =
    val tabs = JTabbedPane()
    tabs.addTab(I18n.text("generatedButton.tab.create"), editPanel())
    tabs.addTab(I18n.text("displayEditor.tab.details"), detailsPanel())
    tabs.setToolTipTextAt(0, HtmlTooltips.simple(I18n.text("generatedButton.tab.create"), I18n.text("generatedButton.tab.create.tooltip")))
    tabs.setToolTipTextAt(1, HtmlTooltips.simple(I18n.text("displayEditor.tab.details"), I18n.text("generatedButton.tab.details.tooltip")))
    tabs

  private def editPanel(): JComponent =
    UiDialogSupport.setFixedPreferredWidth(nameField, 380)
    UiDialogSupport.setAccessible(nameField, I18n.text("generatedButton.accessible.name"), I18n.text("generatedButton.accessible.name.description"))
    nameField.setToolTipText(HtmlTooltips.simple(I18n.text("display.field.name"), I18n.text("generatedButton.tooltip.name")))
    descriptionArea.setLineWrap(true)
    descriptionArea.setWrapStyleWord(true)
    descriptionArea.setBorder(BorderFactory.createEmptyBorder(7, 8, 7, 8))
    UiDialogSupport.setAccessible(descriptionArea, I18n.text("generatedButton.accessible.description"), I18n.text("generatedButton.accessible.description.description"))
    descriptionArea.setToolTipText(HtmlTooltips.simple(I18n.text("display.field.description"), I18n.text("generatedButton.tooltip.description")))
    parentField.setEditable(false)
    UiDialogSupport.setFixedPreferredWidth(parentField, 420)
    UiDialogSupport.setAccessible(parentField, I18n.text("generatedButton.accessible.parentMenu"), I18n.text("generatedButton.accessible.parentMenu.description"))
    parentField.setToolTipText(HtmlTooltips.simple(I18n.text("details.fact.parentMenu.label"), I18n.text("generatedButton.tooltip.parentMenu")))
    orderSpinner.setToolTipText(HtmlTooltips.simple(I18n.text("details.fact.itemOrder.label"), I18n.text("generatedButton.tooltip.itemOrder")))
    UiDialogSupport.setAccessible(orderSpinner, I18n.text("details.fact.itemOrder.label"), I18n.text("generatedButton.tooltip.itemOrder"))
    iconLabel.setPreferredSize(Dimension(74, 64))
    iconLabel.setHorizontalAlignment(SwingConstants.CENTER)
    iconLabel.setVerticalAlignment(SwingConstants.CENTER)
    iconLabel.setBorder(BorderFactory.createLineBorder(Color(0x4f455f)))
    UiDialogSupport.setAccessible(iconLabel, I18n.text("displayEditor.accessible.iconPreview"), I18n.text("generatedButton.accessible.iconPreview.description"))
    iconLabel.setToolTipText(HtmlTooltips.simple(I18n.text("displayEditor.iconPreview.title"), I18n.text("generatedButton.tooltip.iconPreview")))
    importStripButton.setToolTipText(HtmlTooltips.simple(I18n.text("displayEditor.importStrip.title"), I18n.text("displayEditor.importStrip.tooltip")))
    buildIconButton.setToolTipText(HtmlTooltips.simple(I18n.text("displayEditor.buildIcon.title"), I18n.text("displayEditor.buildIcon.tooltip.button")))
    importStripButton.addActionListener(_ => importIconStrip())
    buildIconButton.addActionListener(_ => buildIcon())

    val panel = JPanel(GridBagLayout())
    panel.setOpaque(false)
    panel.setBorder(BorderFactory.createEmptyBorder(14, 4, 4, 4))
    val c = GridBagConstraints()
    c.gridx = 0
    c.gridy = 0
    c.anchor = GridBagConstraints.WEST
    c.insets = Insets(0, 0, 10, 14)
    panel.add(formLabel(I18n.text("display.field.name"), nameField), c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.WEST
    panel.add(nameField, c)

    c.gridx = 0
    c.gridy = 1
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    panel.add(formLabel(I18n.text("details.fact.parentMenu.label"), parentField), c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.WEST
    panel.add(parentField, c)

    c.gridx = 0
    c.gridy = 2
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    panel.add(formLabel(I18n.text("details.fact.itemOrder.label"), orderSpinner), c)
    c.gridx = 1
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.WEST
    panel.add(orderSpinner, c)

    c.gridx = 0
    c.gridy = 3
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.NORTHWEST
    panel.add(formLabel(I18n.text("display.field.description"), descriptionArea), c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.BOTH
    panel.add(AutoHideScrollPane(descriptionArea), c)

    c.gridx = 0
    c.gridy = 4
    c.weightx = 0.0
    c.weighty = 0.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.WEST
    panel.add(formLabel(I18n.text("display.field.icon"), iconLabel), c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.HORIZONTAL
    val iconRow = JPanel(FlowLayout(FlowLayout.LEFT, 12, 0))
    iconRow.setOpaque(false)
    iconRow.add(iconLabel)
    iconRow.add(importStripButton)
    iconRow.add(buildIconButton)
    panel.add(iconRow, c)

    panel

  private def detailsPanel(): JComponent =
    val details = RichDetailsPane()
    details.setPlainText(
      GeneratedMenuButtonDetailsText.renderCreateDialog(parentLabel, parentId, defaultItemOrder)
    )
    details.setBackground(UIManager.getColor("TextArea.background"))
    details.setForeground(UIManager.getColor("TextArea.foreground"))
    AutoHideScrollPane(details)

  private def buttons(): JComponent =
    cancelButton.setToolTipText(HtmlTooltips.simple(I18n.text("common.cancel"), I18n.text("generatedButton.cancel.tooltip")))
    cancelButton.addActionListener(_ => dispose())
    createButton.setToolTipText(HtmlTooltips.simple(I18n.text("common.create"), I18n.text("generatedButton.create.tooltip")))
    GeneratedMenuButtonCreateDialogActions.bindCreate(
      createButton,
      createSpec = () => GeneratedMenuButtonCreateDialogActions.validate(
        nameField.getText,
        descriptionArea.getText,
        parentId,
        orderSpinner.getValue.asInstanceOf[Int],
        selectedIconPng
      ),
      onValidationError = setStatus,
      onCreated = spec => result = Some(spec),
      close = () => dispose()
    )
    UiDialogSupport.actionRow(createButton, cancelButton)

  private def formLabel(text: String, target: JComponent): JLabel =
    val label = UiDialogSupport.labelFor(text, target)
    label.setForeground(UIManager.getColor("Label.foreground"))
    label

  private def importIconStrip(): Unit =
    NativeFileChooser.openFile(this, I18n.text("displayEditor.importStrip.dialogTitle"), Some(NativeFileChooser.PngImages)).foreach { path =>
      try
        val bytes = Files.readAllBytes(path).toVector
        Sc4IconStrip.decodePng(bytes) match
          case Right(image) if Sc4IconStrip.isCanonical(image.getWidth, image.getHeight) =>
            selectedIconPng = Some(bytes)
            updateIcon()
            updateCreateActionState()
            setStatus(I18n.text("displayEditor.status.importedIconStrip", path.getFileName))
          case Right(image) =>
            setStatus(I18n.text("displayEditor.status.notCanonicalPng", image.getWidth, image.getHeight))
          case Left(message) =>
            setStatus(I18n.text("displayEditor.status.notReadablePngIcon", message))
      catch
        case NonFatal(error) =>
          setStatus(I18n.text("displayEditor.status.couldNotReadIcon", Option(error.getMessage).getOrElse(error.getClass.getSimpleName)))
    }

  private def buildIcon(): Unit =
    DialogBusySupport.prepareThenShow(
      this,
      statusLabel,
      None,
      I18n.text("displayEditor.buildIcon"),
      setStatus
    ) {
      val dialog =
        MenuButtonIconBuilderDialog(
          this,
          selectedIconPng,
          iconSources,
          iconSourceContext,
          buttonOverlayAssets,
          menuButtonOverlayLabel,
          onMenuButtonOverlayAccepted,
          setStatus
        )
      dialog.prepareForDisplay()
      () => dialog.showDialog()
    } { showBuilder =>
      showBuilder().foreach { bytes =>
        selectedIconPng = Some(bytes)
        updateIcon()
        updateCreateActionState()
        setStatus(I18n.text("generatedButton.status.builtIconStrip"))
      }
    }

  private def updateIcon(): Unit =
    val snapshot =
      selectedIconPng.map(bytes =>
        ch.jevans.sc4menu.dbpf.ImageResourceSnapshot(
          entryTgi = ch.jevans.sc4menu.model.TgiKey(ch.jevans.sc4menu.model.TgiKey.PngType, ch.jevans.sc4menu.model.TgiKey.LotIconPngGroup, 0),
          kind = ch.jevans.sc4menu.model.ResourceKind.PngImage,
          byteSize = bytes.size,
          width = Some(176),
          height = Some(44),
          bytes = bytes.toArray
        )
      )
    iconLabel.setIcon(snapshot.flatMap(Sc4IconFactory.icon(_, 46)).orNull)
    iconLabel.setText(if snapshot.isEmpty then I18n.text("displayEditor.noIcon") else "")
    updateCreateActionState()

  private def setStatus(message: String): Unit =
    statusLabel.setText(message)
    onStatus(message)

  private def updateCreateActionState(): Unit =
    val hasName = nameField.getText.trim.nonEmpty
    val hasIcon = selectedIconPng.nonEmpty
    createButton.setEnabled(hasName && hasIcon)
    val (tooltipTitle, tooltipText, statusText) =
      if !hasName then
        (I18n.text("common.create"), I18n.text("generatedButton.tooltip.enterName"), I18n.text("generatedButton.status.enterNameToContinue"))
      else if !hasIcon then
        (I18n.text("common.create"), I18n.text("generatedButton.tooltip.chooseIcon"), I18n.text("generatedButton.status.chooseIconToContinue"))
      else
        (
          I18n.text("common.create"),
          I18n.text("generatedButton.create.tooltip"),
          I18n.text("generatedButton.status.ready")
        )
    createButton.setToolTipText(HtmlTooltips.simple(tooltipTitle, tooltipText))
    if !createButton.isEnabled || statusLabel.getText.endsWith(I18n.text("generatedButton.status.toContinueSuffix")) then
      statusLabel.setText(statusText)

private[ui] object GeneratedMenuButtonCreateDialogActions:
  def bindCreate(
      button: JButton,
      createSpec: () => Either[String, GeneratedMenuButtonSpec],
      onValidationError: String => Unit,
      onCreated: GeneratedMenuButtonSpec => Unit,
      close: () => Unit
  ): Unit =
    button.addActionListener(_ =>
      createSpec() match
        case Left(message) => onValidationError(message)
        case Right(spec) =>
          onCreated(spec)
          close()
    )

  def validate(
      nameText: String,
      descriptionText: String,
      parentId: Int,
      itemOrder: Int,
      icon: Option[Vector[Byte]]
  ): Either[String, GeneratedMenuButtonSpec] =
    val name = nameText.trim
    if name.isEmpty then Left(I18n.text("generatedButton.status.enterName"))
    else
      icon.toRight(I18n.text("generatedButton.status.chooseIcon")).map { bytes =>
        GeneratedMenuButtonSpec(name, descriptionText.trim, parentId, itemOrder, bytes)
      }
