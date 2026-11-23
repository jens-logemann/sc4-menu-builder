package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.resource.{
  Sc4IconRenderOptions,
  Sc4IconScaleMode,
  Sc4IconSourceRegion,
  Sc4IconState,
  Sc4IconStrip,
  ButtonOverlayAsset,
  ButtonOverlayAssetKind
}

import java.awt.{BorderLayout, Dialog, Dimension, FlowLayout, GridBagConstraints, GridBagLayout, Insets, Window}
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.nio.file.Files
import javax.imageio.ImageIO
import javax.swing.*
import javax.swing.event.ChangeListener
import scala.util.control.NonFatal

final class MenuButtonIconBuilderDialog(
    owner: Window,
    initialIconBytes: Option[Vector[Byte]],
    iconSources: () => Vector[IconBuilderSource],
    iconSourceContext: IconBuilderSourceContext = IconBuilderSourceContext(),
    overlayAssets: () => Vector[ButtonOverlayAsset] = () => Vector.empty,
    preferredOverlayLabel: Option[String] = None,
    onOverlayAccepted: Option[String] => Unit = _ => (),
    onStatus: String => Unit
) extends JDialog(owner, I18n.text("iconBuilder.button.dialogTitle"), Dialog.ModalityType.APPLICATION_MODAL):
  private var sourceImage: Option[BufferedImage] = initialIconBytes.flatMap(initialSourceImage)
  private var resultBytes: Option[Vector[Byte]] = None
  private var accepted = false
  private var updatingCrop = false

  private lazy val maskAssets: Vector[ButtonOverlayAsset] =
    overlayAssets().filter(_.kind == ButtonOverlayAssetKind.Mask)
  private lazy val overlayChoices: Vector[OverlayChoice] =
    OverlayChoice.None +: maskAssets.map(OverlayChoice.Mask.apply)

  private val statusLabel = JLabel(I18n.text("iconBuilder.button.status.initial"))
  private val sourceLabel = JLabel(I18n.text("iconBuilder.source.none"))
  private val chooseSourceButton = JButton(I18n.text("iconBuilder.chooseImage"))
  private val existingSourceButton = JButton(I18n.text("iconBuilder.useExistingIcon"))
  private val resetCropButton = JButton(I18n.text("iconBuilder.resetCrop"))
  private val modeBox = JComboBox(Array(I18n.text("iconBuilder.scale.fit"), I18n.text("iconBuilder.scale.fill"), I18n.text("iconBuilder.scale.stretch")))
  private val overlayBox = JComboBox[OverlayChoice](overlayChoices.toArray)
  private val cropLeft = JSpinner()
  private val cropTop = JSpinner()
  private val cropRight = JSpinner()
  private val cropBottom = JSpinner()
  private val framePreview = JLabel(I18n.text("iconBuilder.noPreview"), SwingConstants.CENTER)
  private val stripPreview = JLabel("", SwingConstants.CENTER)
  private val cancelButton = JButton(I18n.text("common.cancel"))
  private val useIconButton = JButton(I18n.text("iconBuilder.useButtonIcon"))
  private val progress = JProgressBar()

  setDefaultCloseOperation(WindowConstants.DISPOSE_ON_CLOSE)
  setContentPane(content())
  getRootPane.setDefaultButton(useIconButton)
  UiDialogSupport.bindEscape(this)(dispose())

  initializeOverlay()
  initializeCrop()
  sourceImage.foreach(image => sourceLabel.setText(I18n.text("iconBuilder.source.current", image.getWidth, image.getHeight)))
  updatePreview()

  private var preparedForDisplay = false

  def prepareForDisplay(): Unit =
    if !preparedForDisplay then
      pack()
      setMinimumSize(Dimension(650, 540))
      setLocationRelativeTo(owner)
      preparedForDisplay = true

  def showDialog(): Option[Vector[Byte]] =
    prepareForDisplay()
    SwingUtilities.invokeLater(() => chooseSourceButton.requestFocusInWindow())
    setVisible(true)
    Option.when(accepted)(resultBytes).flatten

  private def content(): JComponent =
    val panel = JPanel(BorderLayout(0, 16))
    panel.setBorder(BorderFactory.createEmptyBorder(18, 20, 16, 20))
    panel.setBackground(UIManager.getColor("Panel.background"))
    panel.add(header(), BorderLayout.NORTH)
    panel.add(body(), BorderLayout.CENTER)
    panel.add(buttons(), BorderLayout.SOUTH)
    panel

  private def header(): JComponent =
    statusLabel.setForeground(UIManager.getColor("Label.disabledForeground"))
    statusLabel.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconBuilder.tooltip.status.title"),
        I18n.text("iconBuilder.button.tooltip.status.text")
      )
    )
    val panel = JPanel(BorderLayout(0, 4))
    panel.setOpaque(false)
    val title = JLabel(I18n.text("iconBuilder.button.title"))
    title.setFont(title.getFont.deriveFont(java.awt.Font.BOLD, title.getFont.getSize2D + 2f))
    panel.add(title, BorderLayout.NORTH)
    panel.add(statusLabel, BorderLayout.SOUTH)
    panel

  private def body(): JComponent =
    val panel = JPanel(GridBagLayout())
    panel.setOpaque(false)
    val c = GridBagConstraints()
    c.gridx = 0
    c.gridy = 0
    c.gridwidth = 2
    c.fill = GridBagConstraints.HORIZONTAL
    c.weightx = 1.0
    c.insets = Insets(0, 0, 14, 0)
    panel.add(sourceRow(), c)

    c.gridy = 1
    c.gridwidth = 1
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.NORTHWEST
    c.insets = Insets(0, 0, 0, 18)
    panel.add(controlPanel(), c)

    c.gridx = 1
    c.weightx = 1.0
    c.weighty = 1.0
    c.fill = GridBagConstraints.BOTH
    c.insets = Insets(0, 0, 0, 0)
    panel.add(previewPanel(), c)
    panel

  private def sourceRow(): JComponent =
    sourceLabel.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconBuilder.source.artwork.title"),
        I18n.text("iconBuilder.button.tooltip.source.text")
      )
    )
    chooseSourceButton.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconBuilder.chooseImage.title"),
        I18n.text("iconBuilder.button.tooltip.chooseImage.text")
      )
    )
    UiDialogSupport.setAccessible(chooseSourceButton, I18n.text("iconBuilder.chooseImage.accessible"), I18n.text("iconBuilder.button.accessible.chooseImage"))
    chooseSourceButton.addActionListener(_ => chooseSource())
    existingSourceButton.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconBuilder.useExistingIcon.title"),
        I18n.text("iconBuilder.button.tooltip.useExistingIcon.text")
      )
    )
    UiDialogSupport.setAccessible(existingSourceButton, I18n.text("iconBuilder.useExistingIcon.accessible"), I18n.text("iconBuilder.button.accessible.useExistingIcon"))
    existingSourceButton.addActionListener(_ => chooseExistingIconSource())
    UiDialogSupport.setAccessible(resetCropButton, I18n.text("iconBuilder.resetCrop.title"), I18n.text("iconBuilder.button.tooltip.resetCrop.text"))
    resetCropButton.setToolTipText(HtmlTooltips.simple(I18n.text("iconBuilder.resetCrop.title"), I18n.text("iconBuilder.button.tooltip.resetCrop.text")))
    resetCropButton.addActionListener(_ =>
      initializeCrop()
      updatePreview()
    )

    val panel = JPanel(BorderLayout(12, 0))
    panel.setOpaque(false)
    panel.add(sourceLabel, BorderLayout.CENTER)
    val actions = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 0))
    actions.setOpaque(false)
    actions.add(resetCropButton)
    actions.add(existingSourceButton)
    actions.add(chooseSourceButton)
    panel.add(actions, BorderLayout.EAST)
    panel

  private def controlPanel(): JComponent =
    modeBox.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconBuilder.scaleMode.title"),
        I18n.text("iconBuilder.tooltip.scaleMode.text")
      )
    )
    modeBox.addActionListener(_ => updatePreview())
    overlayBox.setEnabled(maskAssets.nonEmpty)
    overlayBox.setToolTipText(
      if maskAssets.nonEmpty then
        HtmlTooltips.simple(
          I18n.text("iconBuilder.overlay.title"),
          I18n.text("iconBuilder.overlay.tooltip.loaded")
        )
      else
        HtmlTooltips.simple(
          I18n.text("iconBuilder.overlay.title"),
          I18n.text("iconBuilder.overlay.tooltip.empty")
        )
    )
    overlayBox.addActionListener(_ => updatePreview())
    cropLeft.setToolTipText(HtmlTooltips.simple(I18n.text("iconBuilder.crop.left.title"), I18n.text("iconBuilder.button.tooltip.cropLeft.text")))
    cropTop.setToolTipText(HtmlTooltips.simple(I18n.text("iconBuilder.crop.top.title"), I18n.text("iconBuilder.button.tooltip.cropTop.text")))
    cropRight.setToolTipText(HtmlTooltips.simple(I18n.text("iconBuilder.crop.right.title"), I18n.text("iconBuilder.button.tooltip.cropRight.text")))
    cropBottom.setToolTipText(HtmlTooltips.simple(I18n.text("iconBuilder.crop.bottom.title"), I18n.text("iconBuilder.button.tooltip.cropBottom.text")))
    val cropListener: ChangeListener = _ =>
      if !updatingCrop then updatePreview()
    Vector(cropLeft, cropTop, cropRight, cropBottom).foreach(_.addChangeListener(cropListener))

    val panel = JPanel(GridBagLayout())
    panel.setOpaque(false)
    panel.setBorder(BorderFactory.createEmptyBorder(4, 0, 0, 0))
    val c = GridBagConstraints()
    c.anchor = GridBagConstraints.WEST
    c.insets = Insets(0, 0, 10, 10)
    addControlRow(panel, c, 0, I18n.text("iconBuilder.field.scale"), modeBox)
    addControlRow(panel, c, 1, I18n.text("iconBuilder.field.overlay"), overlayBox)
    addControlRow(panel, c, 2, I18n.text("iconBuilder.field.cropLeft"), cropLeft)
    addControlRow(panel, c, 3, I18n.text("iconBuilder.field.cropTop"), cropTop)
    addControlRow(panel, c, 4, I18n.text("iconBuilder.field.cropRight"), cropRight)
    addControlRow(panel, c, 5, I18n.text("iconBuilder.field.cropBottom"), cropBottom)
    panel

  private def addControlRow(panel: JPanel, c: GridBagConstraints, row: Int, labelText: String, editor: JComponent): Unit =
    c.gridx = 0
    c.gridy = row
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    val label = UiDialogSupport.labelFor(labelText, editor)
    label.setToolTipText(editor.getToolTipText)
    panel.add(label, c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.HORIZONTAL
    editor.setPreferredSize(Dimension(if editor == overlayBox then 170 else 96, editor.getPreferredSize.height))
    panel.add(editor, c)

  private def previewPanel(): JComponent =
    framePreview.setPreferredSize(Dimension(112, 112))
    framePreview.setBorder(BorderFactory.createLineBorder(borderColor))
    framePreview.setToolTipText(HtmlTooltips.simple(I18n.text("iconBuilder.preview.normal.title"), I18n.text("iconBuilder.button.tooltip.normalPreview.text")))
    stripPreview.setPreferredSize(Dimension(220, 64))
    stripPreview.setBorder(BorderFactory.createLineBorder(borderColor))
    stripPreview.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconBuilder.preview.buttonStrip.title"),
        I18n.text("iconBuilder.tooltip.strip.text")
      )
    )

    val panel = JPanel(BorderLayout(0, 12))
    panel.setOpaque(false)
    panel.add(framePreview, BorderLayout.CENTER)
    panel.add(stripPreview, BorderLayout.SOUTH)
    panel

  private def buttons(): JComponent =
    DialogBusySupport.configureProgress(progress)
    cancelButton.setToolTipText(HtmlTooltips.simple(I18n.text("common.cancel"), I18n.text("iconBuilder.button.tooltip.cancel.text")))
    cancelButton.addActionListener(_ => dispose())
    useIconButton.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconBuilder.useButtonIcon.title"),
        I18n.text("iconBuilder.button.tooltip.useButtonIcon.text")
      )
    )
    useIconButton.addActionListener(_ =>
      if resultBytes.nonEmpty then
        onOverlayAccepted(selectedOverlay.map(_.label))
        accepted = true
        dispose()
    )

    UiDialogSupport.actionRowWithProgress(progress, useIconButton, cancelButton)

  private def chooseSource(): Unit =
    NativeFileChooser.openFile(this, I18n.text("iconBuilder.button.chooseArtwork.title"), Some(NativeFileChooser.ImageFiles)).foreach { path =>
      try
        val image = ImageIO.read(ByteArrayInputStream(Files.readAllBytes(path)))
        if image == null then setStatus(I18n.text("iconBuilder.status.notReadableImage"))
        else
          sourceImage = Some(image)
          initializeCrop()
          sourceLabel.setText(s"${path.getFileName} (${image.getWidth} x ${image.getHeight})")
          updatePreview()
          setStatus(I18n.text("iconBuilder.button.status.artworkLoaded"))
      catch
        case NonFatal(error) =>
          setStatus(I18n.text("iconBuilder.status.couldNotReadImage", Option(error.getMessage).getOrElse(error.getClass.getSimpleName)))
    }

  private def chooseExistingIconSource(): Unit =
    DialogBusySupport.prepareThenShow(
      this,
      statusLabel,
      Some(progress),
      I18n.text("iconBuilder.status.loadingExistingIcons"),
      setStatus
    ) {
      val sources = iconSources()
      val picker = IconBuilderSourcePickerDialog(this, sources, iconSourceContext, Some(iconSources))
      picker.prepareForDisplay()
      picker
    } { picker =>
      picker.showDialog().foreach { source =>
        initialSourceImage(source.icon.bytes.toVector) match
          case Some(image) =>
            sourceImage = Some(image)
            initializeCrop()
            sourceLabel.setText(s"${source.label} (${image.getWidth} x ${image.getHeight})")
            updatePreview()
            setStatus(I18n.text("iconBuilder.status.usingExistingIcon", source.label))
          case None =>
            setStatus(I18n.text("iconBuilder.status.couldNotReadIconFrom", source.label))
      }
    }

  private def initializeOverlay(): Unit =
    MenuButtonOverlayPreference.preferredMask(maskAssets, preferredOverlayLabel).foreach { asset =>
      overlayBox.setSelectedItem(OverlayChoice.Mask(asset))
    }

  private def initializeCrop(): Unit =
    updatingCrop = true
    try
      sourceImage match
        case Some(image) =>
          setNumberModel(cropLeft, 0, 0, image.getWidth - 1)
          setNumberModel(cropTop, 0, 0, image.getHeight - 1)
          setNumberModel(cropRight, 0, 0, image.getWidth - 1)
          setNumberModel(cropBottom, 0, 0, image.getHeight - 1)
        case None =>
          setNumberModel(cropLeft, 0, 0, 0)
          setNumberModel(cropTop, 0, 0, 0)
          setNumberModel(cropRight, 0, 0, 0)
          setNumberModel(cropBottom, 0, 0, 0)
    finally updatingCrop = false

  private def setNumberModel(spinner: JSpinner, value: Int, minimum: Int, maximum: Int): Unit =
    spinner.setModel(SpinnerNumberModel(value, minimum, maximum, 1))

  private def updatePreview(): Unit =
    sourceImage match
      case None =>
        resultBytes = None
        useIconButton.setEnabled(false)
        framePreview.setIcon(null)
        framePreview.setText(I18n.text("iconBuilder.noPreview"))
        stripPreview.setIcon(null)
        stripPreview.setText("")
      case Some(source) =>
        buildStrip(source) match
          case Right(strip) =>
            Sc4IconStrip.encodePng(strip) match
              case Right(bytes) =>
                resultBytes = Some(bytes)
                useIconButton.setEnabled(true)
                framePreview.setText("")
                framePreview.setIcon(ImageIcon(Sc4IconStrip.extractFrame(strip, Sc4IconState.Normal)))
                stripPreview.setText("")
                stripPreview.setIcon(ImageIcon(strip))
              case Left(message) =>
                resultBytes = None
                useIconButton.setEnabled(false)
                setStatus(I18n.text("iconBuilder.status.couldNotEncodeIcon", message))
          case Left(message) =>
            resultBytes = None
            useIconButton.setEnabled(false)
            setStatus(message)

  private def buildStrip(source: BufferedImage): Either[String, BufferedImage] =
    val base = Sc4IconStrip.fromSource(source, renderOptions())
    selectedOverlay match
      case None => Right(base)
      case Some(asset) =>
        Sc4IconStrip.decodePng(asset.pngBytes).map(overlay => Sc4IconStrip.overlay(base, overlay))

  private def selectedOverlay: Option[ButtonOverlayAsset] =
    overlayBox.getSelectedItem match
      case OverlayChoice.Mask(asset) => Some(asset)
      case _                         => None

  private def renderOptions(): Sc4IconRenderOptions =
    val region = sourceImage.map { image =>
      val left = spinnerInt(cropLeft).max(0).min(image.getWidth - 1)
      val top = spinnerInt(cropTop).max(0).min(image.getHeight - 1)
      val right = spinnerInt(cropRight).max(0).min(image.getWidth - 1)
      val bottom = spinnerInt(cropBottom).max(0).min(image.getHeight - 1)
      Sc4IconSourceRegion(
        x = left,
        y = top,
        width = (image.getWidth - left - right).max(1),
        height = (image.getHeight - top - bottom).max(1)
      )
    }
    Sc4IconRenderOptions(
      region = region,
      scaleMode = modeBox.getSelectedIndex match
        case 1 => Sc4IconScaleMode.Fill
        case 2 => Sc4IconScaleMode.Stretch
        case _ => Sc4IconScaleMode.Fit
    )

  private def initialSourceImage(bytes: Vector[Byte]): Option[BufferedImage] =
    Sc4IconStrip.decodePng(bytes).toOption.map { image =>
      if Sc4IconStrip.isCanonical(image.getWidth, image.getHeight) then
        Sc4IconStrip.extractFrame(image, Sc4IconState.Normal)
      else image
    }

  private def setStatus(message: String): Unit =
    statusLabel.setText(message)
    onStatus(message)

  private def spinnerInt(spinner: JSpinner): Int =
    spinner.getValue.asInstanceOf[Number].intValue()

  private def borderColor: java.awt.Color =
    Option(UIManager.getColor("Component.borderColor")).getOrElse(UIManager.getColor("Separator.foreground"))

end MenuButtonIconBuilderDialog

private enum OverlayChoice:
  case None
  case Mask(asset: ButtonOverlayAsset)

  override def toString: String =
    this match
      case None        => I18n.text("iconBuilder.overlay.none")
      case Mask(asset) => asset.label
