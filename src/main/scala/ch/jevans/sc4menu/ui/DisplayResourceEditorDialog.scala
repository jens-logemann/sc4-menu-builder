package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.resource.{DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField, Sc4IconStrip, ButtonOverlayAsset}

import java.awt.{BorderLayout, Color, Cursor, Dialog, Dimension, FlowLayout, GridBagConstraints, GridBagLayout, Insets, Window}
import java.nio.file.Path
import java.nio.file.Files
import javax.swing.*
import scala.util.control.NonFatal

final class DisplayResourceEditorDialog(
    owner: Window,
    subject: DisplayResourceEditorSubject,
    managedEdit: Option[ManagedDisplayResourceEdit],
    iconSources: () => Vector[IconBuilderSource] = () => Vector.empty,
    iconSourceContext: IconBuilderSourceContext = IconBuilderSourceContext(),
    buttonOverlayAssets: () => Vector[ButtonOverlayAsset] = () => Vector.empty,
    menuButtonOverlayLabel: Option[String] = None,
    onMenuButtonOverlayAccepted: Option[String] => Unit = _ => (),
    onApply: (DisplayResourceEditorApplyRequest, Boolean => Unit) => Unit,
    onClear: DisplayResourceTarget => Unit,
    onStatus: String => Unit,
    openFileReference: Path => Unit = _ => (),
    resolveFileTarget: String => Option[Path] = _ => None
) extends JDialog(owner, I18n.text("displayEditor.dialogTitle"), Dialog.ModalityType.APPLICATION_MODAL):
  private var selectedIconPng = DisplayResourceEditorSupport.iconBytes(managedEdit)
  private var applying = false

  private val titleLabel = JLabel(subject.title)
  private val statusLabel = JLabel(
    subject
      .editBlockReason
      .orElse(Option.when(managedEdit.nonEmpty)(I18n.text("displayEditor.status.managedEditStaged")))
      .getOrElse(I18n.text("displayEditor.status.initial"))
  )
  private val nameField = JTextField(34)
  private val descriptionArea = JTextArea(6, 42)
  private val itemOrderSpinner = JSpinner(SpinnerNumberModel(0, Int.MinValue, Int.MaxValue, 1))
  private val iconLabel = JLabel()
  private val importStripButton = JButton(I18n.text("displayEditor.importStrip"))
  private val buildIconButton = JButton(I18n.text("displayEditor.buildIcon"))
  private val clearButton = JButton(I18n.text("displayEditor.clearManagedEdit"))
  private val cancelButton = JButton(I18n.text("common.cancel"))
  private val applyButton = JButton(I18n.text("common.apply"))
  private val progress = JProgressBar()
  private val technicalDetails = RichDetailsPane(openFileReference, resolveFileTarget)

  setDefaultCloseOperation(WindowConstants.DISPOSE_ON_CLOSE)
  setContentPane(content())
  UiDialogSupport.onTextChanged(nameField)(updateActionState())
  UiDialogSupport.onTextChanged(descriptionArea)(updateActionState())
  itemOrderSpinner.addChangeListener(_ => updateActionState())
  updateActionState()
  getRootPane.setDefaultButton(applyButton)
  UiDialogSupport.bindEscape(this)(if !applying then dispose())

  def showDialog(): Unit =
    updateIcon()
    updateActionState()
    pack()
    setMinimumSize(Dimension(560, 430))
    setLocationRelativeTo(owner)
    SwingUtilities.invokeLater(() =>
      nameField.requestFocusInWindow()
      nameField.selectAll()
    )
    setVisible(true)

  private def content(): JComponent =
    val panel = JPanel(BorderLayout(0, 16))
    panel.setBorder(BorderFactory.createEmptyBorder(18, 20, 16, 20))
    panel.setBackground(UIManager.getColor("Panel.background"))
    panel.add(header(), BorderLayout.NORTH)
    panel.add(tabs(), BorderLayout.CENTER)
    panel.add(buttons(), BorderLayout.SOUTH)
    panel

  private def header(): JComponent =
    titleLabel.setFont(titleLabel.getFont.deriveFont(java.awt.Font.BOLD, titleLabel.getFont.getSize2D + 2f))
    statusLabel.setForeground(UIManager.getColor("Label.disabledForeground"))

    val panel = JPanel(BorderLayout(0, 4))
    panel.setOpaque(false)
    panel.add(titleLabel, BorderLayout.NORTH)
    panel.add(statusLabel, BorderLayout.SOUTH)
    panel

  private def tabs(): JComponent =
    val tabs = JTabbedPane()
    tabs.addTab(I18n.text("displayEditor.tab.edit"), editPanel())
    tabs.addTab(I18n.text("displayEditor.tab.details"), detailsPanel())
    tabs.setToolTipTextAt(0, HtmlTooltips.simple(I18n.text("displayEditor.tab.edit"), I18n.text("displayEditor.tab.edit.tooltip")))
    tabs.setToolTipTextAt(1, HtmlTooltips.simple(I18n.text("displayEditor.tab.details"), I18n.text("displayEditor.tab.details.tooltip")))
    tabs

  private def editPanel(): JComponent =
    nameField.setText(DisplayResourceEditorSupport.textValue(subject, managedEdit, DisplayTextField.Name))
    UiDialogSupport.setFixedPreferredWidth(nameField, 420)
    UiDialogSupport.setAccessible(nameField, I18n.text("displayEditor.accessible.displayName"), I18n.text("displayEditor.accessible.displayName.description"))
    nameField.setToolTipText(HtmlTooltips.simple(I18n.text("display.field.name"), I18n.text("displayEditor.tooltip.name")))

    descriptionArea.setText(DisplayResourceEditorSupport.textValue(subject, managedEdit, DisplayTextField.Description))
    descriptionArea.setLineWrap(true)
    descriptionArea.setWrapStyleWord(true)
    descriptionArea.setBorder(BorderFactory.createEmptyBorder(7, 8, 7, 8))
    UiDialogSupport.setAccessible(descriptionArea, I18n.text("displayEditor.accessible.displayDescription"), I18n.text("displayEditor.accessible.displayDescription.description"))
    descriptionArea.setToolTipText(HtmlTooltips.simple(I18n.text("display.field.description"), I18n.text("displayEditor.tooltip.description")))

    subject.itemOrder.foreach { order =>
      itemOrderSpinner.setValue(Integer.valueOf(order.currentValue))
      itemOrderSpinner.setEditor(new JSpinner.NumberEditor(itemOrderSpinner, "#"))
      UiDialogSupport.setFixedPreferredWidth(itemOrderSpinner, 120)
      UiDialogSupport.setAccessible(itemOrderSpinner, I18n.text("display.field.itemOrder"), I18n.text("displayEditor.tooltip.itemOrder"))
      itemOrderSpinner.setToolTipText(HtmlTooltips.simple(I18n.text("display.field.itemOrder"), I18n.text("displayEditor.tooltip.itemOrder")))
    }

    iconLabel.setPreferredSize(Dimension(74, 64))
    iconLabel.setHorizontalAlignment(SwingConstants.CENTER)
    iconLabel.setVerticalAlignment(SwingConstants.CENTER)
    iconLabel.setBorder(BorderFactory.createLineBorder(Color(0x4f455f)))
    UiDialogSupport.setAccessible(iconLabel, I18n.text("displayEditor.accessible.iconPreview"), I18n.text("displayEditor.accessible.iconPreview.description"))
    iconLabel.setToolTipText(HtmlTooltips.simple(I18n.text("displayEditor.iconPreview.title"), I18n.text("displayEditor.iconPreview.tooltip")))

    importStripButton.setToolTipText(HtmlTooltips.simple(I18n.text("displayEditor.importStrip.title"), I18n.text("displayEditor.importStrip.tooltip")))
    buildIconButton.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("displayEditor.buildIcon.title"),
        subject.target.ownerKind match
          case DisplayResourceOwnerKind.MenuButton =>
            I18n.text("displayEditor.buildIcon.tooltip.button")
          case _ =>
            I18n.text("displayEditor.buildIcon.tooltip.entry")
      )
    )
    importStripButton.addActionListener(_ => importIconStrip())
    buildIconButton.addActionListener(_ => buildIcon())
    DialogBusySupport.configureProgress(progress)

    val panel = JPanel(GridBagLayout())
    panel.setOpaque(false)
    panel.setBorder(BorderFactory.createEmptyBorder(14, 4, 4, 4))
    val c = GridBagConstraints()
    var row = 0
    c.gridx = 0
    c.gridy = row
    c.anchor = GridBagConstraints.WEST
    c.insets = Insets(0, 0, 10, 14)
    panel.add(formLabel(I18n.text("display.field.name"), nameField), c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.WEST
    panel.add(nameField, c)

    c.gridx = 0
    row += 1
    c.gridy = row
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.NORTHWEST
    c.insets = Insets(0, 0, 10, 14)
    panel.add(formLabel(I18n.text("display.field.description"), descriptionArea), c)
    c.gridx = 1
    c.weightx = 1.0
    c.fill = GridBagConstraints.BOTH
    panel.add(AutoHideScrollPane(descriptionArea), c)

    subject.itemOrder.foreach { _ =>
      c.gridx = 0
      row += 1
      c.gridy = row
      c.weightx = 0.0
      c.weighty = 0.0
      c.fill = GridBagConstraints.NONE
      c.anchor = GridBagConstraints.WEST
      c.insets = Insets(0, 0, 10, 14)
      panel.add(formLabel(I18n.text("display.field.itemOrder"), itemOrderSpinner), c)
      c.gridx = 1
      c.weightx = 1.0
      c.fill = GridBagConstraints.NONE
      c.anchor = GridBagConstraints.WEST
      panel.add(itemOrderSpinner, c)
    }

    c.gridx = 0
    row += 1
    c.gridy = row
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
    technicalDetails.setPlainText(resourceDetailsText)
    technicalDetails.setBackground(UIManager.getColor("TextArea.background"))
    technicalDetails.setForeground(UIManager.getColor("TextArea.foreground"))
    val pane = AutoHideScrollPane(technicalDetails)
    pane.setPreferredSize(Dimension(500, 250))
    pane

  private def resourceDetailsText: String =
    val guidance =
      subject.target.ownerKind match
        case DisplayResourceOwnerKind.MenuButton =>
          I18n.text("displayEditor.details.guidance.button")
        case _ =>
          I18n.text("displayEditor.details.guidance.entry")
    DetailTextGuidance.insertAfterTitle(DetailTextGuidance.removeEditAndMoveHint(subject.details), subject.title, guidance)

  private def formLabel(text: String, target: JComponent): JLabel =
    val label = UiDialogSupport.labelFor(text, target)
    label.setForeground(UIManager.getColor("Label.foreground"))
    label

  private def buttons(): JComponent =
    clearButton.setEnabled(managedEdit.nonEmpty)
    clearButton.setToolTipText(HtmlTooltips.simple(I18n.text("displayEditor.clearManagedEdit.title"), I18n.text("displayEditor.clearManagedEdit.tooltip")))
    DisplayResourceEditorDialogActions.bindClear(clearButton, subject.target, onClear, () => dispose())
    cancelButton.setToolTipText(HtmlTooltips.simple(I18n.text("common.cancel"), I18n.text("displayEditor.cancel.tooltip")))
    cancelButton.addActionListener(_ => dispose())
    applyButton.setToolTipText(HtmlTooltips.simple(I18n.text("common.apply"), I18n.text("displayEditor.apply.tooltip")))
    DisplayResourceEditorDialogActions.bindApply(
      applyButton,
      applyRequest = () => currentRequest,
      onNoChanges = () => setStatus(I18n.text("displayEditor.status.noChanges")),
      onApplyStarted = () => setApplying(true),
      schedule = scheduleApply,
      onApply = onApply,
      onSuccess = () => dispose(),
      onFailure = () => setApplying(false)
    )

    val panel = JPanel(BorderLayout())
    panel.setOpaque(false)
    val clearPanel = JPanel(FlowLayout(FlowLayout.LEFT, 0, 0))
    clearPanel.setOpaque(false)
    clearPanel.add(clearButton)
    val acceptPanel = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 0))
    acceptPanel.setOpaque(false)
    acceptPanel.add(progress)
    UiDialogSupport.addOrderedActionButtons(acceptPanel, applyButton, cancelButton)
    panel.add(clearPanel, BorderLayout.WEST)
    panel.add(acceptPanel, BorderLayout.EAST)
    panel

  private def importIconStrip(): Unit =
    NativeFileChooser.openFile(this, I18n.text("displayEditor.importStrip.dialogTitle"), Some(NativeFileChooser.PngImages)).foreach { path =>
      try
        val bytes = Files.readAllBytes(path).toVector
        Sc4IconStrip.decodePng(bytes) match
          case Right(image) if Sc4IconStrip.isCanonical(image.getWidth, image.getHeight) =>
            selectedIconPng = Some(bytes)
            updateIcon()
            updateActionState()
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
      Some(progress),
      I18n.text("displayEditor.buildIcon"),
      setStatus
    ) {
      val initialIcon = selectedIconPng.orElse(subject.icon.map(_.bytes.toVector))
      subject.target.ownerKind match
        case DisplayResourceOwnerKind.MenuButton =>
          val dialog =
            MenuButtonIconBuilderDialog(
              this,
              initialIcon,
              iconSources,
              iconSourceContext,
              buttonOverlayAssets,
              menuButtonOverlayLabel,
              onMenuButtonOverlayAccepted,
              setStatus
            )
          dialog.prepareForDisplay()
          () => dialog.showDialog()
        case _ =>
          val dialog = EntryIconBuilderDialog(this, initialIcon, iconSources, iconSourceContext, setStatus)
          dialog.prepareForDisplay()
          () => dialog.showDialog()
    } { showBuilder =>
      showBuilder().foreach { bytes =>
        selectedIconPng = Some(bytes)
        updateIcon()
        updateActionState()
        setStatus(I18n.text("displayEditor.status.builtIconStrip"))
      }
    }

  private def scheduleApply(run: () => Unit): Unit =
    val startApply = Timer(90, _ => if isDisplayable then run())
    startApply.setRepeats(false)
    startApply.start()

  private def updateIcon(): Unit =
    val snapshot =
      selectedIconPng.flatMap(DisplayResourceEditorSupport.imageSnapshot(subject, _)).orElse(subject.icon)
    iconLabel.setIcon(snapshot.flatMap(Sc4IconFactory.icon(_, 46)).orNull)
    iconLabel.setText(if snapshot.isEmpty then I18n.text("displayEditor.noIcon") else "")

  private def currentDisplayRequest: Option[DisplayResourceEditRequest] =
    DisplayResourceEditorSupport
      .requestFor(subject, nameField.getText, descriptionArea.getText, selectedIconPng)
      .filter(DisplayResourceEditorSupport.requestDiffersFromManaged(_, managedEdit))

  private def currentItemOrderRequest: Option[Int] =
    subject.itemOrder.flatMap { order =>
      val value = itemOrderSpinner.getValue.asInstanceOf[Number].intValue()
      Option.when(value != order.currentValue)(value)
    }

  private def currentRequest: Option[DisplayResourceEditorApplyRequest] =
    val request = DisplayResourceEditorApplyRequest(currentDisplayRequest, currentItemOrderRequest)
    Option.when(request.nonEmpty)(request)

  private def hasChanges: Boolean =
    currentRequest.nonEmpty

  private def updateActionState(): Unit =
    val editable = subject.canEdit && !applying
    val canApply = editable && hasChanges
    nameField.setEnabled(editable)
    descriptionArea.setEnabled(editable)
    itemOrderSpinner.setEnabled(editable && subject.itemOrder.nonEmpty)
    importStripButton.setEnabled(editable)
    buildIconButton.setEnabled(editable)
    clearButton.setEnabled(!applying && managedEdit.nonEmpty)
    cancelButton.setEnabled(!applying)
    applyButton.setEnabled(canApply)
    applyButton.setToolTipText(
      if canApply then
        HtmlTooltips.simple(
          I18n.text("common.apply"),
          I18n.text("displayEditor.apply.tooltip")
        )
      else if !subject.canEdit then
        HtmlTooltips.simple(I18n.text("common.apply"), subject.editBlockReason.getOrElse(I18n.text("displayEditor.status.unavailable")))
      else HtmlTooltips.simple(I18n.text("common.apply"), I18n.text("displayEditor.apply.tooltip.noChanges"))
    )

  private def setStatus(message: String): Unit =
    statusLabel.setText(message)
    onStatus(message)

  private def setApplying(applying: Boolean): Unit =
    this.applying = applying
    if applying then setStatus(I18n.text("displayEditor.status.applying"))
    updateActionState()
    progress.setIndeterminate(applying)
    progress.setVisible(applying)
    progress.revalidate()
    progress.repaint()
    val cursor = if applying then Cursor.getPredefinedCursor(Cursor.WAIT_CURSOR) else Cursor.getDefaultCursor
    setCursor(cursor)
    getRootPane.revalidate()
    getRootPane.repaint()
    getRootPane.paintImmediately(getRootPane.getBounds)

private[ui] object DisplayResourceEditorDialogActions:
  def bindClear(
      button: JButton,
      target: DisplayResourceTarget,
      onClear: DisplayResourceTarget => Unit,
      close: () => Unit
  ): Unit =
    button.addActionListener(_ =>
      onClear(target)
      close()
    )

  def bindApply(
      button: JButton,
      applyRequest: () => Option[DisplayResourceEditorApplyRequest],
      onNoChanges: () => Unit,
      onApplyStarted: () => Unit,
      schedule: (() => Unit) => Unit,
      onApply: (DisplayResourceEditorApplyRequest, Boolean => Unit) => Unit,
      onSuccess: () => Unit,
      onFailure: () => Unit
  ): Unit =
    button.addActionListener(_ =>
      if !button.isEnabled then onNoChanges()
      else
        applyRequest() match
          case None => onNoChanges()
          case Some(request) =>
            onApplyStarted()
            schedule(() =>
              onApply(
                request,
                success => SwingUtilities.invokeLater(() => if success then onSuccess() else onFailure())
              )
            )
    )
