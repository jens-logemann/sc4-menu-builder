package ch.jevans.sc4menu.ui

import java.awt.{BorderLayout, Dimension, FlowLayout, Window}
import java.awt.event.{InputEvent, KeyEvent}
import java.util.Locale
import javax.swing.{JButton, JComponent, JDialog, JLabel, JPanel, JProgressBar, KeyStroke}
import javax.swing.event.{DocumentEvent, DocumentListener}
import javax.swing.text.JTextComponent

object UiDialogSupport:
  def isMacOs: Boolean =
    isMacOsName(System.getProperty("os.name", ""))

  def isMacOsName(osName: String): Boolean =
    osName.toLowerCase(Locale.ROOT).contains("mac")

  def orderedActionButtons(primary: JButton, cancel: JButton, macOs: Boolean = isMacOs): Vector[JButton] =
    if macOs then Vector(cancel, primary)
    else Vector(primary, cancel)

  def addOrderedActionButtons(panel: JPanel, primary: JButton, cancel: JButton, macOs: Boolean = isMacOs): Unit =
    orderedActionButtons(primary, cancel, macOs).foreach(panel.add)

  def actionRow(primary: JButton, cancel: JButton, macOs: Boolean = isMacOs): JPanel =
    val panel = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 0))
    panel.setOpaque(false)
    addOrderedActionButtons(panel, primary, cancel, macOs)
    panel

  def actionRowWithProgress(progress: JProgressBar, primary: JButton, cancel: JButton, macOs: Boolean = isMacOs): JPanel =
    val panel = JPanel(BorderLayout())
    panel.setOpaque(false)
    val progressPanel = JPanel(FlowLayout(FlowLayout.LEFT, 0, 0))
    progressPanel.setOpaque(false)
    progressPanel.add(progress)
    panel.add(progressPanel, BorderLayout.WEST)
    panel.add(actionRow(primary, cancel, macOs), BorderLayout.EAST)
    panel

  def setFixedPreferredWidth(component: JComponent, width: Int): Unit =
    val preferred = component.getPreferredSize
    val size = Dimension(width, preferred.height)
    component.setPreferredSize(size)
    component.setMinimumSize(size)
    component.setMaximumSize(size)

  def packWithinOwner(
      dialog: JDialog,
      owner: Window,
      minimum: Dimension,
      preferred: Dimension,
      maximum: Dimension,
      ownerWidthFraction: Double = 0.9,
      ownerHeightFraction: Double = 0.9
  ): Unit =
    dialog.setMinimumSize(copySize(minimum))
    dialog.setPreferredSize(copySize(preferred))
    dialog.pack()
    val target = boundedDialogSize(
      preferred = dialog.getSize,
      minimum = minimum,
      maximum = maximum,
      ownerSize = ownerDimension(owner),
      ownerWidthFraction = ownerWidthFraction,
      ownerHeightFraction = ownerHeightFraction
    )
    dialog.setSize(target)

  private[ui] def boundedDialogSize(
      preferred: Dimension,
      minimum: Dimension,
      maximum: Dimension,
      ownerSize: Option[Dimension],
      ownerWidthFraction: Double = 0.9,
      ownerHeightFraction: Double = 0.9
  ): Dimension =
    Dimension(
      boundedExtent(
        preferred = preferred.width,
        minimum = minimum.width,
        maximum = maximum.width,
        ownerExtent = ownerSize.map(_.width),
        ownerFraction = ownerWidthFraction
      ),
      boundedExtent(
        preferred = preferred.height,
        minimum = minimum.height,
        maximum = maximum.height,
        ownerExtent = ownerSize.map(_.height),
        ownerFraction = ownerHeightFraction
      )
    )

  private def boundedExtent(
      preferred: Int,
      minimum: Int,
      maximum: Int,
      ownerExtent: Option[Int],
      ownerFraction: Double
  ): Int =
    val ownerLimit = ownerExtent.filter(_ > 0).map(value => Math.round(value * ownerFraction).toInt)
    val limit = ownerLimit.fold(maximum)(value => Math.min(maximum, value))
    Math.min(Math.max(preferred, minimum), Math.max(limit, minimum))

  private def ownerDimension(owner: Window): Option[Dimension] =
    Option(owner).map(_.getSize).filter(size => size.width > 0 && size.height > 0)

  private def copySize(size: Dimension): Dimension =
    Dimension(size.width, size.height)

  def labelFor(text: String, target: JComponent): JLabel =
    val label = JLabel(text)
    label.setLabelFor(target)
    if Option(target.getAccessibleContext.getAccessibleName).forall(_.trim.isEmpty) then
      target.getAccessibleContext.setAccessibleName(text)
    label

  def setAccessible(component: JComponent, name: String, description: String): Unit =
    val context = component.getAccessibleContext
    context.setAccessibleName(name)
    context.setAccessibleDescription(description)

  def bindEscape(dialog: JDialog)(action: => Unit): Unit =
    dialog.getRootPane.registerKeyboardAction(
      _ => action,
      KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0),
      JComponent.WHEN_IN_FOCUSED_WINDOW
    )

  def bindContextMenuKey(component: JComponent)(action: => Unit): Unit =
    val actionName = "show-context-menu"
    component.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).put(
      KeyStroke.getKeyStroke(KeyEvent.VK_F10, InputEvent.SHIFT_DOWN_MASK),
      actionName
    )
    component.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).put(
      KeyStroke.getKeyStroke(KeyEvent.VK_CONTEXT_MENU, 0),
      actionName
    )
    component.getActionMap.put(
      actionName,
      new javax.swing.AbstractAction:
        override def actionPerformed(event: java.awt.event.ActionEvent): Unit = action
    )

  def onTextChanged(component: JTextComponent)(callback: => Unit): Unit =
    component.getDocument.addDocumentListener(new DocumentListener:
      override def insertUpdate(event: DocumentEvent): Unit = callback
      override def removeUpdate(event: DocumentEvent): Unit = callback
      override def changedUpdate(event: DocumentEvent): Unit = callback
    )
end UiDialogSupport
