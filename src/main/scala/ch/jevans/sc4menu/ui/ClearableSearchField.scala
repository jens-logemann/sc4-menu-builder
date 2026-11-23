package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{Cursor, Dimension, Insets}
import java.awt.event.{MouseAdapter, MouseEvent}
import javax.swing.{BorderFactory, JButton, JPanel, JTextField, SwingUtilities}

final class ClearableSearchField(columns: Int = 0) extends JPanel(null):
  val field: JTextField = if columns > 0 then JTextField(columns) else JTextField()
  private val clearButton = JButton("x")
  private val baseMargin: Insets = copyInsets(field.getMargin)
  private var mouseInside = false

  setOpaque(false)
  configureClearButton()
  UiDialogSupport.onTextChanged(field)(updateClearButtonVisibility())
  add(field)
  add(clearButton)
  setComponentZOrder(clearButton, 0)

  override def doLayout(): Unit =
    val width = getWidth
    val height = getHeight
    field.setBounds(0, 0, width, height)
    val buttonWidth = math.max(22, clearButton.getPreferredSize.width)
    val buttonHeight = math.min(math.max(18, clearButton.getPreferredSize.height), math.max(18, height - 4))
    clearButton.setBounds(
      math.max(0, width - buttonWidth - 4),
      math.max(0, (height - buttonHeight) / 2),
      buttonWidth,
      buttonHeight
    )

  override def getPreferredSize: Dimension = field.getPreferredSize
  override def getMinimumSize: Dimension = field.getMinimumSize
  override def getMaximumSize: Dimension = field.getMaximumSize
  override def isOptimizedDrawingEnabled: Boolean = false

  def refreshLocalizedTexts(): Unit =
    clearButton.setToolTipText(HtmlTooltips.simple(I18n.text("search.clear.title"), I18n.text("search.clear.description")))
    clearButton.getAccessibleContext.setAccessibleName(I18n.text("search.clear.title"))
    clearButton.getAccessibleContext.setAccessibleDescription(I18n.text("search.clear.description"))

  private def configureClearButton(): Unit =
    clearButton.setFocusable(false)
    clearButton.setBorder(BorderFactory.createEmptyBorder(0, 6, 0, 6))
    clearButton.setContentAreaFilled(false)
    clearButton.setOpaque(false)
    clearButton.setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR))
    refreshLocalizedTexts()
    clearButton.setVisible(false)
    clearButton.addActionListener { _ =>
      field.setText("")
      field.requestFocusInWindow()
      updateClearButtonVisibility()
    }
    val hoverListener = new MouseAdapter:
      override def mouseEntered(event: MouseEvent): Unit =
        mouseInside = true
        updateClearButtonVisibility()

      override def mouseExited(event: MouseEvent): Unit =
        SwingUtilities.invokeLater(() => {
          mouseInside = field.getMousePosition != null || clearButton.getMousePosition != null
          updateClearButtonVisibility()
        })
    field.addMouseListener(hoverListener)
    clearButton.addMouseListener(hoverListener)
    addMouseListener(hoverListener)

  private def updateClearButtonVisibility(): Unit =
    val visible = mouseInside && field.getText.nonEmpty
    clearButton.setVisible(visible)
    val rightMargin = if visible then math.max(baseMargin.right, 28) else baseMargin.right
    val targetMargin = Insets(baseMargin.top, baseMargin.left, baseMargin.bottom, rightMargin)
    if !sameInsets(field.getMargin, targetMargin) then field.setMargin(targetMargin)
    field.repaint()

  private def copyInsets(value: Insets | Null): Insets =
    Option(value).map(insets => Insets(insets.top, insets.left, insets.bottom, insets.right)).getOrElse(Insets(0, 0, 0, 0))

  private def sameInsets(first: Insets | Null, second: Insets): Boolean =
    Option(first).exists(insets =>
      insets.top == second.top &&
        insets.left == second.left &&
        insets.bottom == second.bottom &&
        insets.right == second.right
    )

  private[sc4menu] def setHoverForTest(inside: Boolean): Unit =
    mouseInside = inside
    updateClearButtonVisibility()

  private[sc4menu] def clearButtonForTest: JButton =
    clearButton
end ClearableSearchField
