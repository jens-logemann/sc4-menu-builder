package ch.jevans.sc4menu.ui

import java.awt.{BorderLayout, Dimension, Graphics}
import javax.swing.{BorderFactory, Icon, JComponent, JLabel, JPanel, JToolTip, SwingConstants, UIManager}

object IconTooltips:
  final case class Content(html: String, icon: Option[Icon])

  private val IconClientProperty = "ch.jevans.sc4menu.ui.tooltip.icon"

  def create(owner: JComponent): JToolTip =
    val tooltip = IconHtmlToolTip(owner)
    tooltip.setComponent(owner)
    tooltip

  def setIcon(owner: JComponent, icon: Option[Icon]): Unit =
    owner.putClientProperty(IconClientProperty, icon.orNull)

  private def icon(owner: JComponent): Option[Icon] =
    Option(owner.getClientProperty(IconClientProperty)).collect { case value: Icon => value }

  private final class IconHtmlToolTip(owner: JComponent) extends JToolTip:
    private val iconLabel = JLabel()
    private val textLabel = JLabel()
    private val content = JPanel(BorderLayout(10, 0))

    setLayout(BorderLayout())
    setOpaque(true)
    setBackground(UIManager.getColor("ToolTip.background"))
    setForeground(UIManager.getColor("ToolTip.foreground"))
    setBorder(
      BorderFactory.createCompoundBorder(
        UIManager.getBorder("ToolTip.border"),
        BorderFactory.createEmptyBorder(8, 10, 8, 10)
      )
    )
    iconLabel.setVerticalAlignment(SwingConstants.TOP)
    textLabel.setVerticalAlignment(SwingConstants.TOP)
    content.setOpaque(false)
    content.add(iconLabel, BorderLayout.WEST)
    content.add(textLabel, BorderLayout.CENTER)
    add(content, BorderLayout.CENTER)

    override def setTipText(tipText: String): Unit =
      super.setTipText(tipText)
      textLabel.setText(Option(tipText).getOrElse(""))
      val currentIcon = IconTooltips.icon(owner)
      iconLabel.setIcon(currentIcon.orNull)
      iconLabel.setVisible(currentIcon.nonEmpty)
      revalidate()

    override def paintComponent(graphics: Graphics): Unit =
      graphics.setColor(getBackground)
      graphics.fillRect(0, 0, getWidth, getHeight)

    override def getPreferredSize: Dimension =
      val insets = getInsets
      val preferred = content.getPreferredSize
      Dimension(
        preferred.width + insets.left + insets.right,
        preferred.height + insets.top + insets.bottom
      )
