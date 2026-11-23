package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BorderLayout, Color, Font}
import javax.swing.{BorderFactory, JButton, JLabel, JPanel, SwingConstants, UIManager}

final class RefreshRequiredBanner(refreshAction: () => Unit) extends JPanel(BorderLayout(12, 0)):
  private val iconLabel = JLabel("!")
  private val textLabel = JLabel()
  private val refreshButton = JButton()

  setVisible(false)
  setOpaque(true)
  setBackground(Color(0x2f2614))
  setBorder(BorderFactory.createCompoundBorder(
    BorderFactory.createLineBorder(Color(0x8a6928)),
    BorderFactory.createEmptyBorder(8, 12, 8, 12)
  ))

  iconLabel.setHorizontalAlignment(SwingConstants.CENTER)
  iconLabel.setForeground(Color(0xf0c05a))
  iconLabel.setFont(iconLabel.getFont.deriveFont(Font.BOLD, 16f))
  add(iconLabel, BorderLayout.WEST)

  textLabel.setForeground(UIManager.getColor("Label.foreground"))
  add(textLabel, BorderLayout.CENTER)

  refreshButton.addActionListener(_ => refreshAction())
  refreshButton.putClientProperty("JButton.buttonType", "roundRect")
  add(refreshButton, BorderLayout.EAST)
  refreshTexts()

  def showWarning(title: String, message: String): Unit =
    val text =
      s"""<html><b>${HtmlTooltips.escape(title)}</b>&nbsp;&nbsp;${HtmlTooltips.escape(message)}</html>"""
    textLabel.setText(text)
    textLabel.setToolTipText(HtmlTooltips.simple(title, message))
    iconLabel.setToolTipText(textLabel.getToolTipText)
    refreshButton.setToolTipText(textLabel.getToolTipText)
    getAccessibleContext.setAccessibleName(title)
    getAccessibleContext.setAccessibleDescription(message)
    setVisible(true)
    revalidate()
    repaint()

  def hideBanner(): Unit =
    setVisible(false)
    revalidate()
    repaint()

  def refreshTexts(): Unit =
    refreshButton.setText(I18n.text("common.refresh"))
    refreshButton.getAccessibleContext.setAccessibleName(I18n.text("common.refresh"))

  private[ui] def displayedTextForTest: String =
    textLabel.getText

  private[ui] def refreshButtonTextForTest: String =
    refreshButton.getText

  private[ui] def clickRefreshForTest(): Unit =
    refreshButton.doClick()
