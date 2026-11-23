package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BasicStroke, Color, Component, Graphics, Graphics2D, RenderingHints}
import java.awt.geom.{Area, Ellipse2D, Path2D}
import javax.swing.{BorderFactory, Icon, JButton, JMenuItem, JPopupMenu, UIManager}

final class MaintenanceMenuButton(actions: MaintenanceMenuButton.Actions) extends JButton:
  setIcon(MaintenanceMenuButton.CogIcon())
  setMargin(java.awt.Insets(4, 10, 4, 10))
  refreshTexts()
  addActionListener(_ => showMenu())

  def refreshTexts(): Unit =
    val label = I18n.text("maintenance.title")
    val description = I18n.text("maintenance.tooltip")
    setToolTipText(HtmlTooltips.simple(label, description))
    UiDialogSupport.setAccessible(this, label, description)

  private[ui] def buildPopup(): JPopupMenu =
    val popup = JPopupMenu()
    popup.setBorder(BorderFactory.createLineBorder(java.awt.Color(0x4f455f)))
    popup.add(actionItem(
      I18n.text("maintenance.projectHealth"),
      I18n.text("maintenance.projectHealth.tooltip"),
      actions.openProjectHealth
    ))
    popup.add(actionItem(
      I18n.text("maintenance.rebuildManagedOutput"),
      I18n.text("maintenance.rebuildManagedOutput.tooltip"),
      actions.rebuildManagedOutput,
      enabled = actions.canRebuildManagedOutput()
    ))
    popup.add(actionItem(
      I18n.text("maintenance.refreshIndexes"),
      I18n.text("maintenance.refreshIndexes.tooltip"),
      actions.refreshIndexes
    ))
    popup.addSeparator()
    popup.add(actionItem(
      I18n.text("maintenance.rebuildCaches"),
      I18n.text("maintenance.rebuildCaches.tooltip"),
      actions.rebuildCaches
    ))
    popup.add(actionItem(
      I18n.text("maintenance.cleanOldCaches"),
      I18n.text("maintenance.cleanOldCaches.tooltip"),
      actions.cleanOldCaches
    ))
    popup.add(actionItem(
      I18n.text("maintenance.resetUi"),
      I18n.text("maintenance.resetUi.tooltip"),
      actions.resetUi
    ))
    popup.add(actionItem(
      I18n.text("maintenance.resetTutorials"),
      I18n.text("maintenance.resetTutorials.tooltip"),
      actions.resetTutorials
    ))
    popup.addSeparator()
    popup.add(actionItem(
      I18n.text("maintenance.settings"),
      I18n.text("maintenance.settings.tooltip"),
      actions.openSettings
    ))
    popup.add(actionItem(
      I18n.text("maintenance.revealOutput"),
      I18n.text("maintenance.revealOutput.tooltip"),
      actions.revealOutputFolder
    ))
    popup.add(actionItem(
      I18n.text("maintenance.revealLogs"),
      I18n.text("maintenance.revealLogs.tooltip"),
      actions.revealLogsFolder
    ))
    popup.addSeparator()
    popup.add(actionItem(
      I18n.text("maintenance.help"),
      I18n.text("maintenance.help.tooltip"),
      actions.showHelp
    ))
    popup.add(actionItem(
      I18n.text("maintenance.about"),
      I18n.text("maintenance.about.tooltip"),
      actions.showAbout
    ))
    popup

  private def showMenu(): Unit =
    buildPopup().show(this, 0, getHeight)

  private def actionItem(label: String, tooltip: String, action: () => Unit, enabled: Boolean = true): JMenuItem =
    val item = JMenuItem(label)
    item.setEnabled(enabled)
    item.setToolTipText(HtmlTooltips.simple(label.stripSuffix("..."), tooltip))
    item.addActionListener(_ => action())
    item
end MaintenanceMenuButton

object MaintenanceMenuButton:
  final class CogIcon(size: Int = 18) extends Icon:
    override def getIconWidth: Int = size
    override def getIconHeight: Int = size

    override def paintIcon(component: Component, graphics: Graphics, x: Int, y: Int): Unit =
      val g = graphics.create().asInstanceOf[Graphics2D]
      try
        g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
        val foreground =
          if !component.isEnabled then Color(0x6f6878)
          else Option(UIManager.getColor("Button.foreground")).getOrElse(Color(0xded7e4))
        val cx = x + size / 2.0
        val cy = y + size / 2.0
        val outer = size * 0.48
        val root = size * 0.36
        val hole = size * 0.17
        val teeth = 8
        val path = Path2D.Double()
        for index <- 0 until teeth * 2 do
          val radius = if index % 2 == 0 then outer else root
          val angle = -Math.PI / 2.0 + index * Math.PI / teeth
          val px = cx + Math.cos(angle) * radius
          val py = cy + Math.sin(angle) * radius
          if index == 0 then path.moveTo(px, py) else path.lineTo(px, py)
        path.closePath()

        val gear = Area(path)
        gear.subtract(Area(Ellipse2D.Double(cx - hole, cy - hole, hole * 2.0, hole * 2.0)))
        g.setColor(foreground)
        g.fill(gear)

        g.setStroke(BasicStroke(1.1f, BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND))
        g.setColor(Color(foreground.getRed, foreground.getGreen, foreground.getBlue, 190))
        g.draw(Ellipse2D.Double(cx - root * 0.76, cy - root * 0.76, root * 1.52, root * 1.52))
      finally g.dispose()

  final case class Actions(
      openProjectHealth: () => Unit,
      rebuildManagedOutput: () => Unit,
      rebuildCaches: () => Unit,
      cleanOldCaches: () => Unit,
      refreshIndexes: () => Unit,
      resetUi: () => Unit,
      resetTutorials: () => Unit,
      revealOutputFolder: () => Unit,
      revealLogsFolder: () => Unit,
      openSettings: () => Unit,
      showHelp: () => Unit,
      showAbout: () => Unit,
      canRebuildManagedOutput: () => Boolean
  )
end MaintenanceMenuButton
