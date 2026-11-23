package ch.jevans.sc4menu.ui

import com.formdev.flatlaf.FlatClientProperties

import java.awt.FlowLayout
import javax.swing.{JComponent, JPanel, JTabbedPane}

object MainTabPaneSupport:
  def installTrailingMaintenance(tabs: JTabbedPane, maintenanceButton: JComponent): Unit =
    tabs.putClientProperty(FlatClientProperties.TABBED_PANE_TRAILING_COMPONENT, trailingMaintenanceContainer(maintenanceButton))

  private[ui] def trailingMaintenanceContainer(maintenanceButton: JComponent): JComponent =
    val panel = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 0))
    panel.setOpaque(false)
    panel.add(maintenanceButton)
    panel
end MainTabPaneSupport
