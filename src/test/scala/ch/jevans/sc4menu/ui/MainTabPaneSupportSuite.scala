package ch.jevans.sc4menu.ui

import com.formdev.flatlaf.FlatClientProperties

import javax.swing.{JButton, JPanel, JTabbedPane}

class MainTabPaneSupportSuite extends munit.FunSuite:
  test("places a stretchable maintenance container in the trailing tab area") {
    val tabs = JTabbedPane()
    val maintenance = JButton("Maintenance")

    MainTabPaneSupport.installTrailingMaintenance(tabs, maintenance)

    val component = tabs.getClientProperty(FlatClientProperties.TABBED_PANE_TRAILING_COMPONENT)
    assert(component.isInstanceOf[JPanel])
    assertEquals(component.asInstanceOf[JPanel].getComponent(0), maintenance)
  }

  test("trailing maintenance container does not make the button absorb filler width") {
    val maintenance = JButton("Maintenance")
    val container = MainTabPaneSupport.trailingMaintenanceContainer(maintenance)
    val originalPreferredWidth = maintenance.getPreferredSize.width

    container.setBounds(0, 0, 500, maintenance.getPreferredSize.height)
    container.doLayout()

    assertEquals(maintenance.getWidth, originalPreferredWidth)
  }
end MainTabPaneSupportSuite
