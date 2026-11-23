package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.AutoHideScrollPane

import java.awt.Dimension
import javax.swing.JLabel

class AutoHideScrollPaneSuite extends munit.FunSuite:
  test("auto-hide scroll panes stay shrinkable inside split panes") {
    val pane = AutoHideScrollPane(JLabel("Details"))

    assertEquals(pane.getMinimumSize, Dimension(0, 0))
  }
end AutoHideScrollPaneSuite
