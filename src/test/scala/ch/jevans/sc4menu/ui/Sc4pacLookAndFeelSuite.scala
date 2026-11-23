package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.Sc4pacLookAndFeel

import javax.swing.ToolTipManager

class Sc4pacLookAndFeelSuite extends munit.FunSuite:
  test("configures readable tooltip timing") {
    Sc4pacLookAndFeel.setup()
    val manager = ToolTipManager.sharedInstance()

    assert(manager.getDismissDelay >= 60000)
    assert(manager.getInitialDelay <= 800)
    assert(manager.getReshowDelay <= 200)
  }
end Sc4pacLookAndFeelSuite
