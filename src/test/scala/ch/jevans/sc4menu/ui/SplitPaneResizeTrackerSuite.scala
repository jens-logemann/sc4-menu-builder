package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.SplitPaneResizeTracker

import javax.swing.{JLabel, JSplitPane}

class SplitPaneResizeTrackerSuite extends munit.FunSuite:
  test("reports size changes once per observed resize") {
    val split = JSplitPane(JSplitPane.VERTICAL_SPLIT, JLabel("Rows"), JLabel("Details"))
    split.setSize(400, 600)
    val tracker = SplitPaneResizeTracker()

    tracker.remember(split)
    assert(!tracker.resizedSinceLastCheck(split))

    split.setSize(400, 720)
    assert(tracker.resizedSinceLastCheck(split))
    assert(!tracker.resizedSinceLastCheck(split))
  }
end SplitPaneResizeTrackerSuite
