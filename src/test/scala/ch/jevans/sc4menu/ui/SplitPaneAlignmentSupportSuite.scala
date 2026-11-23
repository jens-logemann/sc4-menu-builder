package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.SplitPaneAlignmentSupport

import javax.swing.{JLabel, JSplitPane, SwingUtilities}

class SplitPaneAlignmentSupportSuite extends munit.FunSuite:
  test("clamps aligned divider to preserve both split-pane sides") {
    assertEquals(
      SplitPaneAlignmentSupport.clampedLocation(
        height = 600,
        desired = 40,
        minimumLeadingSize = 180,
        minimumTrailingSize = 120
      ),
      180
    )
    assertEquals(
      SplitPaneAlignmentSupport.clampedLocation(
        height = 600,
        desired = 560,
        minimumLeadingSize = 180,
        minimumTrailingSize = 120
      ),
      480
    )
    assertEquals(
      SplitPaneAlignmentSupport.clampedLocation(
        height = 600,
        desired = 320,
        minimumLeadingSize = 180,
        minimumTrailingSize = 120
      ),
      320
    )
  }

  test("collapsed split panes fall back to a midpoint") {
    assertEquals(
      SplitPaneAlignmentSupport.clampedLocation(
        height = 220,
        desired = 190,
        minimumLeadingSize = 180,
        minimumTrailingSize = 120
      ),
      110
    )
  }

  test("realign uses supplied programmatic setter only when divider moves") {
    val split = showingSplitPane(height = 600, divider = 220)
    var appliedLocations = Vector.empty[Int]

    SplitPaneAlignmentSupport.realign(
      split,
      _ => Some(320),
      defaultLocation = 420,
      minimumLeadingSize = 180,
      minimumTrailingSize = 120,
      applyDividerLocation = (pane, location) =>
        appliedLocations :+= location
        pane.setDividerLocation(location)
    )
    SwingUtilities.invokeAndWait(() => ())

    assertEquals(appliedLocations, Vector(320))
    assertEquals(split.getDividerLocation, 320)

    SplitPaneAlignmentSupport.realign(
      split,
      _ => Some(320),
      defaultLocation = 420,
      minimumLeadingSize = 180,
      minimumTrailingSize = 120,
      applyDividerLocation = (_, location) => appliedLocations :+= location
    )
    SwingUtilities.invokeAndWait(() => ())

    assertEquals(appliedLocations, Vector(320))
  }

  private def showingSplitPane(height: Int, divider: Int): JSplitPane =
    val split = new JSplitPane(JSplitPane.VERTICAL_SPLIT, JLabel("Rows"), JLabel("Details")):
      override def isShowing: Boolean = true
    split.setSize(500, height)
    split.setDividerLocation(divider)
    split
end SplitPaneAlignmentSupportSuite
