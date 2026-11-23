package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.UiSplitPaneSupport

import java.awt.Dimension
import javax.swing.{JLabel, JSplitPane, SwingUtilities}

class UiSplitPaneSupportSuite extends munit.FunSuite:
  test("clamps collapsed leading side back to minimum width") {
    val split = splitPane(width = 1100, divider = 120)

    UiSplitPaneSupport.clampHorizontalDivider(split, minimumLeadingWidth = 320, minimumTrailingWidth = 620)

    assertEquals(split.getDividerLocation, 320)
  }

  test("clamps oversized leading side to preserve trailing minimum width") {
    val split = splitPane(width = 1100, divider = 700)

    UiSplitPaneSupport.clampHorizontalDivider(split, minimumLeadingWidth = 320, minimumTrailingWidth = 620)

    assertEquals(split.getDividerLocation, 480)
  }

  test("keeps divider unchanged when both sides are usable") {
    val split = splitPane(width = 1100, divider = 420)

    UiSplitPaneSupport.clampHorizontalDivider(split, minimumLeadingWidth = 320, minimumTrailingWidth = 620)

    assertEquals(split.getDividerLocation, 420)
  }

  test("stable divider keeps one-pixel visual layout") {
    val split = splitPane(width = 1100, divider = 420)

    UiSplitPaneSupport.installStableHorizontalDivider(
      split,
      minimumLeadingWidth = 320,
      minimumTrailingWidth = 620,
      defaultDividerLocation = 420
    )

    assertEquals(split.getDividerSize, 1)
  }

  test("thin detail divider keeps one-pixel layout while enabling continuous drag updates") {
    val split = JSplitPane(JSplitPane.VERTICAL_SPLIT, JLabel("Rows"), JLabel("Details"))

    UiSplitPaneSupport.installThinDetailDivider(split)

    assertEquals(split.getDividerSize, UiSplitPaneSupport.VisualDividerSize)
    assert(split.isContinuousLayout)
  }

  test("restore divider waits until split pane has a real size") {
    val leading = JLabel("Rows")
    leading.setMinimumSize(Dimension(0, 180))
    val trailing = JLabel("Details")
    trailing.setMinimumSize(Dimension(0, 120))
    val split = JSplitPane(JSplitPane.VERTICAL_SPLIT, leading, trailing)
    UiSplitPaneSupport.installThinDetailDivider(split)
    var applied = Vector.empty[Int]
    var restoredCount = 0

    UiSplitPaneSupport.restoreDividerWhenReady(
      split,
      desiredLocation = 520,
      applyDividerLocation = (pane, location) =>
        applied :+= location
        pane.setDividerLocation(location),
      afterRestored = () => restoredCount += 1
    )
    SwingUtilities.invokeAndWait(() => ())

    assertEquals(applied, Vector.empty)
    assertEquals(restoredCount, 0)

    split.setSize(500, 600)
    SwingUtilities.invokeAndWait(() => ())

    assertEquals(applied, Vector(478))
    assertEquals(restoredCount, 1)

    split.setSize(500, 700)
    SwingUtilities.invokeAndWait(() => ())

    assertEquals(applied, Vector(478))
    assertEquals(restoredCount, 1)
  }

  private def splitPane(width: Int, divider: Int): JSplitPane =
    val split = JSplitPane(JSplitPane.HORIZONTAL_SPLIT, JLabel("Tree"), JLabel("Content"))
    split.setSize(width, 700)
    split.setDividerLocation(divider)
    split
