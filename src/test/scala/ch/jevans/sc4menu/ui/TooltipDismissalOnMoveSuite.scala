package ch.jevans.sc4menu.ui

import java.awt.Point
import javax.swing.{JLabel, JPanel, JToolTip}

import ch.jevans.sc4menu.ui.{Sc4pacLookAndFeel, TooltipDismissalOnMove}

class TooltipDismissalOnMoveSuite extends munit.FunSuite:
  override def beforeAll(): Unit =
    Sc4pacLookAndFeel.setup()

  test("movement at or below the threshold keeps the tooltip") {
    val previous = Point(10, 10)

    assert(!TooltipDismissalOnMove.shouldDismiss(previous, Point(16, 10), thresholdPixels = 6))
    assert(!TooltipDismissalOnMove.shouldDismiss(previous, Point(13, 14), thresholdPixels = 6))
  }

  test("movement beyond the threshold dismisses the tooltip") {
    val previous = Point(10, 10)

    assert(TooltipDismissalOnMove.shouldDismiss(previous, Point(17, 10), thresholdPixels = 6))
    assert(TooltipDismissalOnMove.shouldDismiss(previous, Point(15, 15), thresholdPixels = 6))
  }

  test("tooltip event source is detected for the tooltip itself and its children") {
    val tooltip = JToolTip()
    val child = JLabel("Details")
    tooltip.add(child)

    assert(TooltipDismissalOnMove.isTooltipEventSource(tooltip))
    assert(TooltipDismissalOnMove.isTooltipEventSource(child))
  }

  test("ordinary components are not treated as tooltip event sources") {
    assert(!TooltipDismissalOnMove.isTooltipEventSource(JPanel()))
  }
end TooltipDismissalOnMoveSuite
