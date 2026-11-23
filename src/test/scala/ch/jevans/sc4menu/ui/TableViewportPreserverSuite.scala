package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{TableViewportPreserver, TableViewportState}

import java.awt.Point

class TableViewportPreserverSuite extends munit.FunSuite:
  test("pending table viewport anchors survive intermediate models without the anchor row") {
    val state = TableViewportState(Point(0, 160), Some("stable-row"), 4)

    assert(!TableViewportPreserver.canResolve(state, Vector("temporary-row")))
    assert(TableViewportPreserver.canResolve(state, Vector("temporary-row", "stable-row")))
  }

  test("pixel-only table viewport states can always be restored") {
    val state = TableViewportState[String](Point(0, 160), None, 0)

    assert(TableViewportPreserver.canResolve(state, Vector.empty))
  }
end TableViewportPreserverSuite
