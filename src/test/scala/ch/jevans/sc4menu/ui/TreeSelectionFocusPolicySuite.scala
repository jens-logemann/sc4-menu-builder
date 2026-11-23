package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.TreeSelectionFocusPolicy

class TreeSelectionFocusPolicySuite extends munit.FunSuite:
  test("user-initiated tree selections may transfer focus to the active table") {
    assert(TreeSelectionFocusPolicy.shouldTransferFocus(userInitiatedSelection = true))
  }

  test("programmatic tree selections keep the current focus owner") {
    assert(!TreeSelectionFocusPolicy.shouldTransferFocus(userInitiatedSelection = false))
  }
end TreeSelectionFocusPolicySuite
