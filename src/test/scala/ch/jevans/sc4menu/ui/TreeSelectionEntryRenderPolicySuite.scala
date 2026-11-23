package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.TreeSelectionEntryRenderPolicy

class TreeSelectionEntryRenderPolicySuite extends munit.FunSuite:
  test("user tree selections always render entries") {
    assert(TreeSelectionEntryRenderPolicy.shouldRenderEntries(true, Some("0x1"), Some("0x1")))
  }

  test("programmatic same-parent reselection skips entry rendering") {
    assert(!TreeSelectionEntryRenderPolicy.shouldRenderEntries(false, Some("0x1"), Some("0x1")))
  }

  test("programmatic parent changes still render entries to keep scope aligned") {
    assert(TreeSelectionEntryRenderPolicy.shouldRenderEntries(false, Some("0x2"), Some("0x1")))
  }

  test("drag target selections do not render entries") {
    assert(!TreeSelectionEntryRenderPolicy.shouldRenderEntries(true, Some("0x2"), Some("0x1"), dragInProgress = true))
  }
end TreeSelectionEntryRenderPolicySuite
