package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.TreeEntrySummaryRenderPolicy

class TreeEntrySummaryRenderPolicySuite extends munit.FunSuite:
  test("keeps provisional tree while summary is still missing") {
    assert(TreeEntrySummaryRenderPolicy.shouldKeepProvisionalTree(summaryReady = false, currentTreeRows = 1))
  }

  test("renders real tree immediately after cached summary becomes available") {
    assert(!TreeEntrySummaryRenderPolicy.shouldKeepProvisionalTree(summaryReady = true, currentTreeRows = 1))
  }

  test("renders real tree when no provisional rows are visible") {
    assert(!TreeEntrySummaryRenderPolicy.shouldKeepProvisionalTree(summaryReady = false, currentTreeRows = 0))
  }
end TreeEntrySummaryRenderPolicySuite
