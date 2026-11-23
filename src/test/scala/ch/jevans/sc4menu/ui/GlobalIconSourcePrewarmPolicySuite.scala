package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.GlobalIconSourcePrewarmPolicy

class GlobalIconSourcePrewarmPolicySuite extends munit.FunSuite:
  test("target analysis only requests global icon prewarm for all-entry non-icon analysis") {
    assert(GlobalIconSourcePrewarmPolicy.afterTargetAnalysis(parentId = None, entryDisplaysIncludeIcons = false))
    assert(!GlobalIconSourcePrewarmPolicy.afterTargetAnalysis(parentId = None, entryDisplaysIncludeIcons = true))
    assert(!GlobalIconSourcePrewarmPolicy.afterTargetAnalysis(parentId = Some("0x12345678"), entryDisplaysIncludeIcons = false))
  }
end GlobalIconSourcePrewarmPolicySuite
