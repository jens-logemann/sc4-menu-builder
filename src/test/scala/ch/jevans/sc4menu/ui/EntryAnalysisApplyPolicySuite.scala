package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

class EntryAnalysisApplyPolicySuite extends munit.FunSuite:
  private val snapshot = null.asInstanceOf[MenuBuilderSnapshot]

  test("applies analysis when snapshot and parent still match") {
    assert(
      EntryAnalysisApplyPolicy.canApply(
        capturedSnapshot = snapshot,
        activeSnapshot = Some(snapshot),
        capturedParentId = Some("0x12345678"),
        activeParentId = Some("0x12345678"),
        sameSnapshot = (_, _) => true
      )
    )
  }

  test("rejects analysis when no active snapshot remains") {
    assert(
      !EntryAnalysisApplyPolicy.canApply(
        capturedSnapshot = snapshot,
        activeSnapshot = None,
        capturedParentId = Some("0x12345678"),
        activeParentId = Some("0x12345678"),
        sameSnapshot = (_, _) => true
      )
    )
  }

  test("rejects analysis when the active snapshot changed") {
    assert(
      !EntryAnalysisApplyPolicy.canApply(
        capturedSnapshot = snapshot,
        activeSnapshot = Some(snapshot),
        capturedParentId = Some("0x12345678"),
        activeParentId = Some("0x12345678"),
        sameSnapshot = (_, _) => false
      )
    )
  }

  test("rejects analysis when the active parent changed") {
    assert(
      !EntryAnalysisApplyPolicy.canApply(
        capturedSnapshot = snapshot,
        activeSnapshot = Some(snapshot),
        capturedParentId = Some("0x12345678"),
        activeParentId = Some("0x87654321"),
        sameSnapshot = (_, _) => true
      )
    )
  }
