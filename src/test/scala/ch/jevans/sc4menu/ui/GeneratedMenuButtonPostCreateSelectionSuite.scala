package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.GeneratedMenuButtonPostCreateSelection

class GeneratedMenuButtonPostCreateSelectionSuite extends munit.FunSuite:
  test("keeps the creation parent selected when it was already the active tree node") {
    val result =
      GeneratedMenuButtonPostCreateSelection.selectParentAfterCreate(
        creationParentId = "0xAAAA0001",
        selectedTreeParentId = Some("0xaaaa0001"),
        currentEntryParent = Some("0xBBBB0002")
      )

    assertEquals(result, Some("0xAAAA0001"))
  }

  test("preserves another selected tree node for ad-hoc button creation") {
    val result =
      GeneratedMenuButtonPostCreateSelection.selectParentAfterCreate(
        creationParentId = "0xAAAA0001",
        selectedTreeParentId = Some("0xBBBB0002"),
        currentEntryParent = Some("0xCCCC0003")
      )

    assertEquals(result, Some("0xBBBB0002"))
  }

  test("falls back to the current entry parent when no tree row is selected") {
    val result =
      GeneratedMenuButtonPostCreateSelection.selectParentAfterCreate(
        creationParentId = "0xAAAA0001",
        selectedTreeParentId = None,
        currentEntryParent = Some("0xCCCC0003")
      )

    assertEquals(result, Some("0xCCCC0003"))
  }

end GeneratedMenuButtonPostCreateSelectionSuite
