package ch.jevans.sc4menu.ui

class EntryEditControllerSuite extends munit.FunSuite:
  test("batch move labels and tooltips use the source scope, not the candidate count") {
    assertEquals(
      EntryEditController.batchMoveLabel(EntryBatchMoveScope.SamePackage),
      "Move entries from same DAT here"
    )
    assertEquals(
      EntryEditController.batchMoveTooltip(EntryBatchMoveScope.SamePackage),
      "Move all currently known entries from the same source DAT into the selected menu."
    )
    assertEquals(
      EntryEditController.batchMoveLabel(EntryBatchMoveScope.SameFolder),
      "Move entries from same folder here"
    )
    assertEquals(
      EntryEditController.batchMoveTooltip(EntryBatchMoveScope.SameFolder),
      "Move all currently known entries from the same source folder into the selected menu."
    )
  }
end EntryEditControllerSuite
