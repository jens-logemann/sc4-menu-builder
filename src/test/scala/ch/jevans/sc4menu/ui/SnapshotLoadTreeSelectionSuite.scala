package ch.jevans.sc4menu.ui

class SnapshotLoadTreeSelectionSuite extends munit.FunSuite:
  test("capture prefers the currently selected tree parent") {
    val state = SnapshotLoadTreeSelection.capture(
      selectedTreeParentId = Some("0xSELECTED"),
      currentEntryParent = Some("0xCURRENT"),
      savedTreeParentId = Some("0xSAVED")
    )

    assertEquals(state.parentId, Some("0xSELECTED"))
    assert(!state.shouldSelectFirstProvisionalRow)
  }

  test("capture falls back to current entry parent before saved preference") {
    val state = SnapshotLoadTreeSelection.capture(
      selectedTreeParentId = None,
      currentEntryParent = Some("0xCURRENT"),
      savedTreeParentId = Some("0xSAVED")
    )

    assertEquals(state.parentId, Some("0xCURRENT"))
    assert(!state.shouldSelectFirstProvisionalRow)
  }

  test("capture uses saved tree parent when no live selection exists") {
    val state = SnapshotLoadTreeSelection.capture(
      selectedTreeParentId = None,
      currentEntryParent = None,
      savedTreeParentId = Some("0xSAVED")
    )

    assertEquals(state.parentId, Some("0xSAVED"))
    assert(!state.shouldSelectFirstProvisionalRow)
  }

  test("provisional tree selects the first row only without a restore target") {
    val state = SnapshotLoadTreeSelection.capture(
      selectedTreeParentId = None,
      currentEntryParent = None,
      savedTreeParentId = None
    )

    assertEquals(state.parentId, None)
    assert(state.shouldSelectFirstProvisionalRow)
  }
end SnapshotLoadTreeSelectionSuite
