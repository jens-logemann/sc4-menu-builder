package ch.jevans.sc4menu.ui

class StartupEntryRenderSelectionSuite extends munit.FunSuite:
  test("selects pending tree parent for startup This Menu rendering") {
    val selected =
      StartupEntryRenderSelection.parentForInitialRender(
        startup = true,
        entriesTabSelected = true,
        filterBySelectedMenu = true,
        pendingTreeParentId = Some("0xPENDING"),
        currentEntryParent = Some("0xCURRENT"),
        savedEntryParentId = Some("0xENTRY"),
        savedTreeParentId = Some("0xTREE")
      )

    assertEquals(selected, Some(Some("0xPENDING")))
  }

  test("falls back to saved entry parent before saved tree parent") {
    val selected =
      StartupEntryRenderSelection.parentForInitialRender(
        startup = true,
        entriesTabSelected = true,
        filterBySelectedMenu = true,
        pendingTreeParentId = None,
        currentEntryParent = None,
        savedEntryParentId = Some("0xENTRY"),
        savedTreeParentId = Some("0xTREE")
      )

    assertEquals(selected, Some(Some("0xENTRY")))
  }

  test("renders All Entries directly when selected menu filtering is off") {
    val selected =
      StartupEntryRenderSelection.parentForInitialRender(
        startup = true,
        entriesTabSelected = true,
        filterBySelectedMenu = false,
        pendingTreeParentId = Some("0xPENDING"),
        currentEntryParent = Some("0xCURRENT"),
        savedEntryParentId = Some("0xENTRY"),
        savedTreeParentId = Some("0xTREE")
      )

    assertEquals(selected, Some(None))
  }

  test("does not render entries directly outside startup or Entries tab") {
    val notStartup =
      StartupEntryRenderSelection.parentForInitialRender(
        startup = false,
        entriesTabSelected = true,
        filterBySelectedMenu = true,
        pendingTreeParentId = Some("0xPENDING"),
        currentEntryParent = None,
        savedEntryParentId = None,
        savedTreeParentId = None
      )
    val notEntriesTab =
      StartupEntryRenderSelection.parentForInitialRender(
        startup = true,
        entriesTabSelected = false,
        filterBySelectedMenu = true,
        pendingTreeParentId = Some("0xPENDING"),
        currentEntryParent = None,
        savedEntryParentId = None,
        savedTreeParentId = None
      )

    assertEquals(notStartup, None)
    assertEquals(notEntriesTab, None)
  }
end StartupEntryRenderSelectionSuite
