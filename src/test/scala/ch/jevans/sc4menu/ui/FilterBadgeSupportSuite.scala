package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.FilterBadgeSupport

class FilterBadgeSupportSuite extends munit.FunSuite:
  test("selected counts checked filter controls") {
    assertEquals(FilterBadgeSupport.selected(false, true, false, true), 2)
  }

  test("selectedAvailable ignores unavailable checked filters") {
    assertEquals(
      FilterBadgeSupport.selectedAvailable(
        true -> true,
        true -> false,
        false -> true
      ),
      1
    )
  }
