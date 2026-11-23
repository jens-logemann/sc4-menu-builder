package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.MenuLabelText

class MenuLabelTextSuite extends munit.FunSuite:
  test("removes trailing button ID from menu labels") {
    assertEquals(MenuLabelText.withoutTrailingButtonId("SimGoober CS$ (0x34E40B3D)"), "SimGoober CS$")
  }

  test("keeps ordinary parenthesized label text") {
    assertEquals(MenuLabelText.withoutTrailingButtonId("Parks (Seasonal)"), "Parks (Seasonal)")
  }
end MenuLabelTextSuite
