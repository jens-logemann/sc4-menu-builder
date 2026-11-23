package ch.jevans.sc4menu.ui

import java.awt.Dimension

class UiDialogSupportSuite extends munit.FunSuite:
  test("bounded dialog size caps wide preferred content by owner and absolute maximum") {
    val size = UiDialogSupport.boundedDialogSize(
      preferred = Dimension(1800, 900),
      minimum = Dimension(560, 390),
      maximum = Dimension(820, 620),
      ownerSize = Some(Dimension(1000, 800)),
      ownerWidthFraction = 0.78,
      ownerHeightFraction = 0.84
    )

    assertEquals(size, Dimension(780, 620))
  }

  test("bounded dialog size keeps the configured minimum when owner is small") {
    val size = UiDialogSupport.boundedDialogSize(
      preferred = Dimension(1800, 900),
      minimum = Dimension(560, 390),
      maximum = Dimension(820, 620),
      ownerSize = Some(Dimension(500, 360)),
      ownerWidthFraction = 0.78,
      ownerHeightFraction = 0.84
    )

    assertEquals(size, Dimension(560, 390))
  }

  test("bounded dialog size keeps ordinary preferred sizes inside the cap") {
    val size = UiDialogSupport.boundedDialogSize(
      preferred = Dimension(680, 440),
      minimum = Dimension(560, 390),
      maximum = Dimension(820, 620),
      ownerSize = Some(Dimension(1400, 900)),
      ownerWidthFraction = 0.78,
      ownerHeightFraction = 0.84
    )

    assertEquals(size, Dimension(680, 440))
  }
end UiDialogSupportSuite
