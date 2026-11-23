package ch.jevans.sc4menu.ui

class RefreshRequiredBannerSuite extends munit.FunSuite:
  test("banner is hidden until a warning is shown") {
    val banner = RefreshRequiredBanner(() => ())

    assert(!banner.isVisible)

    banner.showWarning("Refresh Required", "Plugins folder changed.")

    assert(banner.isVisible)
    assert(banner.displayedTextForTest.contains("Refresh Required"))
    assert(banner.displayedTextForTest.contains("Plugins folder changed."))
    assertEquals(banner.refreshButtonTextForTest, "Refresh")
  }

  test("banner refresh button delegates to the supplied action") {
    var clicks = 0
    val banner = RefreshRequiredBanner(() => clicks += 1)

    banner.showWarning("Refresh Required", "Plugins folder changed.")
    banner.clickRefreshForTest()

    assertEquals(clicks, 1)
  }

  test("banner can be hidden after refresh starts") {
    val banner = RefreshRequiredBanner(() => ())
    banner.showWarning("Refresh Required", "Plugins folder changed.")

    banner.hideBanner()

    assert(!banner.isVisible)
  }
end RefreshRequiredBannerSuite
