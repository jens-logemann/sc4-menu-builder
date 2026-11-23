package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{FilterOptionTooltips, HtmlTooltips}

import javax.swing.JCheckBox

class FilterOptionTooltipsSuite extends munit.FunSuite:
  test("enabled filter tooltip omits disabled reason") {
    val checkbox = JCheckBox("Enabled")

    FilterOptionTooltips.configure(
      checkbox,
      title = "Enabled Filter",
      description = "This filter can be toggled.",
      enabled = true,
      disabledReason = Some("This reason should not be shown.")
    )

    assert(checkbox.isEnabled)
    val text = HtmlTooltips.plainText(checkbox.getToolTipText)
    assert(text.contains("This filter can be toggled."))
    assert(!text.contains("Currently unavailable"))
  }

  test("disabled filter tooltip explains why it cannot be used") {
    val checkbox = JCheckBox("Disabled")

    FilterOptionTooltips.configure(
      checkbox,
      title = "Disabled Filter",
      description = "This filter is normally useful.",
      enabled = false,
      disabledReason = Some("Enable the parent filter first.")
    )

    assert(!checkbox.isEnabled)
    val text = HtmlTooltips.plainText(checkbox.getToolTipText)
    assert(text.contains("This filter is normally useful."))
    assert(text.contains("Currently unavailable: Enable the parent filter first."))
  }
end FilterOptionTooltipsSuite
