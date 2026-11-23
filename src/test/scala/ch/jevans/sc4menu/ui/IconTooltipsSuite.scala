package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{EmptyIcon, HtmlTooltips, IconTooltips}

import javax.swing.JLabel

class IconTooltipsSuite extends munit.FunSuite:
  test("custom tooltip lays out optional icon next to HTML text") {
    val owner = JLabel()
    val html = HtmlTooltips.simple("SimFox Trees", "Click to open submenu.")

    IconTooltips.setIcon(owner, None)
    val textOnly = IconTooltips.create(owner)
    textOnly.setTipText(html)
    val textOnlySize = textOnly.getPreferredSize

    IconTooltips.setIcon(owner, Some(EmptyIcon(44, 44)))
    val withIcon = IconTooltips.create(owner)
    withIcon.setTipText(html)
    val withIconSize = withIcon.getPreferredSize

    assert(withIconSize.width >= textOnlySize.width + 44)
    assert(withIconSize.height >= 44)
  }
end IconTooltipsSuite
