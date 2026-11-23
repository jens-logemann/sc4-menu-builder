package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{ClearableSearchField, HtmlTooltips, SearchFilterBar, UiShortcuts}

import java.awt.Insets
import java.awt.event.KeyEvent
import javax.swing.{JButton, JComponent, JPanel, KeyStroke}

class SearchFilterBarSuite extends munit.FunSuite:
  test("clearable search field can be embedded outside a search bar") {
    val input = ClearableSearchField(28)
    val baseRightMargin = input.field.getMargin.right

    input.field.setText("seasonal")
    input.setHoverForTest(inside = true)

    assert(input.clearButtonForTest.isVisible)
    assert(input.field.getMargin.right >= 28)

    input.clearButtonForTest.doClick()

    assertEquals(input.field.getText, "")
    assertEquals(input.clearButtonForTest.isVisible, false)
    assertEquals(input.field.getMargin.right, baseRightMargin)
  }

  test("sets accessible names and descriptions from configured labels") {
    val bar = SearchFilterBar(
      placeholder = "Search entries",
      initialStatus = "Entries ready",
      onSearchChanged = () => (),
      onFiltersRequested = _ => (),
      searchTooltip = Some(HtmlTooltips.simple("Search Entries", "Search names and sources.")),
      filterTooltip = Some(HtmlTooltips.simple("Entry Filters", "Choose visible entry states."))
    )

    assertEquals(bar.searchField.getAccessibleContext.getAccessibleName, "Search entries")
    assert(bar.searchField.getAccessibleContext.getAccessibleDescription.contains("Search names and sources."))
    assertEquals(bar.filterButton.getAccessibleContext.getAccessibleName, "Filters")
    assert(bar.filterButton.getAccessibleContext.getAccessibleDescription.contains("Choose visible entry states."))
    assertEquals(bar.statusLabel.getAccessibleContext.getAccessibleName, "Result status")
  }

  test("status updates the accessible description") {
    val bar = SearchFilterBar(
      placeholder = "Search",
      initialStatus = "Starting",
      onSearchChanged = () => (),
      onFiltersRequested = _ => ()
    )

    bar.setStatus("12 of 20 entries", busy = false)

    assertEquals(bar.statusLabel.getAccessibleContext.getAccessibleDescription, "12 of 20 entries")
  }

  test("active filter count remains reflected in button text") {
    val bar = SearchFilterBar(
      placeholder = "Search",
      initialStatus = "Ready",
      onSearchChanged = () => (),
      onFiltersRequested = _ => ()
    )

    bar.setActiveFilterCount(3)

    assertEquals(bar.filterButton.getText, "Filters (3)")
  }

  test("optional leading component is placed before search field") {
    val leading = JButton("Scope")
    val bar = SearchFilterBar(
      placeholder = "Search",
      initialStatus = "Ready",
      onSearchChanged = () => (),
      onFiltersRequested = _ => (),
      leadingComponent = Some(leading)
    )

    assertEquals(bar.getComponent(0), leading)
  }

  test("content insets are configurable for flush leading scope controls") {
    val leading = JButton("Scope")
    val bar = SearchFilterBar(
      placeholder = "Search",
      initialStatus = "Ready",
      onSearchChanged = () => (),
      onFiltersRequested = _ => (),
      leadingComponent = Some(leading),
      contentInsets = Insets(8, 0, 6, 8)
    )

    val insets = bar.getBorder.getBorderInsets(bar)

    assertEquals(insets.left, 0)
    assertEquals(insets.top, 8)
    assertEquals(bar.getComponent(0), leading)
  }

  test("clear search button appears only while hovered with text and clears the field") {
    var changed = 0
    val bar = SearchFilterBar(
      placeholder = "Search",
      initialStatus = "Ready",
      onSearchChanged = () => changed += 1,
      onFiltersRequested = _ => ()
    )

    assertEquals(bar.searchClearButtonForTest.isVisible, false)
    bar.searchField.setText("airport")
    assertEquals(bar.searchClearButtonForTest.isVisible, false)

    bar.setSearchHoverForTest(inside = true)
    assertEquals(bar.searchClearButtonForTest.isVisible, true)

    bar.searchClearButtonForTest.doClick()

    assertEquals(bar.searchField.getText, "")
    assertEquals(bar.searchClearButtonForTest.isVisible, false)
    assert(changed >= 2)
  }

  test("clear search button reserves text space only while visible") {
    val bar = SearchFilterBar(
      placeholder = "Search",
      initialStatus = "Ready",
      onSearchChanged = () => (),
      onFiltersRequested = _ => ()
    )
    val baseRightMargin = bar.searchField.getMargin.right

    bar.searchField.setText("airport")
    assertEquals(bar.searchField.getMargin.right, baseRightMargin)

    bar.setSearchHoverForTest(inside = true)
    assert(bar.searchField.getMargin.right >= 28)

    bar.setSearchHoverForTest(inside = false)
    assertEquals(bar.searchField.getMargin.right, baseRightMargin)
  }

  test("find shortcut can be installed on an owner component") {
    val owner = JPanel()
    val bar = SearchFilterBar(
      placeholder = "Search",
      initialStatus = "Ready",
      onSearchChanged = () => (),
      onFiltersRequested = _ => ()
    )

    bar.installFindShortcut(owner)

    assertEquals(
      owner.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).get(KeyStroke.getKeyStroke(KeyEvent.VK_F, UiShortcuts.menuShortcutMask)),
      "focus-search-filter-bar"
    )
    assert(owner.getActionMap.get("focus-search-filter-bar") != null)
  }
end SearchFilterBarSuite
