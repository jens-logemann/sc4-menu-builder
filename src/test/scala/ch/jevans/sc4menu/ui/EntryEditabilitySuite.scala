package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.EntryEditability

class EntryEditabilitySuite extends munit.FunSuite:
  test("effective representative rows remain editable") {
    val editability = EntryEditability.forDisplayedEntry(
      overwritten = false,
      blocked = false,
      expandedRelatedFloraMember = false
    )

    assert(editability.editable)
    assertEquals(editability.reason, None)
  }

  test("diagnostic-only rows are read-only edit operands") {
    assert(!EntryEditability.forDisplayedEntry(overwritten = true, blocked = false, expandedRelatedFloraMember = false).editable)
    assert(!EntryEditability.forDisplayedEntry(overwritten = false, blocked = true, expandedRelatedFloraMember = false).editable)
    assert(!EntryEditability.forDisplayedEntry(overwritten = false, blocked = false, expandedRelatedFloraMember = true).editable)
    assert(!EntryEditability.draftSourcePlaceholder.editable)
  }
end EntryEditabilitySuite
