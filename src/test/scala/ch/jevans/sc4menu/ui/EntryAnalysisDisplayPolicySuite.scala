package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.{EntryAnalysisDisplayPolicy, TargetAnalysisDisplayMode}

class EntryAnalysisDisplayPolicySuite extends munit.FunSuite:
  test("all-entry blank browsing uses names-only display") {
    assertEquals(
      EntryAnalysisDisplayPolicy.modeForEntryRows(None, ""),
      TargetAnalysisDisplayMode.NamesOnly
    )
    assertEquals(
      EntryAnalysisDisplayPolicy.optionsFor(TargetAnalysisDisplayMode.NamesOnly).includeDescriptions,
      false
    )
  }

  test("all-entry search stays names-only to avoid broad description hydration") {
    assertEquals(
      EntryAnalysisDisplayPolicy.modeForEntryRows(None, "station"),
      TargetAnalysisDisplayMode.NamesOnly
    )
    assert(!EntryAnalysisDisplayPolicy.requiresAllEntryDescriptions(None, "station"))
  }

  test("selected-menu browsing keeps full icon analysis") {
    assertEquals(
      EntryAnalysisDisplayPolicy.modeForEntryRows(Some("0x12345678"), ""),
      TargetAnalysisDisplayMode.WithIcons
    )
    assert(!EntryAnalysisDisplayPolicy.requiresAllEntryDescriptions(Some("0x12345678"), "station"))
  }
