package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.model.{Hex, TopLevelMenuIds}
import ch.jevans.sc4menu.ui.EntryEditTargetRules

class EntryEditTargetRulesSuite extends munit.FunSuite:
  test("entry assignments can target built-in game menus directly") {
    assertEquals(EntryEditTargetRules.canAcceptEntries(Hex.u32(TopLevelMenuIds.Flora)), Right(()))
    assertEquals(EntryEditTargetRules.canAcceptEntries(Hex.u32(TopLevelMenuIds.Garbage)), Right(()))
    assertEquals(EntryEditTargetRules.canAcceptEntries(Hex.u32(TopLevelMenuIds.Police)), Right(()))
    assertEquals(EntryEditTargetRules.canAcceptEntries(Hex.u32(TopLevelMenuIds.Fire)), Right(()))
  }

  test("entry assignments can target submenu buttons below the core top level") {
    assertEquals(EntryEditTargetRules.canAcceptEntries("0xAE352D86"), Right(()))
  }

  test("tree paste action is hidden only for visual root rows without a parent id") {
    assert(!EntryEditTargetRules.shouldShowTreePasteAction(None))
    assert(EntryEditTargetRules.shouldShowTreePasteAction(Some(Hex.u32(TopLevelMenuIds.Garbage))))
    assert(EntryEditTargetRules.shouldShowTreePasteAction(Some(Hex.u32(TopLevelMenuIds.Police))))
    assert(EntryEditTargetRules.shouldShowTreePasteAction(Some("0xAE352D86")))
  }

  test("submenu button creation and moves can target built-in game menus") {
    assertEquals(EntryEditTargetRules.canAcceptMenuButtons(Hex.u32(TopLevelMenuIds.Flora)), Right(()))
    assertEquals(EntryEditTargetRules.canAcceptMenuButtons(Hex.u32(TopLevelMenuIds.Fire)), Right(()))
    assertEquals(EntryEditTargetRules.canAcceptMenuButtons("0xAE352D86"), Right(()))
  }
end EntryEditTargetRulesSuite
