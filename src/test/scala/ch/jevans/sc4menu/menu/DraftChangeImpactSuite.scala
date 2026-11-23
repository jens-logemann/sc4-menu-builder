package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.menu.{
  DraftChangeImpact,
  MenuButtonRef,
  MenuEditOperation,
  MenuEntryRef,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.TgiKey

class DraftChangeImpactSuite extends munit.FunSuite:
  test("entry operations report affected parents and entries") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0xAAAA0001))
    val other = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x22222222, 0xBBBB0002))

    val impact = DraftChangeImpact.combine(
      Vector(
        MenuEditOperation.Add("0xAAAA0001", entry),
        MenuEditOperation.Move("0xAAAA0001", "0xBBBB0002", entry),
        MenuEditOperation.Reorder("0xBBBB0002", Vector(entry, other), Set(other), Vector(-1, 0)),
        MenuEditOperation.Remove("0xCCCC0003", other)
      )
    )

    assertEquals(impact.parentIds, Set("0xAAAA0001", "0xBBBB0002", "0xCCCC0003"))
    assertEquals(impact.entries, Set(entry, other))
    assertEquals(impact.buttons, Set.empty)
    assert(!impact.globalTargetAnalysisAffected)
  }

  test("button operations report affected parents and buttons") {
    val first = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x11111111, 0xAAAA0001))
    val second = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x11111111, 0xBBBB0002))

    val impact = DraftChangeImpact.combine(
      Vector(
        MenuEditOperation.MoveButton("0xAAAA0001", "0xBBBB0002", first),
        MenuEditOperation.ReorderButtons("0xBBBB0002", Vector(first, second), Set(second), Vector(10, 20))
      )
    )

    assertEquals(impact.parentIds, Set("0xAAAA0001", "0xBBBB0002"))
    assertEquals(impact.entries, Set.empty)
    assertEquals(impact.buttons, Set(first, second))
  }

  test("button reorder impact reports only changed buttons, not every ordered sibling") {
    val unchanged = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x11111111, 0xAAAA0001))
    val changed = MenuButtonRef(TgiKey(TgiKey.ExemplarType, 0x11111111, 0xBBBB0002))

    val impact =
      DraftChangeImpact(
        MenuEditOperation.ReorderButtons("0xBBBB0002", Vector(unchanged, changed), Set(changed), Vector(10, 20))
      )

    assertEquals(impact.parentIds, Set("0xBBBB0002"))
    assertEquals(impact.entries, Set.empty)
    assertEquals(impact.buttons, Set(changed))
  }
end DraftChangeImpactSuite
