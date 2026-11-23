package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.menu.{
  MenuAssignmentIndex,
  MenuButtonRef,
  MenuEditDraft,
  MenuEditOperation,
  MenuEntryRef,
  MenuExportDraftScope,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.TgiKey

class MenuExportDraftScopeSuite extends munit.FunSuite:
  test("entry export scope ignores button-only operations") {
    val entry = menuEntry(0x10000001)
    val button = menuButton(0x20000001)
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .move("0xAAAA0001", "0xBBBB0002", entry)
        .moveButton("0xBBBB0002", "0xCCCC0003", button)
        .reorderButtons("0xCCCC0003", Vector(button), Set(button), Vector(7))

    assertEquals(
      MenuExportDraftScope.entryOperations(draft),
      Vector(MenuEditOperation.Move("0xAAAA0001", "0xBBBB0002", entry))
    )
  }

  test("button export scope ignores entry-only operations") {
    val entry = menuEntry(0x10000001)
    val button = menuButton(0x20000001)
    val draft =
      MenuEditDraft(MenuAssignmentIndex.Empty)
        .copyPreservingSource("0xAAAA0001", "0xBBBB0002", entry)
        .reorder("0xBBBB0002", Vector(entry), Set(entry), Vector(12))
        .moveButton("0xBBBB0002", "0xCCCC0003", button)

    assertEquals(
      MenuExportDraftScope.buttonOperations(draft),
      Vector(MenuEditOperation.MoveButton("0xBBBB0002", "0xCCCC0003", button))
    )
  }

  private def menuEntry(instance: Int): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, instance), Some(8))

  private def menuButton(instance: Int): MenuButtonRef =
    MenuButtonRef(TgiKey(0x6534284A, 0xE83E0437, instance))
end MenuExportDraftScopeSuite
