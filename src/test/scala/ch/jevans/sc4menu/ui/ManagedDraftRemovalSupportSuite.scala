package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedChangeKind, ManagedChangeScope}
import ch.jevans.sc4menu.menu.{DraftAssignmentState, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.ui.ManagedDraftRemovalSupport

class ManagedDraftRemovalSupportSuite extends munit.FunSuite:
  test("draft move rows request managed move removal") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xD3A3E650, 0xA66D2090), Some(8))

    val removal =
      ManagedDraftRemovalSupport.removalForDraftStates(Vector(entry -> DraftAssignmentState.Moved), expectedCount = 1)

    assertEquals(removal.map(_.kinds), Some(Set(ManagedChangeKind.Move)))
    assertEquals(removal.map(_.scope), Some(ManagedChangeScope.Entry(entry)))
  }

  test("draft table rows keep their selected parent menu scope") {
    val entry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xE83E0437, 0xAF438740), Some(4))

    val removal =
      ManagedDraftRemovalSupport.removalForParentDraftStates(
        Vector(("0xCA188B41", entry, DraftAssignmentState.CopiedTarget)),
        expectedCount = 1
      )

    assertEquals(removal.map(_.kinds), Some(Set(ManagedChangeKind.Copy)))
    assertEquals(removal.map(_.scope), Some(ManagedChangeScope.Menu("0xCA188B41", Set(entry))))
  }

  test("multi-row draft removal keeps a shared parent menu scope") {
    val first = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xE83E0437, 0xAF438740), Some(4))
    val second = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0xE83E0437, 0xAF448900), Some(4))

    val removal =
      ManagedDraftRemovalSupport.removalForParentDraftStates(
        Vector(
          ("0xCA188B41", first, DraftAssignmentState.CopiedTarget),
          ("0xCA188B41", second, DraftAssignmentState.CopiedTarget)
        ),
        expectedCount = 2
      )

    assertEquals(removal.map(_.kinds), Some(Set(ManagedChangeKind.Copy)))
    assertEquals(removal.map(_.scope), Some(ManagedChangeScope.Menu("0xCA188B41", Set(first, second))))
  }

  test("mixed draft placement rows request the matching managed change kinds") {
    val moved = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xD3A3E650, 0xA66D2090), Some(8))
    val copied = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xFB90FD6C, 0x1F561248), Some(8))

    val removal =
      ManagedDraftRemovalSupport.removalForDraftStates(
        Vector(
          moved -> DraftAssignmentState.Moved,
          copied -> DraftAssignmentState.CopiedTarget
        ),
        expectedCount = 2
      )

    assertEquals(removal.map(_.kinds), Some(Set(ManagedChangeKind.Move, ManagedChangeKind.Copy)))
    assertEquals(removal.map(_.scope), Some(ManagedChangeScope.Entries(Set(moved, copied))))
  }

  test("ordinary existing rows keep the normal explicit-assignment remove path") {
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0xD3A3E650, 0xA66D2090), Some(8))

    val removal =
      ManagedDraftRemovalSupport.removalForDraftStates(Vector(entry -> DraftAssignmentState.Existing), expectedCount = 1)

    assertEquals(removal, None)
  }
