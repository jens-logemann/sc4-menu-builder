package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.*

class EntryDraftStateSuite extends munit.FunSuite:
  private val initial = MenuEditDraft(MenuAssignmentIndex.Empty)
  private val first = initial.add("0xAAAA0001", MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2)))
  private val second = first.add("0xAAAA0002", MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(3, 4)))

  test("successful edits publish one epoch and undo redo restore exact drafts") {
    val state = EntryDraftState()
    state.draft = Some(initial)
    val revision = state.revision
    assert(state.applyChange(initial, first))
    assertEquals(state.revision, revision + 1)
    assert(state.replacesSession)
    assert(state.canUndo && !state.canRedo)
    assert(state.applyChange(first, second))
    val editedRevision = state.revision
    assertEquals(state.undo(), Some(first))
    assertEquals(state.revision, editedRevision + 2)
    assertEquals(state.undo(), Some(initial))
    assert(!state.canUndo && state.canRedo)
    assertEquals(state.redo(), Some(first))
    assertEquals(state.redo(), Some(second))
    assertEquals(state.draft, Some(second))
    assert(state.canUndo && !state.canRedo)
  }

  test("equal edit preserves revision draft replacement mode and both histories") {
    val state = EntryDraftState()
    state.draft = Some(initial)
    state.applyChange(initial, first)
    state.applyChange(first, second)
    state.undo()
    state.replacesSession = false
    val revision = state.revision
    assert(!state.applyChange(first, first))
    assertEquals(state.revision, revision)
    assertEquals(state.draft, Some(first))
    assert(!state.replacesSession)
    assert(state.canUndo && state.canRedo)
    assertEquals(state.redo(), Some(second))
  }

  test("new edit after undo discards redo while retaining prior undo") {
    val state = EntryDraftState()
    state.applyChange(initial, first)
    state.applyChange(first, second)
    state.undo()
    state.applyChange(first, initial)
    assert(!state.canRedo)
    assertEquals(state.undo(), Some(first))
    assertEquals(state.undo(), Some(initial))
  }

  test("reset clears only history and empty navigation cannot publish") {
    val state = EntryDraftState()
    state.applyChange(initial, first)
    state.undo()
    val revision = state.revision
    state.clearHistory()
    assert(!state.canUndo && !state.canRedo)
    assertEquals(state.draft, Some(initial))
    assert(state.replacesSession)
    assertEquals(state.undo(), None)
    assertEquals(state.redo(), None)
    assertEquals(state.revision, revision)
  }

  test("undo with absent current draft does not invent a redo snapshot") {
    val state = EntryDraftState()
    state.applyChange(initial, first)
    state.draft = None
    assertEquals(state.undo(), Some(initial))
    assert(!state.canRedo)
  }

  test("redo with absent current draft does not invent an undo snapshot") {
    val state = EntryDraftState()
    state.applyChange(initial, first)
    state.undo()
    state.draft = None
    assertEquals(state.redo(), Some(first))
    assert(!state.canUndo)
  }
