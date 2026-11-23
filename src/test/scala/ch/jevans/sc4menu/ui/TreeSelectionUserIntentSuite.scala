package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.TreeSelectionUserIntent

import javax.swing.tree.TreePath

class TreeSelectionUserIntentSuite extends munit.FunSuite:
  private val firstPath = TreePath(Array[AnyRef]("root", "first"))
  private val secondPath = TreePath(Array[AnyRef]("root", "second"))

  test("selection event consumes a pending mouse click") {
    val intent = TreeSelectionUserIntent()

    intent.markMousePress(Some(firstPath))

    assert(intent.consumeSelectionEvent())
    assert(intent.consumeUnchangedMouseSelection(Some(firstPath), Some(firstPath)).isEmpty)
  }

  test("unchanged selected row click can be replayed when no selection event fires") {
    val intent = TreeSelectionUserIntent()

    intent.markMousePress(Some(firstPath))

    assertEquals(intent.consumeUnchangedMouseSelection(Some(firstPath), Some(firstPath)), Some(firstPath))
    assert(intent.consumeSelectionEvent())
    assert(!intent.consumeSelectionEvent())
  }

  test("unchanged selected row click preserves user intent after an early selection event missed the marker") {
    val intent = TreeSelectionUserIntent()

    assert(!intent.consumeSelectionEvent())
    intent.markMousePress(Some(firstPath))

    assertEquals(intent.consumeUnchangedMouseSelection(Some(firstPath), Some(firstPath)), Some(firstPath))
    assert(intent.consumeSelectionEvent())
  }

  test("unchanged click fallback is ignored when release or selection differs") {
    val intent = TreeSelectionUserIntent()

    intent.markMousePress(Some(firstPath))

    assert(intent.consumeUnchangedMouseSelection(Some(secondPath), Some(firstPath)).isEmpty)
    assert(!intent.consumeSelectionEvent())
  }

  test("keyboard navigation is consumed by the selection event only") {
    val intent = TreeSelectionUserIntent()

    intent.markKeyboardNavigation()

    assert(intent.consumeSelectionEvent())
    assert(intent.consumeUnchangedMouseSelection(Some(firstPath), Some(firstPath)).isEmpty)
  }
end TreeSelectionUserIntentSuite
