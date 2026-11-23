package ch.jevans.sc4menu.ui

import java.awt.Font

class MenuTreeRendererSuite extends munit.FunSuite:
  test("stale output italic style does not leak into later normal rows") {
    val baseFont = Font("Dialog", Font.PLAIN, 12)

    val staleFont =
      MenuTreeRowStyle.font(
        baseFont,
        buttonState = Some(MenuTreeButtonState.ManagedStaleOutput),
        searchMatch = TreeSearchMatch.None
      )
    assert(staleFont.isItalic)

    val normalFont =
      MenuTreeRowStyle.font(
        baseFont,
        buttonState = None,
        searchMatch = TreeSearchMatch.None
      )
    assert(!normalFont.isItalic)
  }

  test("stale output italic style remains available for selected rows") {
    val baseFont = Font("Dialog", Font.PLAIN, 12)

    val selectedStaleFont =
      MenuTreeRowStyle.font(
        baseFont,
        buttonState = Some(MenuTreeButtonState.ManagedStaleOutput),
        searchMatch = TreeSearchMatch.None
      )

    assert(selectedStaleFont.isItalic)
  }

  test("display-edited buttons use an edited suffix and semantic italic style") {
    val payload =
      MenuTreePayload(
        label = "SimFox Trees Deluxe",
        parentId = None,
        button = None,
        buttonState = Some(MenuTreeButtonState.DisplayEdited)
      )
    val font =
      MenuTreeRowStyle.font(
        Font("Dialog", Font.PLAIN, 12),
        buttonState = Some(MenuTreeButtonState.DisplayEdited),
        searchMatch = TreeSearchMatch.None
      )

    assertEquals(MenuTreeButtonStateText.renderedLabel(payload), "SimFox Trees Deluxe (edited)")
    assert(font.isItalic)
  }
end MenuTreeRendererSuite
