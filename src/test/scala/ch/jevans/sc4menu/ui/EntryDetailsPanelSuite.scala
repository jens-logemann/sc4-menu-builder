package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.PatchedItemKind
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.{DetailTextGuidance, EntryDetailsPanel, EntryTableRow}

class EntryDetailsPanelSuite extends munit.FunSuite:
  test("empty entry details show guidance inside the rich details text") {
    val panel = EntryDetailsPanel()

    panel.showEmpty()

    val text = panel.detailsTextForTest
    assert(text.contains("No entry selected"))
    assert(text.contains("Select an entry to inspect its source"))
    assert(text.contains(s"- ${DetailTextGuidance.EditAndMoveHint}"))
    assert(text.contains("- Right-click selected entries"))
    assert(!text.contains("- - Right-click selected entries"))
  }

  test("selected editable entry details use shared edit and move guidance") {
    val panel = EntryDetailsPanel()

    panel.showEntry(
      editableRow,
      managedEdit = None,
      details = Vector("Shop", "", "Location and source", "Selected menu/button: CS$").mkString(System.lineSeparator())
    )

    val lines = panel.detailsTextForTest.split(System.lineSeparator()).toVector
    assertEquals(lines.take(3), Vector("Shop", DetailTextGuidance.EditAndMoveHint, ""))
  }

  test("multiple entry details keep batch guidance with the supplied summary") {
    val panel = EntryDetailsPanel()

    panel.showMultiple("3 entries selected\n\nSources:\n- submenu patch: 3")

    val text = panel.detailsTextForTest
    assert(text.startsWith("Multiple entries selected"))
    assert(text.contains("Use the context menu for batch operations"))
    assert(text.contains("Sources:"))
  }

  test("entry details panel stays shrinkable inside the entries split pane") {
    val panel = EntryDetailsPanel()

    assertEquals(panel.getMinimumSize.height, 0)
  }

  private def editableRow: EntryTableRow =
    EntryTableRow(
      entryLabel = "Shop",
      description = Some("A shop."),
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "CS$",
      parentId = "0x12345678",
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222),
      itemKind = PatchedItemKind.Building,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      overwritten = false,
      blocked = false,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = None,
      vanillaEntry = None
    )
end EntryDetailsPanelSuite
