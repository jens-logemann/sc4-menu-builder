package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.PatchedItemKind
import ch.jevans.sc4menu.model.TgiKey

class EntryTableModelSuite extends munit.FunSuite:
  test("stores entry rows directly and resolves visible columns lazily") {
    val model = EntryTableModel()
    val row = entryRow("Kwik E Mart", "submenu patch")

    model.setRows(Vector(row))

    assertEquals(model.getRowCount, 1)
    assert(model.getValueAt(0, 0).asInstanceOf[AnyRef] eq row)
    assertEquals(model.getValueAt(0, 1), "Building")
    assertEquals(model.getValueAt(0, 2), row.sourceLabelForDisplay)
  }

  test("clearRows removes all visible rows") {
    val model = EntryTableModel()
    model.setRows(Vector(entryRow("Kwik E Mart", "submenu patch")))

    model.clearRows()

    assertEquals(model.getRowCount, 0)
  }

  private def entryRow(label: String, sourceLabel: String): EntryTableRow =
    EntryTableRow(
      entryLabel = label,
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "CS$ Ploppables",
      parentId = "0x9DFA56BB",
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222),
      itemKind = PatchedItemKind.Building,
      kindLabel = "Building",
      sourceLabel = sourceLabel,
      overwritten = false,
      blocked = false,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = None,
      vanillaEntry = None,
      locationReviewState = EntryLocationReviewState.Reviewed
    )
end EntryTableModelSuite
