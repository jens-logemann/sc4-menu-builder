package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.PatchedItemKind
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.{EntryAlphabeticalSort, EntryTableRow}

import java.util.Locale

class EntryAlphabeticalSortSuite extends munit.FunSuite:
  test("sorts rows by display name using a stable case-insensitive order") {
    val firstAlpha = row("alpha", 0x00000001)
    val secondAlpha = row("Alpha", 0x00000002)
    val beta = row("Beta", 0x00000003)
    val zebra = row("zebra", 0x00000004)

    val sorted = EntryAlphabeticalSort.sortedRows(Vector(zebra, firstAlpha, beta, secondAlpha), Locale.ENGLISH)

    assertEquals(sorted.map(_.targetTgi.iid), Vector(0x00000001, 0x00000002, 0x00000003, 0x00000004))
  }

  private def row(label: String, instanceId: Int): EntryTableRow =
    EntryTableRow(
      entryLabel = label,
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Test Menu",
      parentId = "0xAAAA0001",
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, instanceId),
      itemKind = PatchedItemKind.Building,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      sourcePath = None,
      exemplarSourcePath = None,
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
end EntryAlphabeticalSortSuite
