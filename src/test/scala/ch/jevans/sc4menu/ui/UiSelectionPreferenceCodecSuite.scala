package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.UiSelectionPreferences
import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchedItemKind, PatchTargetReference}
import ch.jevans.sc4menu.ui.UiSelectionPreferenceCodec

class UiSelectionPreferenceCodecSuite extends munit.FunSuite:
  test("round-trips entry selections with optional button class") {
    val entry = MenuEntryRef(
      PatchedItemKind.Flora,
      PatchTargetReference(0xe83e0437, 0x19620270),
      buttonClass = Some(1)
    )

    val remembered = UiSelectionPreferenceCodec.rememberEntry(UiSelectionPreferences(), "0x7D5438B3", entry)
    val rows = Vector(
      "other" -> entry,
      "0x7D5438B3" -> entry
    )

    val state = UiSelectionPreferenceCodec.selectedEntryState(remembered, rows)

    assertEquals(state.map(_.selectedKeys), Some(Set("0x7D5438B3" -> entry)))
    assertEquals(state.map(_.fallbackModelRow), Some(1))
  }

  test("ignores stale selected entries that are not visible") {
    val entry = MenuEntryRef(
      PatchedItemKind.Building,
      PatchTargetReference(0x07bddf1c, 0xeebdc0ae),
      buttonClass = None
    )
    val remembered = UiSelectionPreferenceCodec.rememberEntry(UiSelectionPreferences(), "0x12345678", entry)

    assertEquals(UiSelectionPreferenceCodec.selectedEntryState(remembered, Vector.empty), None)
    assertEquals(
      UiSelectionPreferenceCodec.selectedEntryState(remembered, Vector("0x99999999" -> entry)),
      None
    )
  }

  test("ignores unknown or malformed stored entry identities") {
    val malformed =
      UiSelectionPreferences(
        selectedEntryParentId = Some("0x12345678"),
        selectedEntryTarget = Some("FutureKind|0x00000001|0x00000002")
      )

    assertEquals(UiSelectionPreferenceCodec.selectedEntryState(malformed, Vector.empty), None)
  }
