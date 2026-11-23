package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.PatchedItemKind
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayTextField}
import ch.jevans.sc4menu.ui.{EntryResourceEditSupport, EntryTableRow}

class EntryResourceEditSupportSuite extends munit.FunSuite:
  test("builds display-resource request only for changed fields and keeps row binding") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val binding = DisplayResourceBinding(
      target,
      nameKey = Some(TgiKey(TgiKey.LTextType, 0x33333333, 0x44444444))
    )
    val row = entryRow(target, binding)

    val request = EntryResourceEditSupport
      .requestFor(row, "New Name", "Old Description", None)
      .getOrElse(fail("expected resource edit request"))

    assertEquals(request.target.targetTgi, target)
    assertEquals(request.binding, binding)
    assertEquals(request.edits, Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "New Name")))
  }

  test("does not create a display-resource request when values are unchanged") {
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val row = entryRow(target, DisplayResourceBinding(target))

    assertEquals(EntryResourceEditSupport.requestFor(row, "Old Name", "Old Description", None), None)
  }

  private def entryRow(target: TgiKey, binding: DisplayResourceBinding): EntryTableRow =
    EntryTableRow(
      entryLabel = "Old Name",
      description = Some("Old Description"),
      icon = None,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Menu",
      parentId = "0xAAAA0001",
      targetTgi = target,
      displayBinding = Some(binding),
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
