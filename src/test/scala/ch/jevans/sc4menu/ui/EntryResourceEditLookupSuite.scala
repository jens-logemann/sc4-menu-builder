package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.menu.{MenuEntryAssignment, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.{EntryResourceEditLookup, EntryTableRow}

import java.nio.file.Path

class EntryResourceEditLookupSuite extends munit.FunSuite:
  test("entry lookup ignores label hints and keeps the last edit for a target") {
    val tgi = TgiKey(0x6534284A, 0x11111111, 0x22222222)
    val first = edit("first", DisplayResourceTarget(DisplayResourceOwnerKind.Entry, tgi, Some("Old name")), "Old")
    val second = edit("second", DisplayResourceTarget(DisplayResourceOwnerKind.Entry, tgi, Some("New name")), "New")
    val row = rowFor(tgi, "Displayed name")

    val lookup = EntryResourceEditLookup.from(Vector(first, second))

    assertEquals(lookup.currentEditFor(row).map(_.changeId), Some("second"))
  }

  test("entry lookup does not match menu-button edits") {
    val tgi = TgiKey(0x6534284A, 0x11111111, 0x33333333)
    val buttonEdit = edit("button", DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, tgi, Some("Button")), "Button")
    val row = rowFor(tgi, "Entry")

    val lookup = EntryResourceEditLookup.from(Vector(buttonEdit))

    assertEquals(lookup.currentEditFor(row), None)
  }

  private def edit(changeId: String, target: DisplayResourceTarget, name: String): ManagedDisplayResourceEdit =
    ManagedDisplayResourceEdit(
      changeId = changeId,
      target = target,
      binding = DisplayResourceBinding(target.targetTgi),
      edits = Vector(DisplayResourceEdit.Text(DisplayTextField.Name, name))
    )

  private def rowFor(tgi: TgiKey, label: String): EntryTableRow =
    EntryTableRow.patch(
      entryLabel = label,
      description = None,
      icon = None,
      itemOrder = None,
      installed = Some(true),
      sourceLoadOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      menuLabel = "Menu",
      assignment = MenuEntryAssignment(
        parentId = "0xAAAA0001",
        itemKind = PatchedItemKind.Building,
        buttonClass = None,
        target = PatchTargetReference(tgi.gid, tgi.iid),
        patchTgi = TgiKey(0x6534284A, 0x22222222, 0x33333333),
        patchFile = Path.of("patch.dat"),
        sourcePropertyId = 0
      )
    )
end EntryResourceEditLookupSuite
