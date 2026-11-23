package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuButtonRef, SubmenuButtonDefinition}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.{EntryTransferMode, EntryTransferPayload, EntryTransferable, MenuButtonTransferPayload, MenuButtonTransferable}

import java.nio.file.Path
import javax.swing.TransferHandler

class EntryTransferSuite extends munit.FunSuite:
  test("clipboard transfer action prefers copy when Swing reports copy-or-move") {
    assertEquals(EntryTransferMode.fromClipboardAction(TransferHandler.COPY), EntryTransferMode.Copy)
    assertEquals(EntryTransferMode.fromClipboardAction(TransferHandler.MOVE), EntryTransferMode.Move)
    assertEquals(EntryTransferMode.fromClipboardAction(TransferHandler.COPY_OR_MOVE), EntryTransferMode.Copy)
  }

  test("drop transfer action keeps drag and drop moves as moves") {
    assertEquals(EntryTransferMode.fromDropAction(TransferHandler.COPY), EntryTransferMode.Copy)
    assertEquals(EntryTransferMode.fromDropAction(TransferHandler.MOVE), EntryTransferMode.Move)
    assertEquals(EntryTransferMode.fromDropAction(TransferHandler.COPY_OR_MOVE), EntryTransferMode.Move)
  }

  test("entry transferable preserves copy payloads without converting them to moves") {
    val payload = EntryTransferPayload(Vector.empty, EntryTransferMode.Copy)
    val transferable = EntryTransferable(payload)

    assert(transferable.isDataFlavorSupported(EntryTransferPayload.Flavor))
    assertEquals(transferable.getTransferData(EntryTransferPayload.Flavor), payload)
  }

  test("menu button transferable preserves button payloads") {
    val button = LocatedSubmenuButton(
      SubmenuButtonDefinition(
        entryTgi = TgiKey(TgiKey.ExemplarType, 0x2a3858e4, 0x10000001),
        buttonId = Some("0x10000001"),
        parentId = Some("0x20000001"),
        buttonClass = None,
        order = None,
        icon = None,
        nameKey = None,
        descriptionKey = None
      ),
      Path.of("button.dat")
    )
    val payload = MenuButtonTransferPayload(button, MenuButtonRef.from(button), "Test Button")
    val transferable = MenuButtonTransferable(payload)

    assert(transferable.isDataFlavorSupported(MenuButtonTransferPayload.Flavor))
    assertEquals(transferable.getTransferData(MenuButtonTransferPayload.Flavor), payload)
  }
end EntryTransferSuite
