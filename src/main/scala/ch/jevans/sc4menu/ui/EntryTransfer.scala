package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuEntryRef

import java.awt.datatransfer.{DataFlavor, Transferable, UnsupportedFlavorException}
import javax.swing.TransferHandler

enum EntryTransferMode:
  case Copy
  case Move

  def isMove: Boolean = this == EntryTransferMode.Move

object EntryTransferMode:
  def fromClipboardAction(action: Int): EntryTransferMode =
    if (action & TransferHandler.COPY) != 0 then EntryTransferMode.Copy
    else if (action & TransferHandler.MOVE) != 0 then EntryTransferMode.Move
    else EntryTransferMode.Copy

  def fromDropAction(action: Int): EntryTransferMode =
    if (action & TransferHandler.MOVE) != 0 then EntryTransferMode.Move
    else EntryTransferMode.Copy

final case class EntryTransferEntry(
    parentId: String,
    entry: MenuEntryRef,
    label: String,
    row: Option[EntryTableRow]
)

final case class EntryTransferPayload(
    entries: Vector[EntryTransferEntry],
    mode: EntryTransferMode
)

object EntryTransferPayload:
  val Flavor: DataFlavor =
    DataFlavor(
      s"${DataFlavor.javaJVMLocalObjectMimeType};class=${classOf[EntryTransferPayload].getName}",
      "SC4 Menu Entries"
    )

final class EntryTransferable(payload: EntryTransferPayload) extends Transferable:
  override def getTransferDataFlavors: Array[DataFlavor] =
    Array(EntryTransferPayload.Flavor)

  override def isDataFlavorSupported(flavor: DataFlavor): Boolean =
    flavor == EntryTransferPayload.Flavor

  override def getTransferData(flavor: DataFlavor): AnyRef =
    if isDataFlavorSupported(flavor) then payload
    else throw UnsupportedFlavorException(flavor)
