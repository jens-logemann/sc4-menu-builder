package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuButtonRef}

import java.awt.datatransfer.{DataFlavor, Transferable, UnsupportedFlavorException}

final case class MenuButtonTransferPayload(
    button: LocatedSubmenuButton,
    ref: MenuButtonRef,
    label: String
)

enum MenuButtonDropPosition:
  case OntoParent
  case Before(button: MenuButtonRef)
  case EndOfParent

object MenuButtonTransferPayload:
  val Flavor: DataFlavor =
    DataFlavor(
      s"${DataFlavor.javaJVMLocalObjectMimeType};class=${classOf[MenuButtonTransferPayload].getName}",
      "SC4 Menu Button"
    )

final class MenuButtonTransferable(payload: MenuButtonTransferPayload) extends Transferable:
  override def getTransferDataFlavors: Array[DataFlavor] =
    Array(MenuButtonTransferPayload.Flavor)

  override def isDataFlavorSupported(flavor: DataFlavor): Boolean =
    flavor == MenuButtonTransferPayload.Flavor

  override def getTransferData(flavor: DataFlavor): AnyRef =
    if isDataFlavorSupported(flavor) then payload
    else throw UnsupportedFlavorException(flavor)
