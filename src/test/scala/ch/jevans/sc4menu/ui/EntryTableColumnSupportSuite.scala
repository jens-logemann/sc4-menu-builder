package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.PatchedItemKind
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import javax.imageio.ImageIO
import javax.swing.ImageIcon
import javax.swing.JLabel
import javax.swing.JTable
import javax.swing.SwingUtilities

class EntryTableColumnSupportSuite extends munit.FunSuite:
  test("reapplies entry renderer after localized column identifiers rebuild columns") {
    SwingUtilities.invokeAndWait { () =>
      val model =
        UiTableSupport.readOnlyTableModel(
          Array[AnyRef]("Entry", "Kind", "Source"),
          Array[Class[?]](classOf[Object], classOf[String], classOf[String])
        )
      val table = JTable(model)

      EntryTableColumnSupport.configure(table)
      assert(table.getColumnModel.getColumn(0).getCellRenderer eq EntryNameRenderer)

      model.setColumnIdentifiers(Array[AnyRef]("Eintrag", "Typ", "Quelle"))
      assert(!(table.getColumnModel.getColumn(0).getCellRenderer eq EntryNameRenderer))

      EntryTableColumnSupport.configure(table)
      assert(table.getColumnModel.getColumn(0).getCellRenderer eq EntryNameRenderer)
    }
  }

  test("selected-menu renderer does not decode unprepared icons on the EDT") {
    SwingUtilities.invokeAndWait { () =>
      val table = JTable()
      val entry = entryRow(Some(iconSnapshot(0x2001)))
      EntryNameRenderer.setDecodeIconsOnRender(table, enabled = false)

      val unprepared =
        EntryNameRenderer
          .getTableCellRendererComponent(table, entry, isSelected = false, hasFocus = false, row = 0, column = 0)
          .asInstanceOf[JLabel]

      assert(!entry.isDisplayIconPrepared)
      assert(!unprepared.getIcon.isInstanceOf[ImageIcon])

      assert(entry.prepareDisplayIcon())
      val prepared =
        EntryNameRenderer
          .getTableCellRendererComponent(table, entry, isSelected = false, hasFocus = false, row = 0, column = 0)
          .asInstanceOf[JLabel]

      assert(entry.isDisplayIconPrepared)
      assert(prepared.getIcon.isInstanceOf[ImageIcon])
    }
  }

  private def entryRow(icon: Option[ImageResourceSnapshot]): EntryTableRow =
    EntryTableRow(
      entryLabel = "Selected Entry",
      description = None,
      icon = icon,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Water",
      parentId = "0x0F960B1B",
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x1001),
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

  private def iconSnapshot(instanceId: Int): ImageResourceSnapshot =
    val image = BufferedImage(44, 44, BufferedImage.TYPE_INT_ARGB)
    val graphics = image.createGraphics()
    try
      graphics.setColor(Color.CYAN)
      graphics.fillRect(0, 0, image.getWidth, image.getHeight)
    finally graphics.dispose()
    val bytes = encodePng(image)
    ImageResourceSnapshot(
      entryTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, instanceId),
      kind = ResourceKind.PngImage,
      byteSize = bytes.length,
      width = Some(image.getWidth),
      height = Some(image.getHeight),
      bytes = bytes
    )

  private def encodePng(image: BufferedImage): Array[Byte] =
    val output = ByteArrayOutputStream()
    ImageIO.write(image, "png", output)
    output.toByteArray
end EntryTableColumnSupportSuite
