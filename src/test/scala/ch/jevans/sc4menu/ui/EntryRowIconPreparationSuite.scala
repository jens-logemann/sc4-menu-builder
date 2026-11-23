package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.PatchedItemKind
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import javax.imageio.ImageIO

class EntryRowIconPreparationSuite extends munit.FunSuite:
  test("prepares selected-menu row icons") {
    val row = entryRow(0x1001, Some(iconSnapshot(0x2001)))
    val result = resultFor(Vector(row), "Water")

    val prepared = EntryRowIconPreparation.prepareVisibleRows(result, Some("0xF3A6FAE0"))

    assertEquals(prepared, 1)
    assert(row.iconValue != null)
  }

  test("does not prepare broad All Entries rows") {
    val row = entryRow(0x1002, Some(iconSnapshot(0x2002)))
    val result = resultFor(Vector(row), "All Entries")

    assertEquals(EntryRowIconPreparation.prepareVisibleRows(result, None), 0)
  }

  test("bounds unusually large selected-menu scopes") {
    val rows =
      (1 to (EntryRowIconPreparation.MaxPreparedSelectedMenuRows + 1)).toVector.map { index =>
        entryRow(0x3000 + index, Some(iconSnapshot(0x4000 + index)))
      }
    val result = resultFor(rows, "Large Menu")

    assertEquals(
      EntryRowIconPreparation.prepareVisibleRows(result, Some("0x12345678")),
      EntryRowIconPreparation.MaxPreparedSelectedMenuRows
    )
  }

  test("honors cancellation during preparation") {
    val rows = Vector(entryRow(0x5001, Some(iconSnapshot(0x6001))))
    val result = resultFor(rows, "Water")

    assertEquals(EntryRowIconPreparation.prepareVisibleRows(result, Some("0xF3A6FAE0"), () => true), 0)
  }

  private def entryRow(instanceId: Int, icon: Option[ImageResourceSnapshot]): EntryTableRow =
    EntryTableRow(
      entryLabel = "Selected Entry",
      description = None,
      icon = icon,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Water",
      parentId = "0xF3A6FAE0",
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, instanceId),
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

  private def resultFor(rows: Vector[EntryTableRow], scopeLabel: String): EntryTableRowsBuilder.Result =
    val baseRows = EntryTableRowsBuilder.BaseRows(rows, relatedFloraHiddenRows = 0, scopeLabel = scopeLabel)
    EntryTableRowsBuilder.Result(
      menuScopeRows = rows,
      displayedRows = rows,
      filterCounts = EntryFilterCounts.Empty,
      activeFilterCount = 0,
      scopeLabel = scopeLabel,
      queryMatchedCount = rows.size,
      availableCount = rows.size,
      baseRows = baseRows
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
end EntryRowIconPreparationSuite
