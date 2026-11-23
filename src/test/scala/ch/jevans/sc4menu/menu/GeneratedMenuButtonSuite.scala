package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.testing.SyntheticPng

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageWriter, DbpfPropertyValue}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonReservations, GeneratedMenuButtonSpec, SubmenuDefinitions}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}

import java.nio.file.{Files, Path}

class GeneratedMenuButtonSuite extends munit.FunSuite:
  test("new submenu buttons use the configured default Item Order") {
    assertEquals(GeneratedMenuButton.DefaultItemOrder, -61184)
    assertEquals(buttonSpec().itemOrder, GeneratedMenuButton.DefaultItemOrder)
    assertEquals(GeneratedMenuButton.defaultItemOrderForManagedSiblings(Vector.empty), GeneratedMenuButton.DefaultItemOrder)
  }

  test("new submenu buttons append after managed generated siblings") {
    val siblings =
      Vector(
        GeneratedMenuButton(0x10000001, buttonSpec().copy(itemOrder = GeneratedMenuButton.DefaultItemOrder)),
        GeneratedMenuButton(0x10000002, buttonSpec().copy(itemOrder = GeneratedMenuButton.DefaultItemOrder + 7))
      )

    assertEquals(
      GeneratedMenuButton.defaultItemOrderForManagedSiblings(siblings),
      GeneratedMenuButton.DefaultItemOrder + 8
    )
  }

  test("allocates one collision-free ID for button exemplar, button ID, LTEXT keys, and icon") {
    val spec = buttonSpec(seed = Some("parks|custom"))
    val firstId = GeneratedMenuButton.allocate(spec, GeneratedMenuButtonReservations()).id
    val reservations =
      GeneratedMenuButtonReservations(
        buttonIds = Set(firstId),
        tgis = Set(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, firstId))
      )

    val button = GeneratedMenuButton.allocate(spec, reservations)

    assertNotEquals(button.id, 0)
    assertNotEquals(button.id, firstId)
    assertEquals(button.entryTgi, TgiKey(TgiKey.ExemplarType, GeneratedMenuButton.ExemplarGroupId, button.id))
    assertEquals(button.definition.buttonId, Some(Hex.u32(button.id)))
    assertEquals(button.definition.icon, Some(Hex.u32(button.id)))
    assertEquals(button.definition.nameKey, Some(TgiKey(TgiKey.LTextType, GeneratedMenuButton.NameLTextGroupId, button.id)))
    assertEquals(button.definition.descriptionKey, Some(TgiKey(TgiKey.LTextType, GeneratedMenuButton.DescriptionLTextGroupId, button.id)))
  }

  test("writes a discoverable Misc Catalog submenu button package") {
    val output = tempFile("generated-button.dat")
    val spec =
      buttonSpec(
        name = "Custom Parks",
        description = "Parks collected by SC4 Menu Builder",
        seed = Some("parks|custom")
      )
    val button = GeneratedMenuButton.allocate(spec, GeneratedMenuButtonReservations())

    val result =
      DbpfPackageWriter.write(output, button.writableEntries).fold(fail(_), identity)

    assertEquals(result.entryCount, 4)
    val index = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(index.count(ResourceKind.Exemplar), 1)
    assertEquals(index.count(ResourceKind.LText), 2)
    assertEquals(index.count(ResourceKind.PngImage), 1)

    val snapshots =
      DbpfIndexReader
        .readExemplarSnapshots(
          output,
          Set(
            Sc4SubmenuProperties.ExemplarType,
            Sc4SubmenuProperties.ExemplarName,
            Sc4SubmenuProperties.ItemButtonClass,
            Sc4SubmenuProperties.ItemButtonId,
            Sc4SubmenuProperties.ItemSubmenuParentId,
            Sc4SubmenuProperties.ItemOrder,
            Sc4SubmenuProperties.ItemIcon,
            Sc4SubmenuProperties.UserVisibleNameKey,
            Sc4SubmenuProperties.ItemDescriptionKey
          )
        )
        .fold(diagnostic => fail(diagnostic.message), identity)
    val snapshot = snapshots.headOption.getOrElse(fail("expected generated button exemplar"))
    val discovered = SubmenuDefinitions.button(snapshot).getOrElse(fail("expected submenu button discovery"))

    assert(!snapshot.isCohort)
    assertEquals(snapshot.parent, TgiKey(0, 0, 0))
    assertEquals(snapshot.property(Sc4SubmenuProperties.ExemplarType), Some(DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.MiscCatalog))))
    assertEquals(snapshot.property(Sc4SubmenuProperties.ExemplarName), Some(DbpfPropertyValue.Single("Custom Parks")))
    assertEquals(discovered.entryTgi, button.entryTgi)
    assertEquals(discovered.buttonId, Some(Hex.u32(button.id)))
    assertEquals(discovered.parentId, Some(Hex.u32(spec.parentId)))
    assertEquals(discovered.buttonClass, Some(Hex.u32(ItemButtonClass.SubmenuButton.id)))
    assertEquals(discovered.order, Some(Hex.u32(spec.itemOrder)))
    assertEquals(discovered.icon, Some(Hex.u32(button.id)))
    assertEquals(discovered.nameKey, Some(button.nameTgi))
    assertEquals(discovered.descriptionKey, Some(button.descriptionTgi))

    val ltexts = DbpfIndexReader.readLTexts(output).fold(diagnostic => fail(diagnostic.message), identity)
    val textsByTgi = ltexts.map(text => text.entryTgi -> text.text).toMap
    assertEquals(textsByTgi(button.nameTgi), "Custom Parks")
    assertEquals(textsByTgi(button.descriptionTgi), "Parks collected by SC4 Menu Builder")
    val images = DbpfIndexReader.readImageResources(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(images.map(_.entryTgi), Vector(button.iconTgi))
    assertEquals(images.head.width, Some(GeneratedMenuButton.IconStripWidth))
    assertEquals(images.head.height, Some(GeneratedMenuButton.IconStripHeight))
  }

  private def buttonSpec(
      name: String = "Generated Button",
      description: String = "Generated submenu button",
      seed: Option[String] = None
  ): GeneratedMenuButtonSpec =
    GeneratedMenuButtonSpec(
      name = name,
      description = description,
      parentId = 0x00000003,
      itemOrder = GeneratedMenuButton.DefaultItemOrder,
      iconPng = SyntheticPng.bytes(GeneratedMenuButton.IconStripWidth, GeneratedMenuButton.IconStripHeight).toVector,
      seed = seed
    )

  private def tempFile(name: String): Path =
    Files.createTempDirectory("sc4-generated-menu-button").resolve(name)

end GeneratedMenuButtonSuite
