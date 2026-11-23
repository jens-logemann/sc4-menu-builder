package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{
  DbpfEntryRef,
  DbpfExemplarResource,
  DbpfIndexReader,
  DbpfLTextResource,
  DbpfPackageIndex,
  DbpfPackageWriter,
  DbpfPngResource,
  DbpfPropertyValue,
  DbpfWritableEntry,
  DbpfWritableProperty,
  ExemplarPropertySnapshot
}
import ch.jevans.sc4menu.menu.{
  ButtonDatComposition,
  ButtonIconResolver,
  ButtonResourcePayloadReader,
  ButtonResourceResolution,
  ButtonResourceResolver,
  LocatedSubmenuButton,
  ResolvedButtonDat,
  ResolvedButtonText,
  SubmenuButtonDefinition,
  SubmenuPackageDiscovery
}
import ch.jevans.sc4menu.model.{ExemplarTypes, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.file.Files
import java.nio.file.Path
import javax.imageio.ImageIO

class ButtonResourceResolverSuite extends munit.FunSuite:
  test("button package composition remains complete when carrying text and icon resources") {
    val button = SubmenuButtonDefinition(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      buttonId = Some("0x00000001"),
      parentId = Some("0x00000003"),
      buttonClass = Some("0x00000001"),
      order = None,
      icon = Some("0x00000001"),
      nameKey = Some(TgiKey(TgiKey.LTextType, 0x123007bb, 1)),
      descriptionKey = Some(TgiKey(TgiKey.LTextType, 0x123006aa, 1))
    )
    val composition = ButtonDatComposition(
      relativePath = Path.of("button.dat"),
      buttons = Vector(button),
      ltexts = Vector(DbpfEntryRef(TgiKey(TgiKey.LTextType, 0, 1), ResourceKind.LText, "name")),
      pngImages = Vector(DbpfEntryRef(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 1), ResourceKind.PngImage, "icon")),
      fshImages = Vector.empty,
      otherEntries = Vector.empty
    )

    assert(composition.isCompleteButtonPackage)
  }

  test("text lookup is scoped by relative path when button IDs repeat") {
    val first = duplicateButton(entryInstance = 1)
    val second = duplicateButton(entryInstance = 2)
    val firstPath = Path.of("first.dat")
    val secondPath = Path.of("second.dat")
    val resolution = ButtonResourceResolution(
      Vector(
        ResolvedButtonDat(
          duplicateComposition(firstPath, first),
          Map("0x0825D627" -> ResolvedButtonText(Some("First"), Some("First description")))
        ),
        ResolvedButtonDat(
          duplicateComposition(secondPath, second),
          Map("0x0825D627" -> ResolvedButtonText(Some("Second"), Some("Second description")))
        )
      ),
      Vector.empty
    )

    assertEquals(resolution.textFor(LocatedSubmenuButton(first, firstPath)).name, Some("First"))
    assertEquals(resolution.textFor(LocatedSubmenuButton(second, secondPath)).name, Some("Second"))
  }

  test("combined payload reader resolves button LTEXT and icons from one resource pass") {
    val root = Files.createTempDirectory("sc4-button-payload-reader")
    try
      val packagePath = root.resolve("submenu-button.dat")
      val buttonTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x0825d627)
      val nameTgi = TgiKey(TgiKey.LTextType, 0x12345678, 0x00000001)
      val descriptionTgi = TgiKey(TgiKey.LTextType, 0x12345678, 0x00000002)
      val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x0825d627)
      DbpfPackageWriter
        .write(
          packagePath,
          Vector(
            DbpfWritableEntry.Exemplar(
              DbpfExemplarResource(
                entryTgi = buttonTgi,
                parent = TgiKey(0, 0, 0),
                isCohort = false,
                properties = Vector(
                  DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarType, ExemplarTypes.MiscCatalog),
                  DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, 1),
                  DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonId, 0x0825d627),
                  DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemSubmenuParentId, 3),
                  DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, 0x0825d627),
                  DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.UserVisibleNameKey, Vector(nameTgi.tid, nameTgi.gid, nameTgi.iid)),
                  DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.ItemDescriptionKey, Vector(descriptionTgi.tid, descriptionTgi.gid, descriptionTgi.iid))
                )
              )
            ),
            DbpfWritableEntry.LText(DbpfLTextResource(nameTgi, "SimFox Trees")),
            DbpfWritableEntry.LText(DbpfLTextResource(descriptionTgi, "Click to open submenu.")),
            DbpfWritableEntry.Png(DbpfPngResource(iconTgi, onePixelPng()))
          )
        )
        .fold(fail(_), identity)
      val packageIndex =
        DbpfPackageIndex(
          file = PluginFile(packagePath, Path.of("submenu-button.dat"), PluginFileKind.Dat, PluginFileState.Enabled, Files.size(packagePath), Files.getLastModifiedTime(packagePath).toMillis),
          index = DbpfIndexReader.readIndex(packagePath).fold(diagnostic => fail(diagnostic.message), identity)
        )
      val snapshot =
        ExemplarPropertySnapshot(
          entryTgi = buttonTgi,
          isCohort = false,
          parent = TgiKey(0, 0, 0),
          properties = Map(
            Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(f"0x${ExemplarTypes.MiscCatalog}%08X"),
            Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000001"),
            Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single("0x0825D627"),
            Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single("0x00000003"),
            Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x0825D627"),
            Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(Vector(nameTgi.typeHex, nameTgi.groupHex, nameTgi.instanceHex)),
            Sc4SubmenuProperties.ItemDescriptionKey -> DbpfPropertyValue.Multi(Vector(descriptionTgi.typeHex, descriptionTgi.groupHex, descriptionTgi.instanceHex))
          )
        )
      val facts = Vector(SubmenuPackageDiscovery.fromSnapshots(packageIndex, Vector(snapshot)))

      val (textPayload, iconPayload) = ButtonResourcePayloadReader.readPayloads(facts, Vector(packageIndex))
      val texts = ButtonResourceResolver.resolveFromPayload(facts, textPayload)
      val icons = ButtonIconResolver.resolveFromPayload(facts, iconPayload)

      assertEquals(textPayload.textsByTgi, Map(nameTgi -> "SimFox Trees", descriptionTgi -> "Click to open submenu."))
      assertEquals(texts.nameCount, 1)
      assertEquals(texts.descriptionCount, 1)
      assertEquals(iconPayload.images.map(_.entryTgi), Vector(iconTgi))
      assertEquals(icons.resolvedIconCount, 1)
    finally
      deleteTree(root)
  }

  private def onePixelPng(): Array[Byte] =
    val image = BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB)
    image.setRGB(0, 0, 0xff44aa77)
    val output = ByteArrayOutputStream()
    try
      ImageIO.write(image, "png", output)
      output.toByteArray
    finally output.close()

  private def deleteTree(root: Path): Unit =
    if root != null && Files.exists(root) then
      val paths = Files.walk(root)
      try
        paths
          .sorted(java.util.Comparator.reverseOrder())
          .forEach(path => Files.deleteIfExists(path))
      finally paths.close()

  private def duplicateButton(entryInstance: Int): SubmenuButtonDefinition =
    SubmenuButtonDefinition(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, entryInstance),
      buttonId = Some("0x0825D627"),
      parentId = Some("0x00000003"),
      buttonClass = Some("0x00000001"),
      order = None,
      icon = None,
      nameKey = None,
      descriptionKey = None
    )

  private def duplicateComposition(relativePath: Path, button: SubmenuButtonDefinition): ButtonDatComposition =
    ButtonDatComposition(
      relativePath = relativePath,
      buttons = Vector(button),
      ltexts = Vector.empty,
      pngImages = Vector.empty,
      fshImages = Vector.empty,
      otherEntries = Vector.empty
    )
