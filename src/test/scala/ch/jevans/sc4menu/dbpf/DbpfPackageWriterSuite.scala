package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.testing.SyntheticPng

import ch.jevans.sc4menu.dbpf.{
  DbpfCohortPatch,
  DbpfIndexReader,
  DbpfLTextResource,
  DbpfPackageWriter,
  DbpfPngResource,
  DbpfPropertyValue,
  DbpfWritableEntry,
  DbpfWritableProperty
}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonReservations, GeneratedMenuButtonSpec}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}
import io.github.memo33.passera.unsigned.UInt
import io.github.memo33.scdbpf.{DbpfProperty, Exemplar, Tgi}

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.io.IOException
import java.nio.file.{Files, Path}
import javax.imageio.ImageIO

class DbpfPackageWriterSuite extends munit.FunSuite:
  test("rejects duplicate full TGIs without replacing existing output") {
    val output = tempFile("duplicate-tgis.dat")
    val original = "previous output".getBytes(java.nio.charset.StandardCharsets.UTF_8)
    Files.write(output, original)
    val sharedTgi = TgiKey(TgiKey.LTextType, 0x53434d42, 0x11111111)

    val result =
      DbpfPackageWriter.write(
        output,
        Vector(
          DbpfWritableEntry.LText(DbpfLTextResource(sharedTgi, "First")),
          DbpfWritableEntry.LText(DbpfLTextResource(sharedTgi, "Second"))
        )
      )

    assert(result.left.exists(_.contains(s"duplicate output TGI: ${sharedTgi.display}")))
    assertEquals(Files.readAllBytes(output).toVector, original.toVector)
  }

  test("injected encoder failure preserves previous output and removes the partial temporary file") {
    val root = Files.createTempDirectory("sc4-dbpf-package-writer")
    val output = root.resolve("atomic-failure.dat")
    val original = "previous output".getBytes(java.nio.charset.StandardCharsets.UTF_8)
    Files.write(output, original)

    val result =
      DbpfPackageWriter.writeAtomically(output, entryCount = 1) { temp =>
        Files.writeString(temp, "partial replacement")
        throw IOException("injected encoder failure")
      }

    assert(result.left.exists(_.contains("injected encoder failure")))
    assertEquals(Files.readAllBytes(output).toVector, original.toVector)
    val remaining =
      val stream = Files.list(root)
      try stream.toArray.map(_.asInstanceOf[Path].getFileName.toString).toVector.sorted
      finally stream.close()
    assertEquals(remaining, Vector(output.getFileName.toString))
  }

  test("writes cohort patches, LTEXT resources, and PNG resources into one package") {
    val output = tempFile("display-resources.dat")
    val ltextTgi = TgiKey(TgiKey.LTextType, 0x53434d42, 0x11111111)
    val pngTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x22222222)
    val patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 0x33333333)
    val pngBytes = onePixelPng()

    val result =
      DbpfPackageWriter
        .write(
          output,
          Vector(
            DbpfWritableEntry.LText(DbpfLTextResource(ltextTgi, "Generated Name")),
            DbpfWritableEntry.Png(DbpfPngResource(pngTgi, pngBytes)),
            DbpfWritableEntry.CohortPatch(
              DbpfCohortPatch(
                patchTgi,
                targetPairs = Vector(0x44444444 -> 0x55555555),
                properties = Vector(DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.UserVisibleNameKey, Vector(ltextTgi.tid, ltextTgi.gid, ltextTgi.iid)))
              )
            )
          )
        )
        .fold(fail(_), identity)

    assertEquals(result.entryCount, 3)
    val index = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(index.count(ResourceKind.LText), 1)
    assertEquals(index.count(ResourceKind.PngImage), 1)
    assertEquals(index.count(ResourceKind.Cohort), 1)

    val ltexts = DbpfIndexReader.readLTexts(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(ltexts.map(text => text.entryTgi -> text.text), Vector(ltextTgi -> "Generated Name"))

    val images = DbpfIndexReader.readImageResources(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(images.map(_.entryTgi), Vector(pngTgi))
    assertEquals(images.head.width, Some(1))
    assertEquals(images.head.height, Some(1))

    val targetedLTexts = DbpfIndexReader.readLTexts(output, Set(ltextTgi)).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(targetedLTexts.map(text => text.entryTgi -> text.text), Vector(ltextTgi -> "Generated Name"))

    val targetedImages = DbpfIndexReader.readImageResources(output, Set(pngTgi)).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(targetedImages.map(_.entryTgi), Vector(pngTgi))
    assertEquals(targetedImages.head.width, Some(1))
    assertEquals(targetedImages.head.height, Some(1))

    val targetedResources =
      DbpfIndexReader
        .readTextAndImageResources(output, Set(ltextTgi), Set(pngTgi))
        .fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(targetedResources.ltexts.map(text => text.entryTgi -> text.text), Vector(ltextTgi -> "Generated Name"))
    assertEquals(targetedResources.images.map(_.entryTgi), Vector(pngTgi))
    assertEquals(targetedResources.images.head.width, Some(1))
    assertEquals(targetedResources.images.head.height, Some(1))

    val snapshot =
      DbpfIndexReader
        .readExemplarSnapshots(output, Set(Sc4SubmenuProperties.ExemplarPatchTargets, Sc4SubmenuProperties.UserVisibleNameKey))
        .fold(diagnostic => fail(diagnostic.message), identity)
        .head
    assertEquals(
      snapshot.property(Sc4SubmenuProperties.UserVisibleNameKey),
      Some(DbpfPropertyValue.Multi(Vector(ltextTgi.typeHex, ltextTgi.groupHex, ltextTgi.instanceHex)))
    )
  }

  test("round-trips mixed generated output as one normalized semantic package") {
    val output = tempFile("mixed-generated-output.dat")
    val patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 0x01020304)
    val aliasTgi = TgiKey(TgiKey.ExemplarType, 0x6534284a, 0x11223344)
    val aliasParent = TgiKey(TgiKey.CohortType, 0x0986135e, 0x55667788)
    val ordinaryTextTgi = TgiKey(TgiKey.LTextType, 0x53434d42, 0x22334455)
    val ordinaryPngTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x33445566)
    val iconBytes = SyntheticPng.bytes(GeneratedMenuButton.IconStripWidth, GeneratedMenuButton.IconStripHeight)
    val button =
      GeneratedMenuButton.allocate(
        GeneratedMenuButtonSpec(
          name = "Synthetic Button",
          description = "Mixed DBPF round-trip",
          parentId = 0x00000003,
          itemOrder = -61184,
          iconPng = iconBytes.toVector,
          seed = Some("mixed-dbpf-round-trip")
        ),
        GeneratedMenuButtonReservations()
      )
    val alias =
      Exemplar(
        Tgi(aliasParent.tid, aliasParent.gid, aliasParent.iid),
        isCohort = false,
        props = Map(
          UInt(Sc4SubmenuProperties.ExemplarType) -> DbpfProperty(UInt(ExemplarTypes.Building))(using DbpfProperty.ValueType.Uint32),
          UInt(Sc4SubmenuProperties.ExemplarId) -> DbpfProperty(UInt(aliasTgi.iid))(using DbpfProperty.ValueType.Uint32),
          UInt(Sc4SubmenuProperties.ExemplarName) -> DbpfProperty("Synthetic Alias")(using DbpfProperty.ValueType.String),
          UInt(Sc4SubmenuProperties.ItemButtonClass) -> DbpfProperty(UInt(ItemButtonClass.BuildingUnhiddenInSubmenu.id))(using DbpfProperty.ValueType.Uint32),
          UInt(Sc4SubmenuProperties.ItemSubmenuParentId) -> DbpfProperty(UInt(0x00000003))(using DbpfProperty.ValueType.Uint32),
          UInt(Sc4SubmenuProperties.ItemOrder) -> DbpfProperty(UInt(-48))(using DbpfProperty.ValueType.Uint32)
        )
      )
    val entries =
      Vector(
        DbpfWritableEntry.CohortPatch(
          DbpfCohortPatch(
            patchTgi,
            targetPairs = Vector(0x11111111 -> 0x22222222, 0x33333333 -> 0x44444444),
            properties = Vector(
              DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.BuildingSubmenus, Vector(0x00000003, 0x00000004)),
              DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, -96)
            )
          )
        ),
        DbpfWritableEntry.NativeExemplar(aliasTgi, alias)
      ) ++ button.writableEntries ++ Vector(
        DbpfWritableEntry.LText(DbpfLTextResource(ordinaryTextTgi, "Ordinary managed text")),
        DbpfWritableEntry.Png(DbpfPngResource(ordinaryPngTgi, SyntheticPng.bytes(8, 8, 0xff7f3fbf)))
      )

    val result = DbpfPackageWriter.write(output, entries).fold(fail(_), identity)
    assertEquals(result.entryCount, entries.size)

    val index = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(index.entries.map(_.tgi), entries.map(entryTgi))

    val snapshots =
      DbpfIndexReader
        .readExemplarSnapshots(
          output,
          Set(
            Sc4SubmenuProperties.ExemplarPatchTargets,
            Sc4SubmenuProperties.BuildingSubmenus,
            Sc4SubmenuProperties.ExemplarType,
            Sc4SubmenuProperties.ExemplarId,
            Sc4SubmenuProperties.ExemplarName,
            Sc4SubmenuProperties.ItemButtonClass,
            Sc4SubmenuProperties.ItemSubmenuParentId,
            Sc4SubmenuProperties.ItemOrder,
            Sc4SubmenuProperties.UserVisibleNameKey,
            Sc4SubmenuProperties.ItemDescriptionKey
          )
        )
        .fold(diagnostic => fail(diagnostic.message), identity)
        .map(snapshot => snapshot.entryTgi -> snapshot)
        .toMap
    val patch = snapshots(patchTgi)
    assert(patch.isCohort)
    assertEquals(patch.parent, TgiKey(0, 0, 0))
    assertEquals(
      patch.property(Sc4SubmenuProperties.ExemplarPatchTargets),
      Some(DbpfPropertyValue.Multi(Vector("0x11111111", "0x22222222", "0x33333333", "0x44444444")))
    )
    assertEquals(
      patch.property(Sc4SubmenuProperties.BuildingSubmenus),
      Some(DbpfPropertyValue.Multi(Vector("0x00000003", "0x00000004")))
    )
    assertEquals(patch.property(Sc4SubmenuProperties.ItemOrder), Some(DbpfPropertyValue.Single(Hex.u32(-96))))

    val aliasSnapshot = snapshots(aliasTgi)
    assert(!aliasSnapshot.isCohort)
    assertEquals(aliasSnapshot.parent, aliasParent)
    assertEquals(aliasSnapshot.property(Sc4SubmenuProperties.ExemplarId), Some(DbpfPropertyValue.Single(aliasTgi.instanceHex)))
    assertEquals(aliasSnapshot.property(Sc4SubmenuProperties.ExemplarName), Some(DbpfPropertyValue.Single("Synthetic Alias")))
    assertEquals(aliasSnapshot.property(Sc4SubmenuProperties.ItemOrder), Some(DbpfPropertyValue.Single(Hex.u32(-48))))

    val buttonSnapshot = snapshots(button.entryTgi)
    assert(!buttonSnapshot.isCohort)
    assertEquals(buttonSnapshot.parent, TgiKey(0, 0, 0))
    assertEquals(buttonSnapshot.property(Sc4SubmenuProperties.ItemSubmenuParentId), Some(DbpfPropertyValue.Single("0x00000003")))
    assertEquals(
      buttonSnapshot.property(Sc4SubmenuProperties.UserVisibleNameKey),
      Some(DbpfPropertyValue.Multi(Vector(button.nameTgi.typeHex, button.nameTgi.groupHex, button.nameTgi.instanceHex)))
    )

    val texts = DbpfIndexReader.readLTexts(output).fold(diagnostic => fail(diagnostic.message), identity).map(value => value.entryTgi -> value.text).toMap
    assertEquals(texts, Map(button.nameTgi -> button.spec.name, button.descriptionTgi -> button.spec.description, ordinaryTextTgi -> "Ordinary managed text"))

    val images = DbpfIndexReader.readImageResources(output).fold(diagnostic => fail(diagnostic.message), identity).map(value => value.entryTgi -> (value.width -> value.height)).toMap
    assertEquals(images, Map(button.iconTgi -> (Some(176) -> Some(44)), ordinaryPngTgi -> (Some(8) -> Some(8))))
  }

  private def tempFile(name: String): Path =
    Files.createTempDirectory("sc4-dbpf-package-writer").resolve(name)

  private def entryTgi(entry: DbpfWritableEntry): TgiKey =
    entry match
      case DbpfWritableEntry.CohortPatch(patch)          => patch.entryTgi
      case DbpfWritableEntry.Exemplar(resource)          => resource.entryTgi
      case DbpfWritableEntry.NativeExemplar(entryTgi, _) => entryTgi
      case DbpfWritableEntry.LText(resource)             => resource.entryTgi
      case DbpfWritableEntry.Png(resource)               => resource.entryTgi

  private def onePixelPng(): Array[Byte] =
    val image = BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB)
    image.setRGB(0, 0, 0xff7f3fbf)
    val output = ByteArrayOutputStream()
    try
      ImageIO.write(image, "png", output)
      output.toByteArray
    finally output.close()
end DbpfPackageWriterSuite
