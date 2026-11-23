package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, ImageResourceSnapshot}
import ch.jevans.sc4menu.menu.{
  ButtonDatComposition,
  ButtonIconResolution,
  ButtonIconResolver,
  LocatedSubmenuButton,
  ResolvedButtonIcon,
  ResolvedButtonIconDat,
  SubmenuButtonDefinition
}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}

import java.nio.file.Path

class ButtonIconResolverSuite extends munit.FunSuite:
  test("resolves submenu button icons as PNG resources by lot-icon TGI") {
    val button = SubmenuButtonDefinition(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 0x0825d627),
      buttonId = Some("0x0825D627"),
      parentId = Some("0x00000003"),
      buttonClass = Some("0x00000001"),
      order = None,
      icon = Some("0x0825D627"),
      nameKey = None,
      descriptionKey = None
    )
    val pngTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x0825d627)
    val composition = ButtonDatComposition(
      relativePath = Path.of("button.dat"),
      buttons = Vector(button),
      ltexts = Vector.empty,
      pngImages = Vector(DbpfEntryRef(pngTgi, ResourceKind.PngImage, "icon")),
      fshImages = Vector.empty,
      otherEntries = Vector.empty
    )
    val icon = ImageResourceSnapshot(pngTgi, ResourceKind.PngImage, 1024, Some(44), Some(44))

    val resolved = ButtonIconResolver.resolveComposition(composition, Vector(icon))

    assertEquals(resolved.iconFor(button).resource.map(_.entryTgi), Some(pngTgi))
    assertEquals(resolved.iconFor(button).resource.flatMap(_.width), Some(44))
  }

  test("exact lot-icon PNG wins over same-instance fallback images") {
    val button = sampleButton(iconInstance = 0x00000042)
    val composition = sampleComposition(Path.of("button.dat"), button)
    val fallbackTgi = TgiKey(TgiKey.FshType, 0xaaaaaaaa, 0x00000042)
    val pngTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x00000042)
    val fallback = ImageResourceSnapshot(fallbackTgi, ResourceKind.FshImage, 128, Some(44), Some(44))
    val exactPng = ImageResourceSnapshot(pngTgi, ResourceKind.PngImage, 256, Some(176), Some(44))

    val resolved = ButtonIconResolver.resolveComposition(composition, Vector(fallback, exactPng))

    assertEquals(resolved.iconFor(button).resource.map(_.entryTgi), Some(pngTgi))
  }

  test("same-instance fallback image is used when the exact PNG is absent") {
    val button = sampleButton(iconInstance = 0x00000043)
    val composition = sampleComposition(Path.of("button.dat"), button)
    val fallbackTgi = TgiKey(TgiKey.FshType, 0xbbbbbbbb, 0x00000043)
    val fallback = ImageResourceSnapshot(fallbackTgi, ResourceKind.FshImage, 128, Some(44), Some(44))

    val resolved = ButtonIconResolver.resolveComposition(composition, Vector(fallback))

    assertEquals(resolved.iconFor(button).resource.map(_.entryTgi), Some(fallbackTgi))
    assertEquals(resolved.iconFor(button).kind, Some(ResourceKind.FshImage))
  }

  test("unresolved submenu icon still keeps the parsed icon instance") {
    val button = sampleButton(iconInstance = 0x00000044)
    val composition = sampleComposition(Path.of("button.dat"), button)

    val resolved = ButtonIconResolver.resolveComposition(composition, Vector.empty)

    assertEquals(resolved.iconFor(button).iconInstanceId, Some(0x00000044))
    assertEquals(resolved.iconFor(button).resource, None)
  }

  test("icon lookup is scoped by relative path when button IDs repeat") {
    val first = sampleButton(entryInstance = 1, iconInstance = 0x00000051)
    val second = sampleButton(entryInstance = 2, iconInstance = 0x00000052)
    val firstPath = Path.of("first.dat")
    val secondPath = Path.of("second.dat")
    val firstIcon = ImageResourceSnapshot(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x00000051), ResourceKind.PngImage, 1, None, None, Array.emptyByteArray)
    val secondIcon = ImageResourceSnapshot(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x00000052), ResourceKind.PngImage, 1, None, None, Array.emptyByteArray)
    val resolution = ButtonIconResolution(
      Vector(
        ResolvedButtonIconDat(sampleComposition(firstPath, first), Map("0x0825D627" -> ResolvedButtonIcon(Some(0x00000051), Some(firstIcon)))),
        ResolvedButtonIconDat(sampleComposition(secondPath, second), Map("0x0825D627" -> ResolvedButtonIcon(Some(0x00000052), Some(secondIcon))))
      ),
      Vector.empty
    )

    assertEquals(resolution.iconFor(LocatedSubmenuButton(first, firstPath)).resource.map(_.entryTgi), Some(firstIcon.entryTgi))
    assertEquals(resolution.iconFor(LocatedSubmenuButton(second, secondPath)).resource.map(_.entryTgi), Some(secondIcon.entryTgi))
  }

  private def sampleButton(entryInstance: Int = 0x0825d627, iconInstance: Int): SubmenuButtonDefinition =
    SubmenuButtonDefinition(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, entryInstance),
      buttonId = Some("0x0825D627"),
      parentId = Some("0x00000003"),
      buttonClass = Some("0x00000001"),
      order = None,
      icon = Some(f"0x$iconInstance%08X"),
      nameKey = None,
      descriptionKey = None
    )

  private def sampleComposition(relativePath: Path, button: SubmenuButtonDefinition): ButtonDatComposition =
    ButtonDatComposition(
      relativePath = relativePath,
      buttons = Vector(button),
      ltexts = Vector.empty,
      pngImages = Vector.empty,
      fshImages = Vector.empty,
      otherEntries = Vector.empty
    )
end ButtonIconResolverSuite
