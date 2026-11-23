package ch.jevans.sc4menu.resource

import ch.jevans.sc4menu.resource.{Sc4IconStrip, ButtonOverlayAssetCatalog, ButtonOverlayAssetKind}

import java.awt.Color
import java.awt.image.BufferedImage
import java.nio.file.{Files, Path}

class ButtonOverlayAssetCatalogSuite extends munit.FunSuite:
  test("scans Scotty full icons and masks from collection root") {
    val root = Files.createTempDirectory("sc4-scotty-icons")
    val icons = Files.createDirectories(root.resolve("Scoty_SubMenus_Collection"))
    val masks = Files.createDirectories(root.resolve("Scoty_Submenus_Mask"))
    writeIcon(icons.resolve("Fire-S.png"), Color.RED)
    writeIcon(masks.resolve("scoty_SubMn_Mask_Menu01.png"), Color.WHITE)

    val catalog = ButtonOverlayAssetCatalog.scanRoot(root)

    assertEquals(catalog.fullIcons.map(_.label), Vector("Fire S"))
    assertEquals(catalog.masks.map(_.label), Vector("Menu 01 Overlay"))
    assertEquals(catalog.assets.map(_.kind).toSet, Set(ButtonOverlayAssetKind.FullIcon, ButtonOverlayAssetKind.Mask))
    assertEquals(catalog.diagnostics, Vector.empty)
  }

  test("derives collection root from configured generated canonical tree folder") {
    val root = Files.createTempDirectory("sc4-scotty-tree-icons")
    val generatedTree = Files.createDirectories(root.resolve("scoty_Submenus_Gen"))
    val masks = Files.createDirectories(root.resolve("Scoty_Submenus_Mask"))
    writeIcon(masks.resolve("scoty_SubMn_Mask_Tab01.png"), Color.YELLOW)

    val catalog = ButtonOverlayAssetCatalog.scan(Some(generatedTree))

    assertEquals(catalog.masks.map(_.label), Vector("Tab 01 Overlay"))
  }

  test("derives collection root from configured mask folder") {
    val root = Files.createTempDirectory("sc4-scotty-mask-icons")
    val icons = Files.createDirectories(root.resolve("Scoty_SubMenus_Collection"))
    val masks = Files.createDirectories(root.resolve("Scoty_Submenus_Mask"))
    writeIcon(icons.resolve("Park-S.png"), Color.GREEN)
    writeIcon(masks.resolve("scoty_SubMn_Mask_Tab01.png"), Color.YELLOW)

    val catalog = ButtonOverlayAssetCatalog.scan(Some(masks))

    assertEquals(catalog.fullIcons.map(_.label), Vector("Park S"))
    assertEquals(catalog.masks.map(_.label), Vector("Tab 01 Overlay"))
  }

  test("reports non-canonical png assets without failing the catalog") {
    val root = Files.createTempDirectory("sc4-scotty-bad-icons")
    val masks = Files.createDirectories(root.resolve("Scoty_Submenus_Mask"))
    val bad = BufferedImage(12, 12, BufferedImage.TYPE_INT_ARGB)
    javax.imageio.ImageIO.write(bad, "png", masks.resolve("tiny.png").toFile)

    val catalog = ButtonOverlayAssetCatalog.scanRoot(root)

    assertEquals(catalog.assets, Vector.empty)
    assert(catalog.diagnostics.exists(_.contains("expected 176 x 44 PNG")))
  }

  private def writeIcon(path: Path, color: Color): Unit =
    val image = BufferedImage(Sc4IconStrip.FrameSize, Sc4IconStrip.FrameSize, BufferedImage.TYPE_INT_ARGB)
    var y = 0
    while y < image.getHeight do
      var x = 0
      while x < image.getWidth do
        image.setRGB(x, y, color.getRGB)
        x += 1
      y += 1
    val bytes = Sc4IconStrip.encodePng(Sc4IconStrip.repeatFrame(image)).toOption.get
    Files.write(path, bytes.toArray)
end ButtonOverlayAssetCatalogSuite
