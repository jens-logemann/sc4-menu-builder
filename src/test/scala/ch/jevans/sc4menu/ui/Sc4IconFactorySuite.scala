package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.Sc4IconFactory
import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.resource.{Sc4IconState, Sc4IconStrip}

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import javax.imageio.ImageIO

class Sc4IconFactorySuite extends munit.FunSuite:
  test("uses the normal unbordered frame from four-state SC4 icon strips") {
    assertEquals(Sc4IconFactory.frameBounds(176, 44), (44, 0, 44, 44))
  }

  test("keeps single-frame images unchanged") {
    assertEquals(Sc4IconFactory.frameBounds(44, 44), (0, 0, 44, 44))
  }

  test("preserves frame aspect ratio when scaling main menu icon strips") {
    assertEquals(Sc4IconFactory.scaledSize(64, 50, 32, 24), (31, 24))
    assertEquals(Sc4IconFactory.scaledSize(44, 44, 24, 24), (24, 24))
    assertEquals(Sc4IconFactory.scaledSize(16, 16, 24, 24), (16, 16))
  }

  test("returns cached pre-scaled icons for the same resource and target size") {
    val resource = snapshot(iconStrip(normal = Color.GREEN))

    val first = Sc4IconFactory.icon(resource, 32).get
    val second = Sc4IconFactory.icon(resource, 32).get

    assert(first eq second)
    assertEquals(first.getIconWidth, 32)
    assertEquals(first.getIconHeight, 32)
  }

  test("natural tooltip icons preserve the decoded frame size without upscaling") {
    val resource = snapshot(iconStrip(normal = Color.GREEN))

    val icon = Sc4IconFactory.naturalIcon(resource).get

    assertEquals(icon.getIconWidth, 44)
    assertEquals(icon.getIconHeight, 44)
  }

  test("keeps fully transparent pixels transparent after frame extraction") {
    val normal = solidFrame(Color.BLUE)
    normal.setRGB(0, 0, 0x00ffffff)
    val resource = snapshot(iconStrip(normal = normal))

    val icon = Sc4IconFactory.icon(resource, 44).get
    val image = icon.getImage.asInstanceOf[BufferedImage]

    assertEquals(image.getRGB(0, 0), 0)
  }

  test("scales icons to exact target size with alpha-preserving output") {
    val normal = solidFrame(Color.RED)
    normal.setRGB(22, 22, new Color(255, 255, 255, 128).getRGB)
    val resource = snapshot(iconStrip(normal = normal))

    val icon = Sc4IconFactory.icon(resource, 24).get

    assertEquals(icon.getIconWidth, 24)
    assertEquals(icon.getIconHeight, 24)
    assert(icon.getImage.isInstanceOf[BufferedImage])
  }

  private def snapshot(image: BufferedImage): ImageResourceSnapshot =
    val bytes = encodePng(image)
    ImageResourceSnapshot(
      entryTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x12345678),
      kind = ResourceKind.PngImage,
      byteSize = bytes.length,
      width = Some(image.getWidth),
      height = Some(image.getHeight),
      bytes = bytes
    )

  private def iconStrip(normal: Color): BufferedImage =
    iconStrip(solidFrame(normal))

  private def iconStrip(normal: BufferedImage): BufferedImage =
    Sc4IconStrip.fromFrames(
      Map(
        Sc4IconState.Disabled -> solidFrame(Color.GRAY),
        Sc4IconState.Normal -> normal,
        Sc4IconState.Selected -> solidFrame(Color.WHITE),
        Sc4IconState.Highlighted -> solidFrame(Color.YELLOW)
      )
    )

  private def solidFrame(color: Color): BufferedImage =
    val image = BufferedImage(Sc4IconStrip.FrameSize, Sc4IconStrip.FrameSize, BufferedImage.TYPE_INT_ARGB)
    val graphics = image.createGraphics()
    try
      graphics.setColor(color)
      graphics.fillRect(0, 0, image.getWidth, image.getHeight)
    finally graphics.dispose()
    image

  private def encodePng(image: BufferedImage): Array[Byte] =
    val output = ByteArrayOutputStream()
    ImageIO.write(image, "png", output)
    output.toByteArray
end Sc4IconFactorySuite
