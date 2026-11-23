package ch.jevans.sc4menu.resource

import ch.jevans.sc4menu.resource.{
  Sc4IconRenderOptions,
  Sc4IconScaleMode,
  Sc4IconSourceRegion,
  Sc4IconState,
  Sc4IconStrip
}

import java.awt.Color
import java.awt.image.BufferedImage

class Sc4IconStripSuite extends munit.FunSuite:
  test("creates a canonical four-state strip from one source image") {
    val source = solid(44, 44, Color.RED)

    val strip = Sc4IconStrip.fromSource(source)

    assertEquals(strip.getWidth, Sc4IconStrip.Width)
    assertEquals(strip.getHeight, Sc4IconStrip.Height)
    Sc4IconState.values.foreach { state =>
      assertEquals(Sc4IconStrip.extractFrame(strip, state).getRGB(22, 22), Color.RED.getRGB)
    }
  }

  test("crops the selected source region before scaling") {
    val source = BufferedImage(20, 10, BufferedImage.TYPE_INT_ARGB)
    fill(source, 0, 0, 10, 10, Color.RED)
    fill(source, 10, 0, 10, 10, Color.GREEN)

    val frame = Sc4IconStrip.renderFrame(
      source,
      Sc4IconRenderOptions(
        region = Some(Sc4IconSourceRegion(10, 0, 10, 10)),
        scaleMode = Sc4IconScaleMode.Stretch
      )
    )

    assertEquals(frame.getRGB(0, 0), Color.GREEN.getRGB)
    assertEquals(frame.getRGB(43, 43), Color.GREEN.getRGB)
  }

  test("fit mode preserves aspect ratio and fills uncovered pixels with background") {
    val source = solid(22, 44, Color.RED)

    val frame = Sc4IconStrip.renderFrame(
      source,
      Sc4IconRenderOptions(scaleMode = Sc4IconScaleMode.Fit, background = Color.BLUE)
    )

    assertEquals(frame.getRGB(0, 22), Color.BLUE.getRGB)
    assertEquals(frame.getRGB(22, 22), Color.RED.getRGB)
  }

  test("fill mode covers the complete frame") {
    val source = solid(22, 44, Color.RED)

    val frame = Sc4IconStrip.renderFrame(
      source,
      Sc4IconRenderOptions(scaleMode = Sc4IconScaleMode.Fill, background = Color.BLUE)
    )

    assertEquals(frame.getRGB(0, 22), Color.RED.getRGB)
    assertEquals(frame.getRGB(43, 22), Color.RED.getRGB)
  }

  test("overlays canonical strips state by state") {
    val base = Sc4IconStrip.fromSource(solid(44, 44, Color.BLUE))
    val overlayFrame = transparent(44, 44)
    fill(overlayFrame, 0, 0, 44, 44, Color.GREEN)
    val overlayStrip = Sc4IconStrip.fromFrames(Map(Sc4IconState.Selected -> overlayFrame))

    val result = Sc4IconStrip.overlay(base, overlayStrip)

    assertEquals(Sc4IconStrip.extractFrame(result, Sc4IconState.Normal).getRGB(22, 22), Color.BLUE.getRGB)
    assertEquals(Sc4IconStrip.extractFrame(result, Sc4IconState.Selected).getRGB(22, 22), Color.GREEN.getRGB)
  }

  test("source with overlay repeats button artwork without lot icon state chrome") {
    val source = solid(44, 44, Color.BLUE)
    val overlayFrame = transparent(44, 44)
    fill(overlayFrame, 0, 0, 44, 1, Color.WHITE)
    val overlayStrip = Sc4IconStrip.fromFrames(Map(Sc4IconState.Highlighted -> overlayFrame))

    val result = Sc4IconStrip.fromSourceWithOverlay(source, overlayStrip)

    assertEquals(Sc4IconStrip.extractFrame(result, Sc4IconState.Normal).getRGB(0, 0), Color.BLUE.getRGB)
    assertEquals(Sc4IconStrip.extractFrame(result, Sc4IconState.Selected).getRGB(0, 0), Color.BLUE.getRGB)
    assertEquals(Sc4IconStrip.extractFrame(result, Sc4IconState.Highlighted).getRGB(0, 0), Color.WHITE.getRGB)
  }

  test("encodes and decodes generated icon strips as PNG") {
    val strip = Sc4IconStrip.fromSource(solid(44, 44, Color.ORANGE))
    val bytes = Sc4IconStrip.encodePng(strip).toOption.get

    val decoded = Sc4IconStrip.decodePng(bytes).toOption.get

    assertEquals(decoded.getWidth, Sc4IconStrip.Width)
    assertEquals(decoded.getHeight, Sc4IconStrip.Height)
    assertEquals(Sc4IconStrip.extractFrame(decoded, Sc4IconState.Highlighted).getRGB(22, 22), Color.ORANGE.getRGB)
  }

  test("lot state generation clips the normal frame and uses distinct core state masks") {
    val source = solid(44, 44, Color.RED)

    val strip = Sc4IconStrip.fromSourceWithLotStates(source)
    val normal = Sc4IconStrip.extractFrame(strip, Sc4IconState.Normal)
    val selected = Sc4IconStrip.extractFrame(strip, Sc4IconState.Selected)
    val highlighted = Sc4IconStrip.extractFrame(strip, Sc4IconState.Highlighted)

    assertEquals(selected.getRGB(22, 22), normal.getRGB(22, 22))
    assertEquals(highlighted.getRGB(22, 22), normal.getRGB(22, 22))
    assertEquals(selected.getRGB(0, 22), 0xff374656)
    assertEquals(selected.getRGB(2, 22), 0xffdce1d6)
    assertEquals(highlighted.getRGB(2, 22), Color.WHITE.getRGB)
    assertNotEquals(selected.getRGB(0, 22), highlighted.getRGB(0, 22))
    assertEquals(alpha(normal.getRGB(0, 0)), 0)
    assertNotEquals(rgb(normal.getRGB(0, 0)), 0)
    assertNotEquals(rgb(normal.getRGB(0, 0)), Color.RED.getRGB & 0x00ffffff)
    assertEquals(normal.getRGB(2, 0), 0x1dff0000)
    assertEquals(alpha(selected.getRGB(0, 0)), 0)
    assertNotEquals(rgb(selected.getRGB(0, 0)), 0)
    assertNotEquals(rgb(selected.getRGB(0, 0)), Color.RED.getRGB & 0x00ffffff)
    assertEquals(selected.getRGB(2, 0), 0x1d374656)
    assertEquals(alpha(highlighted.getRGB(0, 0)), 0)
    assertNotEquals(rgb(highlighted.getRGB(0, 0)), 0)
    assertNotEquals(rgb(highlighted.getRGB(0, 0)), Color.RED.getRGB & 0x00ffffff)
    assertEquals(highlighted.getRGB(2, 0), 0x1dffffff)
    assertEquals(selected.getRGB(3, 3), normal.getRGB(3, 3))
    assertEquals(highlighted.getRGB(3, 3), 0xffffe2e2)
    assertNotEquals(selected.getRGB(3, 3), highlighted.getRGB(3, 3))
  }

  test("lot disabled state desaturates the source image") {
    val source = solid(44, 44, Color.RED)

    val disabled = Sc4IconStrip.extractFrame(Sc4IconStrip.fromSourceWithLotStates(source), Sc4IconState.Disabled)
    val center = Color(disabled.getRGB(22, 22), true)

    assert(center.getRed == center.getGreen && center.getGreen == center.getBlue)
    assert(center.getRed != Color.RED.getRed)
  }

  private def solid(width: Int, height: Int, color: Color): BufferedImage =
    val image = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)
    fill(image, 0, 0, width, height, color)
    image

  private def fill(image: BufferedImage, x: Int, y: Int, width: Int, height: Int, color: Color): Unit =
    var row = y
    while row < y + height do
      var column = x
      while column < x + width do
        image.setRGB(column, row, color.getRGB)
        column += 1
      row += 1

  private def transparent(width: Int, height: Int): BufferedImage =
    BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)

  private def alpha(argb: Int): Int =
    (argb >>> 24) & 0xff

  private def rgb(argb: Int): Int =
    argb & 0x00ffffff
end Sc4IconStripSuite
