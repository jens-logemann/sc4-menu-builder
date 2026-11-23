package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.AppIcon

import java.awt.image.{BaseMultiResolutionImage, BufferedImage}
import javax.imageio.ImageIO

class AppIconSuite extends munit.FunSuite:
  test("loads all bundled runtime app icon sizes") {
    val sizes = AppIcon.loadImages().map(image => image.getWidth(null) -> image.getHeight(null))

    assertEquals(sizes, AppIcon.RuntimeIconSizes.map(size => size -> size))
  }

  test("exposes resource URLs for bundled app icons") {
    val url = AppIcon.resourceUrl(128).map(_.toExternalForm).getOrElse("")

    assert(url.endsWith("/ch/jevans/sc4menu/app-icons/sc4-menu-builder-128.png"))
  }

  test("large bundled app icon corners are transparent") {
    val image = ImageIO.read(AppIcon.resourceUrl(128).get)
    val cornerAlphas = Vector(
      alphaAt(image, 0, 0),
      alphaAt(image, image.getWidth - 1, 0),
      alphaAt(image, 0, image.getHeight - 1),
      alphaAt(image, image.getWidth - 1, image.getHeight - 1),
    )

    assertEquals(cornerAlphas, Vector.fill(4)(0))
  }

  test("large bundled app icon is centered away from canvas edges") {
    val image = ImageIO.read(AppIcon.resourceUrl(128).get)

    val bounds = alphaBounds(image)
    val leftInset = bounds.minX
    val topInset = bounds.minY
    val rightInset = image.getWidth - 1 - bounds.maxX
    val bottomInset = image.getHeight - 1 - bounds.maxY

    assert(leftInset >= 6, s"Expected visible icon to be inset from left edge, got $leftInset")
    assert(topInset >= 6, s"Expected visible icon to be inset from top edge, got $topInset")
    assert(rightInset >= 6, s"Expected visible icon to be inset from right edge, got $rightInset")
    assert(bottomInset >= 6, s"Expected visible icon to be inset from bottom edge, got $bottomInset")
    assert(math.abs(leftInset - rightInset) <= 3, s"Expected horizontal centering, got $leftInset/$rightInset")
    assert(math.abs(topInset - bottomInset) <= 3, s"Expected vertical centering, got $topInset/$bottomInset")
  }

  test("uses a multi-resolution taskbar image with a medium fallback") {
    val images =
      AppIcon.RuntimeIconSizes.map(size => BufferedImage(size, size, BufferedImage.TYPE_INT_ARGB))

    val taskbarImage = AppIcon.taskbarIconImage(images).get

    assert(taskbarImage.isInstanceOf[BaseMultiResolutionImage])
    assertEquals(taskbarImage.getWidth(null), 48)
    assertEquals(taskbarImage.getHeight(null), 48)
  }

  test("uses the only available image directly for the taskbar") {
    val image = BufferedImage(32, 32, BufferedImage.TYPE_INT_ARGB)

    assertEquals(AppIcon.taskbarIconImage(Vector(image)), Some(image))
  }

  private def alphaAt(image: BufferedImage, x: Int, y: Int): Int =
    (image.getRGB(x, y) >>> 24) & 0xff

  private def alphaBounds(image: BufferedImage): AlphaBounds =
    var minX = image.getWidth
    var minY = image.getHeight
    var maxX = -1
    var maxY = -1
    var y = 0
    while y < image.getHeight do
      var x = 0
      while x < image.getWidth do
        if alphaAt(image, x, y) != 0 then
          minX = math.min(minX, x)
          minY = math.min(minY, y)
          maxX = math.max(maxX, x)
          maxY = math.max(maxY, y)
        x += 1
      y += 1
    AlphaBounds(minX, minY, maxX, maxY)

  private final case class AlphaBounds(minX: Int, minY: Int, maxX: Int, maxY: Int)
