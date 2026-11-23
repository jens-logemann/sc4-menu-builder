package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.resource.{Sc4IconState, Sc4IconStrip}
import ch.jevans.sc4menu.ui.IconStripStateAnalysis

import java.awt.Color
import java.awt.image.BufferedImage

class IconStripStateAnalysisSuite extends munit.FunSuite:
  test("finds stable state pixels across sample strips") {
    val strips = Vector(sampleStrip(Color.RED), sampleStrip(Color.BLUE))

    val report = IconStripStateAnalysis.analyze(strips)
    val selected = report.stateReports.find(_.state == Sc4IconState.Selected).get
    val highlighted = report.stateReports.find(_.state == Sc4IconState.Highlighted).get

    assert(selected.stablePixelCount > 0)
    assert(highlighted.stablePixelCount > 0)
    assert(selected.stableBounds.nonEmpty)
    assert(highlighted.stableBounds.nonEmpty)
  }

  private def sampleStrip(normalColor: Color): BufferedImage =
    val normal = solid(normalColor)
    val selected = solid(normalColor)
    val highlighted = solid(normalColor)
    var y = 0
    while y < Sc4IconStrip.FrameSize do
      selected.setRGB(0, y, Color.GREEN.getRGB)
      highlighted.setRGB(Sc4IconStrip.FrameSize - 1, y, Color.YELLOW.getRGB)
      y += 1
    Sc4IconStrip.fromFrames(
      Map(
        Sc4IconState.Disabled -> solid(Color.GRAY),
        Sc4IconState.Normal -> normal,
        Sc4IconState.Selected -> selected,
        Sc4IconState.Highlighted -> highlighted
      )
    )

  private def solid(color: Color): BufferedImage =
    val image = BufferedImage(Sc4IconStrip.FrameSize, Sc4IconStrip.FrameSize, BufferedImage.TYPE_INT_ARGB)
    var y = 0
    while y < image.getHeight do
      var x = 0
      while x < image.getWidth do
        image.setRGB(x, y, color.getRGB)
        x += 1
      y += 1
    image
end IconStripStateAnalysisSuite
