package ch.jevans.sc4menu.resource

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import javax.imageio.ImageIO
import scala.util.control.NonFatal

enum Sc4IconState(val index: Int):
  case Disabled extends Sc4IconState(0)
  case Normal extends Sc4IconState(1)
  case Selected extends Sc4IconState(2)
  case Highlighted extends Sc4IconState(3)

enum Sc4IconScaleMode:
  case Fit
  case Fill
  case Stretch

final case class Sc4IconSourceRegion(x: Int, y: Int, width: Int, height: Int)

final case class Sc4IconRenderOptions(
    region: Option[Sc4IconSourceRegion] = None,
    scaleMode: Sc4IconScaleMode = Sc4IconScaleMode.Fit,
    background: Color = Sc4IconStrip.Transparent
)

object Sc4IconStrip:
  val FrameSize = 44
  val StateCount = 4
  val Width = FrameSize * StateCount
  val Height = FrameSize
  val Transparent: Color = Color(0, 0, 0, 0)

  def isCanonical(width: Int, height: Int): Boolean =
    width == Width && height == Height

  def decode(bytes: Array[Byte]): Either[String, BufferedImage] =
    try
      ImageIO.setUseCache(false)
      Option(ImageIO.read(ByteArrayInputStream(bytes)))
        .map(image => Right(toArgb(image)))
        .getOrElse(Left("Image data is not a readable image"))
    catch
      case NonFatal(error) =>
        Left(Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName))

  def decodePng(bytes: Vector[Byte]): Either[String, BufferedImage] =
    decode(bytes.toArray)

  def encodePng(image: BufferedImage): Either[String, Vector[Byte]] =
    try
      val output = ByteArrayOutputStream()
      val written = ImageIO.write(image, "png", output)
      if written then Right(output.toByteArray.toVector)
      else Left("No PNG writer is available")
    catch
      case NonFatal(error) =>
        Left(Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName))

  def frameBounds(state: Sc4IconState): (Int, Int, Int, Int) =
    (state.index * FrameSize, 0, FrameSize, FrameSize)

  def extractFrame(strip: BufferedImage, state: Sc4IconState): BufferedImage =
    val (x, y, width, height) = frameBounds(state)
    copyRegion(strip, x, y, width, height)

  def renderFrame(source: BufferedImage, options: Sc4IconRenderOptions = Sc4IconRenderOptions()): BufferedImage =
    val region = clampRegion(options.region.getOrElse(Sc4IconSourceRegion(0, 0, source.getWidth, source.getHeight)), source)
    val frame = BufferedImage(FrameSize, FrameSize, BufferedImage.TYPE_INT_ARGB)
    fill(frame, options.background.getRGB)
    val (drawX, drawY, drawWidth, drawHeight) = targetBounds(region.width, region.height, options.scaleMode)
    var y = 0
    while y < FrameSize do
      var x = 0
      while x < FrameSize do
        if x >= drawX && x < drawX + drawWidth && y >= drawY && y < drawY + drawHeight then
          val sourceX = mapCoordinate(x - drawX, drawWidth, region.x, region.width)
          val sourceY = mapCoordinate(y - drawY, drawHeight, region.y, region.height)
          val sampled = sampleBilinear(source, sourceX, sourceY)
          frame.setRGB(x, y, compositeOver(frame.getRGB(x, y), sampled))
        x += 1
      y += 1
    frame

  def repeatFrame(frame: BufferedImage): BufferedImage =
    fromFrames(Sc4IconState.values.map(_ -> frame).toMap)

  def fromSource(source: BufferedImage, options: Sc4IconRenderOptions = Sc4IconRenderOptions()): BufferedImage =
    repeatFrame(renderFrame(source, options))

  def fromSourceWithLotStates(source: BufferedImage, options: Sc4IconRenderOptions = Sc4IconRenderOptions()): BufferedImage =
    val normal = coreNormalFrame(renderFrame(source, options))
    fromFrames(
      Map(
        Sc4IconState.Disabled -> disabledFrame(normal),
        Sc4IconState.Normal -> normal,
        Sc4IconState.Selected -> selectedFrame(normal),
        Sc4IconState.Highlighted -> highlightedFrame(normal)
      )
    )

  private val CoreCornerSize = 7
  private val KeepPixel = Int.MinValue
  private val TransparentExteriorPixel = rgba(255, 255, 255, 0)

  // Derived from the core game lot icon template 0x856DDBAC-0x6A386D26-0x00001111.
  // The template uses flat magenta content, which makes the rounded shape and state chrome separable from artwork.
  private val CoreShapeCornerAlpha: Array[Array[Int]] =
    Array(
      Array(0, 0, 0x1d, 0x70, 0xb7, 0xea, 0xff),
      Array(0, 0x39, 0xb0, 0xff, 0xff, 0xff, 0xff),
      Array(0x1d, 0xb0, 0xff, 0xff, 0xff, 0xff, 0xff),
      Array(0x70, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff),
      Array(0xb7, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff),
      Array(0xea, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff),
      Array(0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff)
    )

  private val CoreActiveCornerDirectAlpha: Array[Array[Int]] =
    Array(
      Array(0, 0, 0x1d, 0x70, 0xb7, 0xea, 0xff),
      Array(0, 0x39, 0xb0, 0xff, 0xff, 0xff, 0xff),
      Array(0x1d, 0xb0, 0xff, 0xff, 0xff, 0xff, 0xff),
      Array(0x70, 0xff, 0xff, -1, -1, -1, -1),
      Array(0xb7, 0xff, 0xff, -1, -1, -1, -1),
      Array(0xea, 0xff, 0xff, -1, -1, -1, -1),
      Array(0xff, 0xff, 0xff, -1, -1, -1, -1)
    )

  private val SelectedOuterColor = (0x37, 0x46, 0x56)
  private val SelectedInnerColor = (0xdc, 0xe1, 0xd6)

  private val CoreHighlightedCornerOverlayAlpha: Array[Array[Int]] =
    Array(
      Array(0, 0, 0, 0, 0, 0, 0),
      Array(0, 0, 0, 0, 0, 0, 0),
      Array(0, 0, 0, 0, 0, 0, 0),
      Array(0, 0, 0, 0xe2, 0x8f, 0x48, 0x15),
      Array(0, 0, 0, 0x8f, 0, 0, 0),
      Array(0, 0, 0, 0x48, 0, 0, 0),
      Array(0, 0, 0, 0x15, 0, 0, 0)
    )

  def fromFrames(frames: Map[Sc4IconState, BufferedImage]): BufferedImage =
    val strip = BufferedImage(Width, Height, BufferedImage.TYPE_INT_ARGB)
    fill(strip, 0)
    Sc4IconState.values.foreach { state =>
      val frame = frames.getOrElse(state, blankFrame())
      pasteFrame(strip, state, canonicalFrame(frame))
    }
    strip

  def overlay(baseStrip: BufferedImage, overlayStrip: BufferedImage): BufferedImage =
    val base = canonicalStrip(baseStrip)
    val overlay = canonicalStrip(overlayStrip)
    val composed = BufferedImage(Width, Height, BufferedImage.TYPE_INT_ARGB)
    var y = 0
    while y < Height do
      var x = 0
      while x < Width do
        composed.setRGB(x, y, compositeOver(base.getRGB(x, y), overlay.getRGB(x, y)))
        x += 1
      y += 1
    composed

  def fromSourceWithOverlay(
      source: BufferedImage,
      overlayStrip: BufferedImage,
      options: Sc4IconRenderOptions = Sc4IconRenderOptions()
  ): BufferedImage =
    overlay(fromSource(source, options), overlayStrip)

  private def canonicalStrip(image: BufferedImage): BufferedImage =
    if isCanonical(image.getWidth, image.getHeight) then toArgb(image)
    else fromSource(image, Sc4IconRenderOptions(scaleMode = Sc4IconScaleMode.Stretch))

  private def canonicalFrame(image: BufferedImage): BufferedImage =
    if image.getWidth == FrameSize && image.getHeight == FrameSize then toArgb(image)
    else renderFrame(image, Sc4IconRenderOptions(scaleMode = Sc4IconScaleMode.Stretch))

  private def disabledFrame(normal: BufferedImage): BufferedImage =
    val frame = BufferedImage(FrameSize, FrameSize, BufferedImage.TYPE_INT_ARGB)
    var y = 0
    while y < FrameSize do
      var x = 0
      while x < FrameSize do
        val source = normal.getRGB(x, y)
        val alpha = (source >>> 24) & 0xff
        val red = (source >>> 16) & 0xff
        val green = (source >>> 8) & 0xff
        val blue = source & 0xff
        val gray = ((red * 30 + green * 59 + blue * 11) / 100).max(0).min(255)
        val muted = rgba(
          mixChannel(gray, 182, 0.38),
          mixChannel(gray, 182, 0.38),
          mixChannel(gray, 182, 0.38),
          alpha
        )
        frame.setRGB(x, y, muted)
        x += 1
      y += 1
    frame

  private def coreNormalFrame(rendered: BufferedImage): BufferedImage =
    val frame = toArgb(rendered)
    var y = 0
    while y < FrameSize do
      var x = 0
      while x < FrameSize do
        shapeAlpha(x, y).foreach { alpha =>
          val source = frame.getRGB(x, y)
          val sourceAlpha = (source >>> 24) & 0xff
          if alpha == 0 || sourceAlpha == 0 then frame.setRGB(x, y, TransparentExteriorPixel)
          else
            val nextAlpha = math.round(sourceAlpha * alpha.toDouble / 255.0).toInt.max(0).min(255)
            frame.setRGB(x, y, (source & 0x00ffffff) | (nextAlpha << 24))
        }
        x += 1
      y += 1
    frame

  private def selectedFrame(normal: BufferedImage): BufferedImage =
    val frame = toArgb(normal)
    applyCoreSelectedBorder(frame)
    frame

  private def highlightedFrame(normal: BufferedImage): BufferedImage =
    val frame = toArgb(normal)
    applyCoreHighlightedBorder(frame)
    frame

  private def applyCoreSelectedBorder(frame: BufferedImage): Unit =
    var y = 0
    while y < FrameSize do
      var x = 0
      while x < FrameSize do
        selectedDirectColor(x, y).foreach(frame.setRGB(x, y, _))
        x += 1
      y += 1

  private def applyCoreHighlightedBorder(frame: BufferedImage): Unit =
    var y = 0
    while y < FrameSize do
      var x = 0
      while x < FrameSize do
        activeDirectAlpha(x, y) match
          case Some(0) =>
            frame.setRGB(x, y, TransparentExteriorPixel)
          case Some(alpha) =>
            frame.setRGB(x, y, rgba(255, 255, 255, alpha))
          case None => ()
        highlightedOverlayAlpha(x, y).filter(_ > 0).foreach { alpha =>
          frame.setRGB(x, y, compositeOver(frame.getRGB(x, y), rgba(255, 255, 255, alpha)))
        }
        x += 1
      y += 1

  private def shapeAlpha(x: Int, y: Int): Option[Int] =
    cornerCoordinates(x, y).map((cornerX, cornerY) => CoreShapeCornerAlpha(cornerY)(cornerX))

  private def activeDirectAlpha(x: Int, y: Int): Option[Int] =
    cornerCoordinates(x, y) match
      case Some((cornerX, cornerY)) =>
        val alpha = CoreActiveCornerDirectAlpha(cornerY)(cornerX)
        Option.when(alpha >= 0)(alpha)
      case None if x.min(y).min(FrameSize - 1 - x).min(FrameSize - 1 - y) <= 2 => Some(0xff)
      case None => None

  private def selectedDirectColor(x: Int, y: Int): Option[Int] =
    activeDirectAlpha(x, y).map {
      case 0 => TransparentExteriorPixel
      case alpha =>
        val (red, green, blue) = selectedBorderColor(x, y)
        rgba(red, green, blue, alpha)
    }

  private def selectedBorderColor(x: Int, y: Int): (Int, Int, Int) =
    val outer =
      cornerCoordinates(x, y) match
        case Some((cornerX, cornerY)) =>
          cornerX == 0 || cornerY == 0 || cornerX + cornerY <= 3
        case None =>
          x.min(y).min(FrameSize - 1 - x).min(FrameSize - 1 - y) == 0
    if outer then SelectedOuterColor else SelectedInnerColor

  private def highlightedOverlayAlpha(x: Int, y: Int): Option[Int] =
    cornerCoordinates(x, y).map((cornerX, cornerY) => CoreHighlightedCornerOverlayAlpha(cornerY)(cornerX))

  private def cornerCoordinates(x: Int, y: Int): Option[(Int, Int)] =
    val cornerX =
      if x < CoreCornerSize then x
      else if x >= FrameSize - CoreCornerSize then FrameSize - 1 - x
      else -1
    val cornerY =
      if y < CoreCornerSize then y
      else if y >= FrameSize - CoreCornerSize then FrameSize - 1 - y
      else -1
    Option.when(cornerX >= 0 && cornerY >= 0)(cornerX -> cornerY)

  private def mixChannel(left: Int, right: Int, amount: Double): Int =
    math.round(left * (1.0 - amount) + right * amount).toInt.max(0).min(255)

  private def rgba(red: Int, green: Int, blue: Int, alpha: Int): Int =
    ((alpha & 0xff) << 24) |
      ((red & 0xff) << 16) |
      ((green & 0xff) << 8) |
      (blue & 0xff)

  private def targetBounds(sourceWidth: Int, sourceHeight: Int, mode: Sc4IconScaleMode): (Int, Int, Int, Int) =
    mode match
      case Sc4IconScaleMode.Stretch =>
        (0, 0, FrameSize, FrameSize)
      case Sc4IconScaleMode.Fit =>
        val scale = math.min(FrameSize.toDouble / sourceWidth, FrameSize.toDouble / sourceHeight)
        val width = math.max(1, math.round(sourceWidth * scale).toInt)
        val height = math.max(1, math.round(sourceHeight * scale).toInt)
        ((FrameSize - width) / 2, (FrameSize - height) / 2, width, height)
      case Sc4IconScaleMode.Fill =>
        val scale = math.max(FrameSize.toDouble / sourceWidth, FrameSize.toDouble / sourceHeight)
        val width = math.max(1, math.round(sourceWidth * scale).toInt)
        val height = math.max(1, math.round(sourceHeight * scale).toInt)
        ((FrameSize - width) / 2, (FrameSize - height) / 2, width, height)

  private def clampRegion(region: Sc4IconSourceRegion, source: BufferedImage): Sc4IconSourceRegion =
    val x = region.x.max(0).min(source.getWidth - 1)
    val y = region.y.max(0).min(source.getHeight - 1)
    val width = region.width.max(1).min(source.getWidth - x)
    val height = region.height.max(1).min(source.getHeight - y)
    Sc4IconSourceRegion(x, y, width, height)

  private def mapCoordinate(offset: Int, targetSize: Int, sourceStart: Int, sourceSize: Int): Double =
    if targetSize <= 1 || sourceSize <= 1 then sourceStart.toDouble
    else sourceStart + offset.toDouble * (sourceSize - 1).toDouble / (targetSize - 1).toDouble

  private def blankFrame(): BufferedImage =
    BufferedImage(FrameSize, FrameSize, BufferedImage.TYPE_INT_ARGB)

  private def toArgb(source: BufferedImage): BufferedImage =
    copyRegion(source, 0, 0, source.getWidth, source.getHeight)

  private def copyRegion(source: BufferedImage, sourceX: Int, sourceY: Int, width: Int, height: Int): BufferedImage =
    val copy = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)
    var y = 0
    while y < height do
      var x = 0
      while x < width do
        copy.setRGB(x, y, source.getRGB(sourceX + x, sourceY + y))
        x += 1
      y += 1
    copy

  private def pasteFrame(strip: BufferedImage, state: Sc4IconState, frame: BufferedImage): Unit =
    val targetX = state.index * FrameSize
    var y = 0
    while y < FrameSize do
      var x = 0
      while x < FrameSize do
        strip.setRGB(targetX + x, y, frame.getRGB(x, y))
        x += 1
      y += 1

  private def fill(image: BufferedImage, argb: Int): Unit =
    var y = 0
    while y < image.getHeight do
      var x = 0
      while x < image.getWidth do
        image.setRGB(x, y, argb)
        x += 1
      y += 1

  private def sampleBilinear(source: BufferedImage, x: Double, y: Double): Int =
    val x0 = math.floor(x).toInt.max(0).min(source.getWidth - 1)
    val y0 = math.floor(y).toInt.max(0).min(source.getHeight - 1)
    val x1 = (x0 + 1).min(source.getWidth - 1)
    val y1 = (y0 + 1).min(source.getHeight - 1)
    val tx = (x - math.floor(x)).max(0.0).min(1.0)
    val ty = (y - math.floor(y)).max(0.0).min(1.0)
    val top = mix(source.getRGB(x0, y0), source.getRGB(x1, y0), tx)
    val bottom = mix(source.getRGB(x0, y1), source.getRGB(x1, y1), tx)
    mix(top, bottom, ty)

  private def mix(left: Int, right: Int, amount: Double): Int =
    val inverse = 1.0 - amount
    val a = math.round(((left >>> 24) & 0xff) * inverse + ((right >>> 24) & 0xff) * amount).toInt
    val r = math.round(((left >>> 16) & 0xff) * inverse + ((right >>> 16) & 0xff) * amount).toInt
    val g = math.round(((left >>> 8) & 0xff) * inverse + ((right >>> 8) & 0xff) * amount).toInt
    val b = math.round((left & 0xff) * inverse + (right & 0xff) * amount).toInt
    (a << 24) | (r << 16) | (g << 8) | b

  private def compositeOver(destination: Int, source: Int): Int =
    val sourceA = (source >>> 24) & 0xff
    if sourceA == 0 then destination
    else if sourceA == 255 then source
    else
      val destinationA = (destination >>> 24) & 0xff
      val inverseA = 255 - sourceA
      val outA = sourceA + destinationA * inverseA / 255
      if outA == 0 then 0
      else
        val sourceR = (source >>> 16) & 0xff
        val sourceG = (source >>> 8) & 0xff
        val sourceB = source & 0xff
        val destinationR = (destination >>> 16) & 0xff
        val destinationG = (destination >>> 8) & 0xff
        val destinationB = destination & 0xff
        val outR = (sourceR * sourceA + destinationR * destinationA * inverseA / 255) / outA
        val outG = (sourceG * sourceA + destinationG * destinationA * inverseA / 255) / outA
        val outB = (sourceB * sourceA + destinationB * destinationA * inverseA / 255) / outA
        (outA << 24) | (outR << 16) | (outG << 8) | outB
