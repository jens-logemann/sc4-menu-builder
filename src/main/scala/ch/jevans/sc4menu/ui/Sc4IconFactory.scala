package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.resource.Sc4IconState

import java.awt.RenderingHints
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.util.{Arrays, LinkedHashMap, Map as JMap}
import javax.imageio.ImageIO
import javax.swing.ImageIcon

object Sc4IconFactory:
  private val MaxCachedIcons = 4096
  private val DownscaleStep = 0.75d
  private val DownscaleStepThreshold = 1.4d
  val TooltipMaxIconSize = 96
  private val cacheLock = new AnyRef
  private val iconCache = new LinkedHashMap[IconCacheKey, ImageIcon](256, 0.75f, true):
    override protected def removeEldestEntry(eldest: JMap.Entry[IconCacheKey, ImageIcon]): Boolean =
      size() > MaxCachedIcons

  def icon(resource: ImageResourceSnapshot, size: Int): Option[ImageIcon] =
    icon(resource, size, size)

  def naturalIcon(resource: ImageResourceSnapshot): Option[ImageIcon] =
    icon(resource, TooltipMaxIconSize, TooltipMaxIconSize)

  def icon(resource: ImageResourceSnapshot, maxWidth: Int, maxHeight: Int): Option[ImageIcon] =
    if resource.bytes.isEmpty then None
    else
      val key = IconCacheKey(resource, maxWidth, maxHeight)
      cacheLock.synchronized(Option(iconCache.get(key))) match
        case cached @ Some(_) => cached
        case None =>
          try
            ImageIO.setUseCache(false)
            val image = ImageIO.read(ByteArrayInputStream(resource.bytes))
            Option(image).map { source =>
              val frame = rightmostFrame(source)
              val icon = ImageIcon(scaleToFit(frame, maxWidth, maxHeight))
              cacheLock.synchronized {
                Option(iconCache.get(key)).getOrElse {
                  iconCache.put(key, icon)
                  icon
                }
              }
            }
          catch case _: Exception => None

  def frameBounds(width: Int, height: Int): (Int, Int, Int, Int) =
    if width >= height * 4 then
      val frameWidth = math.max(1, width / 4)
      (frameWidth * Sc4IconState.Normal.index, 0, frameWidth, height)
    else (0, 0, width, height)

  def scaledSize(width: Int, height: Int, maxWidth: Int, maxHeight: Int): (Int, Int) =
    val scale =
      math.min(maxWidth.toDouble / width, maxHeight.toDouble / height)
        .min(1.0)
        .max(0.01)
    math.max(1, math.round(width * scale).toInt) -> math.max(1, math.round(height * scale).toInt)

  private def rightmostFrame(source: BufferedImage): BufferedImage =
    val (x, y, width, height) = frameBounds(source.getWidth, source.getHeight)
    val frame = source.getSubimage(x, y, width, height)
    val copy = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB_PRE)
    val graphics = copy.createGraphics()
    try graphics.drawImage(frame, 0, 0, null)
    finally graphics.dispose()

    clearFullyTransparentPixels(copy)
    copy

  private def scaleToFit(source: BufferedImage, maxWidth: Int, maxHeight: Int): BufferedImage =
    val (width, height) = scaledSize(source.getWidth, source.getHeight, maxWidth, maxHeight)
    if width == source.getWidth && height == source.getHeight then source
    else progressiveDownscale(source, width, height)

  private def progressiveDownscale(source: BufferedImage, targetWidth: Int, targetHeight: Int): BufferedImage =
    var current = source
    var currentWidth = source.getWidth
    var currentHeight = source.getHeight
    while shouldUseIntermediateStep(currentWidth, currentHeight, targetWidth, targetHeight) do
      val nextWidth = nextIntermediateDimension(currentWidth, targetWidth)
      val nextHeight = nextIntermediateDimension(currentHeight, targetHeight)
      current = scaleExact(current, nextWidth, nextHeight, RenderingHints.VALUE_INTERPOLATION_BILINEAR)
      currentWidth = nextWidth
      currentHeight = nextHeight
    if currentWidth == targetWidth && currentHeight == targetHeight then current
    else scaleExact(current, targetWidth, targetHeight, RenderingHints.VALUE_INTERPOLATION_BICUBIC)

  private def shouldUseIntermediateStep(currentWidth: Int, currentHeight: Int, targetWidth: Int, targetHeight: Int): Boolean =
    currentWidth > math.ceil(targetWidth * DownscaleStepThreshold).toInt ||
      currentHeight > math.ceil(targetHeight * DownscaleStepThreshold).toInt

  private def nextIntermediateDimension(current: Int, target: Int): Int =
    math.max(target, math.floor(current * DownscaleStep).toInt).min(current - 1).max(target)

  private def scaleExact(source: BufferedImage, width: Int, height: Int, interpolation: AnyRef): BufferedImage =
    val scaled = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB_PRE)
    val graphics = scaled.createGraphics()
    try
      graphics.setRenderingHint(RenderingHints.KEY_INTERPOLATION, interpolation)
      graphics.setRenderingHint(RenderingHints.KEY_RENDERING, RenderingHints.VALUE_RENDER_QUALITY)
      graphics.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
      graphics.setRenderingHint(RenderingHints.KEY_ALPHA_INTERPOLATION, RenderingHints.VALUE_ALPHA_INTERPOLATION_QUALITY)
      graphics.setRenderingHint(RenderingHints.KEY_COLOR_RENDERING, RenderingHints.VALUE_COLOR_RENDER_QUALITY)
      graphics.drawImage(source, 0, 0, width, height, null)
    finally graphics.dispose()
    clearFullyTransparentPixels(scaled)
    scaled

  private def clearFullyTransparentPixels(image: BufferedImage): Unit =
    var row = 0
    while row < image.getHeight do
      var column = 0
      while column < image.getWidth do
        val argb = image.getRGB(column, row)
        if ((argb >>> 24) == 0) then image.setRGB(column, row, 0)
        column += 1
      row += 1

  private final case class IconCacheKey(
      entryTgi: TgiKey,
      kind: ResourceKind,
      byteSize: Int,
      width: Option[Int],
      height: Option[Int],
      bytesHash: Int,
      maxWidth: Int,
      maxHeight: Int
  )

  private object IconCacheKey:
    def apply(resource: ImageResourceSnapshot, maxWidth: Int, maxHeight: Int): IconCacheKey =
      IconCacheKey(
        resource.entryTgi,
        resource.kind,
        resource.byteSize,
        resource.width,
        resource.height,
        Arrays.hashCode(resource.bytes),
        maxWidth,
        maxHeight
      )
