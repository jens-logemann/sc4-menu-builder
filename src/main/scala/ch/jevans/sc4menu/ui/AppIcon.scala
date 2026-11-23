package ch.jevans.sc4menu.ui

import java.awt.{GraphicsEnvironment, Image, Taskbar}
import java.awt.image.BaseMultiResolutionImage
import java.net.URL
import javax.imageio.ImageIO
import javax.swing.JFrame
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

object AppIcon:
  val RuntimeIconSizes: Vector[Int] = Vector(16, 20, 24, 32, 40, 48, 64, 128, 256, 512)

  private val ResourceRoot = "/ch/jevans/sc4menu/app-icons"

  def applyTo(frame: JFrame): Unit =
    val images = loadImages()
    if images.nonEmpty then
      frame.setIconImages(images.asJava)
      setTaskbarIcon(images)

  def loadImages(): Vector[Image] =
    RuntimeIconSizes.flatMap(loadImage)

  def resourceUrl(size: Int): Option[URL] =
    Option(getClass.getResource(resourcePath(size)))

  private def loadImage(size: Int): Option[Image] =
    Option(getClass.getResourceAsStream(resourcePath(size))).flatMap { stream =>
      Using(stream)(ImageIO.read).toOption.filter(_ != null)
    }

  private def resourcePath(size: Int): String =
    s"$ResourceRoot/sc4-menu-builder-$size.png"

  private def setTaskbarIcon(images: Vector[Image]): Unit =
    if !GraphicsEnvironment.isHeadless then
      try
        if Taskbar.isTaskbarSupported then
          val taskbar = Taskbar.getTaskbar
          if taskbar.isSupported(Taskbar.Feature.ICON_IMAGE) then
            taskbarIconImage(images).foreach(taskbar.setIconImage)
      catch
        case NonFatal(_) => ()

  private[sc4menu] def taskbarIconImage(images: Vector[Image]): Option[Image] =
    images match
      case Vector()      => None
      case Vector(image) => Some(image)
      case many =>
        val variants = many.toArray
        val baseIndex = math.max(0, many.indexWhere(_.getWidth(null) == 48))
        Some(new BaseMultiResolutionImage(baseIndex, variants*))
end AppIcon
