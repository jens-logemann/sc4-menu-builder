package ch.jevans.sc4menu.dbpf

import java.io.ByteArrayInputStream
import javax.imageio.ImageIO
import scala.util.control.NonFatal

object PngValidation:
  def validate(bytes: Array[Byte]): Either[String, (Int, Int)] =
    PngDimensions.read(bytes).toRight("PNG data has no valid signature and IHDR dimensions").flatMap { headerDimensions =>
      try
        val input = ByteArrayInputStream(bytes)
        try
          Option(ImageIO.read(input)) match
            case None => Left("PNG data could not be decoded")
            case Some(image) =>
              val decodedDimensions = image.getWidth -> image.getHeight
              if decodedDimensions == headerDimensions then Right(decodedDimensions)
              else Left(s"PNG header dimensions ${headerDimensions._1}x${headerDimensions._2} do not match decoded dimensions ${decodedDimensions._1}x${decodedDimensions._2}")
        finally input.close()
      catch
        case NonFatal(error) =>
          Left(s"PNG data could not be decoded: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")
    }
