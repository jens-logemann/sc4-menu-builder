package ch.jevans.sc4menu.testing

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import javax.imageio.ImageIO

object SyntheticPng:
  def bytes(width: Int, height: Int, color: Int = 0xff4b6eaf): Array[Byte] =
    val image = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)
    val pixels = Array.fill(width * height)(color)
    image.setRGB(0, 0, width, height, pixels, 0, width)
    val output = ByteArrayOutputStream()
    try
      if !ImageIO.write(image, "png", output) then throw IllegalStateException("PNG writer is unavailable")
      output.toByteArray
    finally output.close()
