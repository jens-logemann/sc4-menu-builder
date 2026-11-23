package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.dbpf.PngDimensions

class PngDimensionsSuite extends munit.FunSuite:
  test("reads PNG IHDR dimensions without decoding the image payload") {
    val png = minimalPngHeader(width = 176, height = 44)

    assertEquals(PngDimensions.read(png), Some(176 -> 44))
  }

  test("rejects non-PNG and incomplete PNG headers") {
    assertEquals(PngDimensions.read(Array[Byte](0, 1, 2, 3)), None)

    val incomplete = minimalPngHeader(width = 1, height = 1).take(20)
    assertEquals(PngDimensions.read(incomplete), None)
  }

  test("rejects invalid or empty PNG dimensions") {
    assertEquals(PngDimensions.read(minimalPngHeader(width = 0, height = 44)), None)
    assertEquals(PngDimensions.read(minimalPngHeader(width = 176, height = 0)), None)
  }

  private def minimalPngHeader(width: Int, height: Int): Array[Byte] =
    val bytes = Array.ofDim[Byte](33)
    Array[Byte](0x89.toByte, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a).copyToArray(bytes, 0)
    writeInt(bytes, 8, 13)
    "IHDR".getBytes(java.nio.charset.StandardCharsets.US_ASCII).copyToArray(bytes, 12)
    writeInt(bytes, 16, width)
    writeInt(bytes, 20, height)
    bytes(24) = 8.toByte
    bytes(25) = 6.toByte
    bytes

  private def writeInt(bytes: Array[Byte], offset: Int, value: Int): Unit =
    bytes(offset) = ((value >>> 24) & 0xff).toByte
    bytes(offset + 1) = ((value >>> 16) & 0xff).toByte
    bytes(offset + 2) = ((value >>> 8) & 0xff).toByte
    bytes(offset + 3) = (value & 0xff).toByte
end PngDimensionsSuite
