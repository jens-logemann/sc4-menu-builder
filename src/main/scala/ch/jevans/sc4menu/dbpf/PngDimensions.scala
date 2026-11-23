package ch.jevans.sc4menu.dbpf

object PngDimensions:
  private val Signature: Array[Byte] =
    Array[Byte](0x89.toByte, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)
  private val IhdrLength = 13
  private val MinimumHeaderSize = 24

  def read(bytes: Array[Byte]): Option[(Int, Int)] =
    if bytes.length < MinimumHeaderSize then None
    else if !hasSignature(bytes) then None
    else
      val chunkLength = readInt(bytes, 8)
      val chunkType = new String(bytes, 12, 4, java.nio.charset.StandardCharsets.US_ASCII)
      if chunkLength != IhdrLength || chunkType != "IHDR" then None
      else
        val width = readInt(bytes, 16)
        val height = readInt(bytes, 20)
        Option.when(width > 0 && height > 0)(width -> height)

  private def hasSignature(bytes: Array[Byte]): Boolean =
    Signature.indices.forall(index => bytes(index) == Signature(index))

  private def readInt(bytes: Array[Byte], offset: Int): Int =
    ((bytes(offset) & 0xff) << 24) |
      ((bytes(offset + 1) & 0xff) << 16) |
      ((bytes(offset + 2) & 0xff) << 8) |
      (bytes(offset + 3) & 0xff)
