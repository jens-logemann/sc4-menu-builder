package ch.jevans.sc4menu.model

final case class TgiKey(tid: Int, gid: Int, iid: Int):
  def typeHex: String = Hex.u32(tid)
  def groupHex: String = Hex.u32(gid)
  def instanceHex: String = Hex.u32(iid)
  def display: String = s"$typeHex-$groupHex-$instanceHex"

object TgiKey:
  val ExemplarType: Int = 0x6534284a
  val CohortType: Int = 0x05342861
  val LTextType: Int = 0x2026960b
  val FshType: Int = 0x7ab50e44
  val PngType: Int = 0x856ddbac
  val LotIconPngGroup: Int = 0x6a386d26

  val DbdfDirectory: TgiKey = TgiKey(0xe86b1eef, 0xe86b1eef, 0x286b1f03)

  def parseHex(text: String): Either[String, TgiKey] =
    val parts = text.trim.split("[-:,\\s]+").filter(_.nonEmpty)
    if parts.length != 3 then Left(s"Expected TGI as three hex numbers, got '$text'")
    else
      for
        tid <- Hex.parseU32(parts(0)).left.map(err => s"Invalid type ID: $err")
        gid <- Hex.parseU32(parts(1)).left.map(err => s"Invalid group ID: $err")
        iid <- Hex.parseU32(parts(2)).left.map(err => s"Invalid instance ID: $err")
      yield TgiKey(tid, gid, iid)

object Hex:
  def u32(value: Int): String =
    f"0x${java.lang.Integer.toUnsignedLong(value)}%08X"

  def parseU32(text: String): Either[String, Int] =
    val normalized = text.trim.stripPrefix("0x").stripPrefix("0X")
    if normalized.isEmpty || normalized.length > 8 then Left(s"'$text' is not a 32-bit hex value")
    else
      try Right(java.lang.Long.parseUnsignedLong(normalized, 16).toInt)
      catch case _: NumberFormatException => Left(s"'$text' is not hexadecimal")
