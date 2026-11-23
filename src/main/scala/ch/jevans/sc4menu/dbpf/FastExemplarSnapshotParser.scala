package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.{Hex, TgiKey}

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.charset.StandardCharsets

private[dbpf] object FastExemplarSnapshotParser:
  private val BinaryExemplarMagic = asciiMagic("EQZB")
  private val BinaryCohortMagic = asciiMagic("CQZB")
  private val TextExemplarMagic = asciiMagic("EQZT")
  private val TextCohortMagic = asciiMagic("CQZT")
  private val BinaryVersion = asciiMagic("1###")

  private val KeyTypeSingle = 0x0000
  private val KeyTypeMulti = 0x0080

  private val TypeUint8 = 0x0100
  private val TypeUint16 = 0x0200
  private val TypeUint32 = 0x0300
  private val TypeSint32 = 0x0700
  private val TypeSint64 = 0x0800
  private val TypeFloat32 = 0x0900
  private val TypeBool = 0x0b00
  private val TypeString = 0x0c00

  enum FallbackReason:
    case EmptyInterestingProperties
    case ShortHeader
    case UnsupportedMagicOrVersion
    case NegativePropertyCount
    case UnsupportedPropertyFormat
    case MalformedPropertyBytes
    case TrailingBytes

    def detailKey: String =
      this match
        case EmptyInterestingProperties => "emptyInterestingProperties"
        case ShortHeader                => "shortHeader"
        case UnsupportedMagicOrVersion  => "unsupportedMagicOrVersion"
        case NegativePropertyCount      => "negativePropertyCount"
        case UnsupportedPropertyFormat  => "unsupportedPropertyFormat"
        case MalformedPropertyBytes     => "malformedPropertyBytes"
        case TrailingBytes              => "trailingBytes"

  enum ParseResult:
    case Success(parsed: Parsed)
    case Fallback(reason: FallbackReason)

  final case class Parsed(snapshot: ExemplarPropertySnapshot, propertyExtractNanos: Long)

  def parse(
      bytes: Array[Byte],
      entryTgi: TgiKey,
      isCohort: Boolean,
      entryOrdinal: Int,
      interestingProperties: Set[Int]
  ): ParseResult =
    if interestingProperties.isEmpty then ParseResult.Fallback(FallbackReason.EmptyInterestingProperties)
    else
      val buffer = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN)
      if buffer.remaining() < 24 then
        ParseResult.Fallback(FallbackReason.ShortHeader)
      else
        val expectedMagic = if isCohort then BinaryCohortMagic else BinaryExemplarMagic
        val expectedTextMagic = if isCohort then TextCohortMagic else TextExemplarMagic
        val magic = buffer.getInt()
        val version = buffer.getInt()
        if version != BinaryVersion then ParseResult.Fallback(FallbackReason.UnsupportedMagicOrVersion)
        else if magic == expectedTextMagic then parseText(bytes, entryTgi, isCohort, entryOrdinal, interestingProperties)
        else if magic != expectedMagic then ParseResult.Fallback(FallbackReason.UnsupportedMagicOrVersion)
        else
          val parent = TgiKey(buffer.getInt(), buffer.getInt(), buffer.getInt())
          val count = buffer.getInt()
          if count < 0 then ParseResult.Fallback(FallbackReason.NegativePropertyCount)
          else
            try
              val propertyStarted = System.nanoTime()
              val builder = Map.newBuilder[Int, DbpfPropertyValue]
              var index = 0
              while index < count do
                val propertyId = buffer.getInt()
                if interestingProperties.contains(propertyId) then
                  builder += propertyId -> readProperty(buffer, propertyId)
                else
                  skipProperty(buffer)
                index += 1
              if buffer.hasRemaining then ParseResult.Fallback(FallbackReason.TrailingBytes)
              else
                val propertyExtractNanos = System.nanoTime() - propertyStarted
                ParseResult.Success(
                  Parsed(
                    ExemplarPropertySnapshot(
                      entryTgi = entryTgi,
                      isCohort = isCohort,
                      parent = parent,
                      properties = builder.result(),
                      entryOrdinal = entryOrdinal
                    ),
                    propertyExtractNanos
                  )
                )
            catch
              case fallback: FastParserFallback =>
                ParseResult.Fallback(fallback.reason)
              case _: ArithmeticException =>
                ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)
              case _: IllegalArgumentException =>
                ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)
              case _: java.nio.BufferUnderflowException =>
                ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)
              case _: java.nio.BufferOverflowException =>
                ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)

  private def parseText(
      bytes: Array[Byte],
      entryTgi: TgiKey,
      isCohort: Boolean,
      entryOrdinal: Int,
      interestingProperties: Set[Int]
  ): ParseResult =
    try
      val propertyStarted = System.nanoTime()
      val text = String(bytes, StandardCharsets.US_ASCII)
      val lines = text.linesIterator
      if !lines.hasNext then ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)
      else
        lines.next()
        val parent =
          if lines.hasNext then parseParentLine(lines.next())
          else None
        parent match
          case None =>
            ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)
          case Some(parentKey) =>
            if lines.hasNext then lines.next() // PropCount line; individual lines are authoritative for the snapshot.
            val builder = Map.newBuilder[Int, DbpfPropertyValue]
            lines.foreach { line =>
              parseTextProperty(line, interestingProperties).foreach { case (propertyId, value) =>
                builder += propertyId -> value
              }
            }
            ParseResult.Success(
              Parsed(
                ExemplarPropertySnapshot(
                  entryTgi = entryTgi,
                  isCohort = isCohort,
                  parent = parentKey,
                  properties = builder.result(),
                  entryOrdinal = entryOrdinal
                ),
                System.nanoTime() - propertyStarted
              )
            )
    catch
      case _: ArithmeticException =>
        ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)
      case _: IllegalArgumentException =>
        ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)
      case _: IndexOutOfBoundsException =>
        ParseResult.Fallback(FallbackReason.MalformedPropertyBytes)

  private def parseParentLine(line: String): Option[TgiKey] =
    val body = bracedBody(line)
    body.flatMap { text =>
      val parts = splitValues(text)
      if parts.size == 3 then
        for
          tid <- parseU32Token(parts(0))
          gid <- parseU32Token(parts(1))
          iid <- parseU32Token(parts(2))
        yield TgiKey(tid, gid, iid)
      else None
    }

  private def parseTextProperty(line: String, interestingProperties: Set[Int]): Option[(Int, DbpfPropertyValue)] =
    val colon = line.indexOf(':')
    if colon <= 0 then None
    else
      parseU32Token(line.substring(0, colon)).flatMap { propertyId =>
        if !interestingProperties.contains(propertyId) then None
        else
          val equals = line.indexOf('=', colon + 1)
          if equals < 0 then None
          else parseTextPropertyValue(line.substring(equals + 1)).map(propertyId -> _)
      }

  private def parseTextPropertyValue(text: String): Option[DbpfPropertyValue] =
    val firstColon = text.indexOf(':')
    if firstColon <= 0 then None
    else
      val secondColon = text.indexOf(':', firstColon + 1)
      if secondColon < 0 then None
      else
        val valueType = text.substring(0, firstColon).trim
        bracedBody(text.substring(secondColon + 1)).map { body =>
          val values = splitValues(body).map(value => formatTextValue(valueType, value))
          if values.size == 1 then DbpfPropertyValue.Single(values.head)
          else DbpfPropertyValue.Multi(values)
        }

  private def formatTextValue(valueType: String, rawValue: String): String =
    val trimmed = rawValue.trim
    valueType match
      case "String" =>
        unquote(trimmed)
      case "Uint8" | "Uint16" | "Uint32" =>
        Hex.u32(parseU32Token(trimmed).getOrElse(throw IllegalArgumentException(s"Invalid unsigned exemplar value $trimmed")))
      case "Sint32" =>
        parseSigned32(trimmed).toString
      case "Sint64" =>
        parseSigned64(trimmed).toString
      case "Float32" =>
        trimmed
      case "Bool" =>
        val value = unquote(trimmed)
        if value.equalsIgnoreCase("true") || value == "1" || value.equalsIgnoreCase("0x01") then "true"
        else "false"
      case _ =>
        throw IllegalArgumentException(s"Unsupported text exemplar value type $valueType")

  private def bracedBody(text: String): Option[String] =
    val start = text.indexOf('{')
    val end = text.lastIndexOf('}')
    Option.when(start >= 0 && end > start)(text.substring(start + 1, end))

  private def splitValues(text: String): Vector[String] =
    val values = Vector.newBuilder[String]
    val current = StringBuilder()
    var quoted = false
    var escaped = false
    text.foreach { char =>
      if escaped then
        current += char
        escaped = false
      else
        char match
          case '\\' if quoted =>
            current += char
            escaped = true
          case '"' =>
            quoted = !quoted
            current += char
          case ',' if !quoted =>
            values += current.result().trim
            current.clear()
          case other =>
            current += other
    }
    val last = current.result().trim
    if last.nonEmpty then values += last
    values.result()

  private def unquote(text: String): String =
    val trimmed = text.trim
    if trimmed.length >= 2 && trimmed.head == '"' && trimmed.last == '"' then
      trimmed.substring(1, trimmed.length - 1).replace("\\\"", "\"")
    else trimmed

  private def parseU32Token(text: String): Option[Int] =
    val trimmed = text.trim
    if trimmed.startsWith("0x") || trimmed.startsWith("0X") then
      val parsed = java.lang.Long.parseUnsignedLong(trimmed.drop(2), 16)
      Option.when((parsed & 0xffffffff00000000L) == 0L)(parsed.toInt)
    else trimmed.toLongOption.filter(value => value >= 0 && value <= 0xffffffffL).map(_.toInt)

  private def parseSigned32(text: String): Int =
    val trimmed = text.trim
    if trimmed.startsWith("0x") || trimmed.startsWith("0X") then
      parseU32Token(trimmed).getOrElse(throw IllegalArgumentException(s"Invalid signed 32-bit exemplar value $text"))
    else
      trimmed.toIntOption.getOrElse(throw IllegalArgumentException(s"Invalid signed 32-bit exemplar value $text"))

  private def parseSigned64(text: String): Long =
    val trimmed = text.trim
    if trimmed.startsWith("0x") || trimmed.startsWith("0X") then
      val parsed = BigInt(trimmed.drop(2), 16)
      val signed =
        if parsed.testBit(63) then parsed - (BigInt(1) << 64)
        else parsed
      if signed.isValidLong then signed.toLong
      else throw IllegalArgumentException(s"Invalid signed 64-bit exemplar value $text")
    else trimmed.toLong

  private def readProperty(buffer: ByteBuffer, propertyId: Int): DbpfPropertyValue =
    val valueType = unsignedShort(buffer.getShort())
    val keyType = unsignedShort(buffer.getShort())
    keyType match
      case KeyTypeSingle =>
        val repeat = buffer.get()
        if repeat != 0 || valueType == TypeString then unsupported()
        DbpfPropertyValue.Single(readSingle(buffer, valueType))
      case KeyTypeMulti =>
        buffer.get()
        val count = buffer.getInt()
        if count < 0 then malformed()
        if valueType == TypeString then DbpfPropertyValue.Single(readAscii(buffer, count))
        else
          ensureRemaining(buffer, Math.multiplyExact(count, valueSize(valueType)))
          DbpfPropertyValue.Multi(Vector.tabulate(count)(_ => readSingle(buffer, valueType)))
      case _ =>
        unsupported()

  private def skipProperty(buffer: ByteBuffer): Unit =
    val valueType = unsignedShort(buffer.getShort())
    val keyType = unsignedShort(buffer.getShort())
    keyType match
      case KeyTypeSingle =>
        val repeat = buffer.get()
        if repeat != 0 || valueType == TypeString then unsupported()
        advance(buffer, valueSize(valueType))
      case KeyTypeMulti =>
        buffer.get()
        val count = buffer.getInt()
        if count < 0 then malformed()
        val bytes =
          if valueType == TypeString then count
          else Math.multiplyExact(count, valueSize(valueType))
        advance(buffer, bytes)
      case _ =>
        unsupported()

  private def readSingle(buffer: ByteBuffer, valueType: Int): String =
    valueType match
      case TypeUint8   => java.lang.Byte.toUnsignedInt(buffer.get()).toString
      case TypeUint16  => java.lang.Short.toUnsignedInt(buffer.getShort()).toString
      case TypeUint32  => Hex.u32(buffer.getInt())
      case TypeSint32  => buffer.getInt().toString
      case TypeSint64  => buffer.getLong().toString
      case TypeFloat32 => buffer.getFloat().toString
      case TypeBool    => (buffer.get() != 0).toString
      case _           => unsupported()

  private def readAscii(buffer: ByteBuffer, byteCount: Int): String =
    ensureRemaining(buffer, byteCount)
    val bytes = new Array[Byte](byteCount)
    buffer.get(bytes)
    String(bytes, StandardCharsets.US_ASCII)

  private def valueSize(valueType: Int): Int =
    valueType match
      case TypeUint8 | TypeBool                   => 1
      case TypeUint16                             => 2
      case TypeUint32 | TypeSint32 | TypeFloat32 => 4
      case TypeSint64                             => 8
      case _                                      => unsupported()

  private def advance(buffer: ByteBuffer, byteCount: Int): Unit =
    ensureRemaining(buffer, byteCount)
    buffer.position(buffer.position() + byteCount)

  private def ensureRemaining(buffer: ByteBuffer, byteCount: Int): Unit =
    if byteCount < 0 || byteCount > buffer.remaining() then malformed()

  private def unsignedShort(value: Short): Int = value & 0xffff

  private def asciiMagic(text: String): Int =
    val bytes = text.getBytes(StandardCharsets.US_ASCII)
    ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN).getInt()

  private def unsupported(): Nothing =
    throw FastParserFallback(FallbackReason.UnsupportedPropertyFormat)

  private def malformed(): Nothing =
    throw FastParserFallback(FallbackReason.MalformedPropertyBytes)

  private final case class FastParserFallback(reason: FallbackReason)
      extends RuntimeException(null, null, false, false)
