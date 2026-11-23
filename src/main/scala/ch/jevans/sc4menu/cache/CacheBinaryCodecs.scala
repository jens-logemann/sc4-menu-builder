package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.{DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, ScanDiagnostic}

import java.io.{BufferedInputStream, ByteArrayInputStream, DataInputStream, DataOutputStream, EOFException, IOException, InputStream}
import java.nio.channels.Channels
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest

private[cache] object CacheBinaryCodecs:
  // The budget counts bytes delivered to the decoder, above any buffering. Unlike
  // available(), it describes the complete remaining file or in-memory section.
  private final class RemainingInput(source: InputStream, size: Long) extends InputStream:
    var remaining: Long = size
    override def read(): Int =
      if remaining == 0 then -1
      else
        val value = source.read()
        if value >= 0 then remaining -= 1
        value
    override def read(bytes: Array[Byte], offset: Int, length: Int): Int =
      if length == 0 then 0
      else if remaining == 0 then -1
      else
        val count = source.read(bytes, offset, math.min(length.toLong, remaining).toInt)
        if count > 0 then remaining -= count
        count
    override def skip(count: Long): Long =
      val skipped = source.skip(math.min(math.max(0L, count), remaining))
      remaining -= skipped
      skipped
    override def close(): Unit = source.close()

  private final class SizedDataInput(val budget: RemainingInput) extends DataInputStream(budget)

  def openFile(path: Path, bufferSize: Int): DataInputStream =
    val channel = Files.newByteChannel(path)
    try
      SizedDataInput(RemainingInput(BufferedInputStream(Channels.newInputStream(channel), bufferSize), channel.size()))
    catch
      case error: Throwable =>
        channel.close()
        throw error

  def payloadInput(bytes: Array[Byte]): DataInputStream =
    SizedDataInput(RemainingInput(ByteArrayInputStream(bytes), bytes.length.toLong))

  def remainingBytes(input: DataInputStream): Long =
    input match
      case sized: SizedDataInput => sized.budget.remaining
      case _ => throw IOException("Binary cache section has no measured remaining size")

  def requireRemaining(input: DataInputStream, size: Long, label: String): Unit =
    if size < 0 then throw IOException(s"Negative $label in binary cache: $size")
    input match
      case sized: SizedDataInput if size > sized.budget.remaining =>
        throw EOFException(s"$label in binary cache requires $size bytes, only ${sized.budget.remaining} remain")
      case _ => ()

  def readCount(input: DataInputStream, label: String, minimumElementBytes: Int): Int =
    require(minimumElementBytes > 0)
    val count = readNonNegativeInt(input, label)
    requireRemaining(input, count.toLong * minimumElementBytes, label)
    count

  def readTgi(input: DataInputStream): TgiKey =
    TgiKey(input.readInt(), input.readInt(), input.readInt())

  def writeTgi(output: DataOutputStream, tgi: TgiKey): Unit =
    output.writeInt(tgi.tid)
    output.writeInt(tgi.gid)
    output.writeInt(tgi.iid)

  def readString(input: DataInputStream): String =
    String(readBytes(input), StandardCharsets.UTF_8)

  def writeString(output: DataOutputStream, value: String): Unit =
    writeBytes(output, value.getBytes(StandardCharsets.UTF_8))

  def readOptionalString(input: DataInputStream): Option[String] =
    Option.when(input.readBoolean())(readString(input))

  def writeOptionalString(output: DataOutputStream, value: Option[String]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(writeString(output, _))

  def readBytes(input: DataInputStream): Array[Byte] =
    val size = readNonNegativeInt(input, "byte-array size")
    readSizedBytes(input, size)

  def readSizedBytes(input: DataInputStream, size: Int): Array[Byte] =
    requireRemaining(input, size.toLong, "byte-array size")
    // Unknown-length callers may wrap arbitrary streams whose available() is zero
    // or a lower bound. readNBytes grows from bytes actually read, not the header.
    val bytes = input match
      case _: SizedDataInput =>
        val result = Array.ofDim[Byte](size)
        input.readFully(result)
        result
      case _ => input.readNBytes(size)
    if bytes.length != size then throw EOFException(s"Truncated binary cache bytes: expected $size, read ${bytes.length}")
    bytes

  def writeBytes(output: DataOutputStream, bytes: Array[Byte]): Unit =
    output.writeInt(bytes.length)
    output.write(bytes)

  def readDiagnostic(input: DataInputStream): ScanDiagnostic =
    ScanDiagnostic(
      path = readOptionalString(input).map(Path.of(_)),
      severity = DiagnosticSeverity.valueOf(input.readUTF()),
      message = readString(input),
      code = DiagnosticCode.valueOf(input.readUTF())
    )

  def writeDiagnostic(output: DataOutputStream, diagnostic: ScanDiagnostic): Unit =
    writeOptionalString(output, diagnostic.path.map(_.toString))
    output.writeUTF(diagnostic.severity.toString)
    writeString(output, diagnostic.message)
    output.writeUTF(diagnostic.code.toString)

  def readDiagnostics(input: DataInputStream): Vector[ScanDiagnostic] =
    val count = readCount(input, "diagnostic count", 9)
    Iterator.fill(count)(readDiagnostic(input)).toVector

  def writeDiagnostics(output: DataOutputStream, diagnostics: Vector[ScanDiagnostic]): Unit =
    output.writeInt(diagnostics.size)
    diagnostics.foreach(writeDiagnostic(output, _))

  def readSnapshot(input: DataInputStream): ExemplarPropertySnapshot =
    val entryTgi = readTgi(input)
    val entryOrdinal = input.readInt()
    val isCohort = input.readBoolean()
    val parent = readTgi(input)
    val propertyCount = readCount(input, s"property count for ${entryTgi.display}", 9)
    val properties =
      (0 until propertyCount).iterator.map { _ =>
        val propertyId = input.readInt()
        propertyId -> readPropertyValue(input)
      }.toMap
    ExemplarPropertySnapshot(entryTgi, isCohort, parent, properties, entryOrdinal)

  def writeSnapshot(output: DataOutputStream, snapshot: ExemplarPropertySnapshot): Unit =
    writeTgi(output, snapshot.entryTgi)
    output.writeInt(snapshot.entryOrdinal)
    output.writeBoolean(snapshot.isCohort)
    writeTgi(output, snapshot.parent)
    val properties = snapshot.properties.toVector.sortBy(_._1)
    output.writeInt(properties.size)
    properties.foreach { case (propertyId, value) =>
      output.writeInt(propertyId)
      writePropertyValue(output, value)
    }

  def readPropertyValue(input: DataInputStream): DbpfPropertyValue =
    input.readByte() match
      case 0 => DbpfPropertyValue.Single(readString(input))
      case 1 =>
        val size = readCount(input, "multi-property value count", 4)
        DbpfPropertyValue.Multi((0 until size).iterator.map(_ => readString(input)).toVector)
      case other => throw IOException(s"Unknown property cache value kind: $other")

  def writePropertyValue(output: DataOutputStream, value: DbpfPropertyValue): Unit =
    value match
      case DbpfPropertyValue.Single(atom) =>
        output.writeByte(0)
        writeString(output, atom)
      case DbpfPropertyValue.Multi(values) =>
        output.writeByte(1)
        output.writeInt(values.size)
        values.foreach(writeString(output, _))

  def readNonNegativeInt(input: DataInputStream, label: String): Int =
    val value = input.readInt()
    if value < 0 then throw IOException(s"Negative $label in binary cache: $value")
    value

  def updateDigest(md: MessageDigest, value: String): Unit =
    md.update(value.getBytes(StandardCharsets.UTF_8))
    md.update(0.toByte)
