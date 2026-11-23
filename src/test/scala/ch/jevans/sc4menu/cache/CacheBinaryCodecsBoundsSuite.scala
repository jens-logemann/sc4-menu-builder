package ch.jevans.sc4menu.cache

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, DataInputStream, DataOutputStream, EOFException, InputStream}
import java.nio.file.Files

class CacheBinaryCodecsBoundsSuite extends munit.FunSuite:
  test("truncated byte declarations do not allocate their declared size") {
    val prefix = ByteArrayOutputStream()
    DataOutputStream(prefix).writeInt(8 * 1024 * 1024)
    var largestReadBuffer = 0
    val source = new InputStream:
      private val header = ByteArrayInputStream(prefix.toByteArray)
      override def read(): Int = header.read()
      override def read(bytes: Array[Byte], offset: Int, length: Int): Int =
        largestReadBuffer = math.max(largestReadBuffer, bytes.length)
        header.read(bytes, offset, length)
      override def available(): Int = 0
    intercept[EOFException](CacheBinaryCodecs.readBytes(DataInputStream(source)))
    assert(largestReadBuffer <= 64 * 1024, s"Untrusted size allocated $largestReadBuffer bytes")
  }

  test("valid multi-megabyte values remain readable when available is zero") {
    val value = Array.tabulate[Byte](2 * 1024 * 1024)(i => (i % 251).toByte)
    val encoded = ByteArrayOutputStream()
    CacheBinaryCodecs.writeBytes(DataOutputStream(encoded), value)
    val source = new ByteArrayInputStream(encoded.toByteArray):
      override def available(): Int = 0
    assert(CacheBinaryCodecs.readBytes(DataInputStream(source)).sameElements(value))
  }

  test("measured sections reject maximum byte and element declarations before reading payload") {
    val encoded = ByteArrayOutputStream()
    DataOutputStream(encoded).writeInt(Int.MaxValue)
    intercept[EOFException](CacheBinaryCodecs.readBytes(CacheBinaryCodecs.payloadInput(encoded.toByteArray)))
    intercept[EOFException](CacheBinaryCodecs.readCount(CacheBinaryCodecs.payloadInput(encoded.toByteArray), "occurrences", 9))
  }

  test("element byte budgets do not overflow signed integer arithmetic") {
    val encoded = ByteArrayOutputStream()
    DataOutputStream(encoded).writeInt(1 << 30)
    // Multiplying this count by four in Int arithmetic produces zero.
    intercept[EOFException](CacheBinaryCodecs.readCount(CacheBinaryCodecs.payloadInput(encoded.toByteArray), "integers", 4))
  }

  test("file budget tracks decoder reads and skips above buffering") {
    val path = Files.createTempFile("sc4-cache-budget", ".bin")
    try
      Files.write(path, Array.tabulate[Byte](10000)(_.toByte))
      val input = CacheBinaryCodecs.openFile(path, 1024)
      try
        assertEquals(CacheBinaryCodecs.remainingBytes(input), 10000L)
        input.readInt()
        assertEquals(CacheBinaryCodecs.remainingBytes(input), 9996L)
        input.skipNBytes(5000)
        assertEquals(CacheBinaryCodecs.remainingBytes(input), 4996L)
        intercept[EOFException](CacheBinaryCodecs.requireRemaining(input, 4997, "payload"))
        assertEquals(input.readNBytes(4996).length, 4996)
        assertEquals(CacheBinaryCodecs.remainingBytes(input), 0L)
      finally input.close()
    finally Files.deleteIfExists(path)
  }
