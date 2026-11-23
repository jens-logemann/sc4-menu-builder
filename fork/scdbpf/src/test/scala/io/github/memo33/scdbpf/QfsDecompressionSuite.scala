package io.github.memo33.scdbpf

import munit.FunSuite

class QfsDecompressionSuite extends FunSuite {
  private def frame(outputSize: Int, commands: Seq[Int]): Array[Byte] =
    (Seq(0, 0, 0, 0, 0x10, 0xFB, outputSize >> 16 & 255,
      outputSize >> 8 & 255, outputSize & 255) ++ commands).map(_.toByte).toArray

  private def decode(expected: Seq[Int], commands: Seq[Int]): Unit = {
    val result = new Array[Byte](expected.size)
    QfsDecompression.decompress(frame(expected.size, commands), result)
    assertEquals(result.toSeq, expected.map(_.toByte))
  }

  private def literals(bytes: Seq[Int]): Seq[Int] = {
    require(bytes.size % 4 == 0)
    bytes.grouped(112).flatMap(block => Seq(0xE0 + block.size / 4 - 1) ++ block).toSeq
  }

  test("literal command boundaries and all stop commands") {
    for (length <- Seq(4, 112); tail <- 0 to 3) {
      val data = (0 until length + tail).map(_ & 255)
      decode(data, literals(data.take(length)) ++ Seq(0xFC + tail) ++ data.drop(length))
    }
    decode(Seq.empty, Seq(0xFC))
  }

  test("all copy families support minimum and maximum offsets, counts and inline literals") {
    for {
      family <- 0 to 2
      distance <- Seq(1, Seq(1024, 16384, 131072)(family))
      count <- Seq(Seq(3, 4, 5)(family), Seq(10, 67, 1028)(family))
      plain <- 0 to 3
    } {
      val seedSize = ((distance + 3) / 4) * 4
      val seed = (0 until seedSize).map(i => (i * 37 + 11) & 255)
      val inline = (0 until plain).map(i => 200 + i)
      val offset = distance - 1
      val control = family match {
        case 0 => Seq(((offset >> 8) << 5) | ((count - 3) << 2) | plain, offset & 255)
        case 1 => Seq(0x80 | (count - 4), (plain << 6) | (offset >> 8), offset & 255)
        case 2 => Seq(0xC0 | ((offset >> 16) << 4) | (((count - 5) >> 8) << 2) | plain,
          offset >> 8 & 255, offset & 255, (count - 5) & 255)
      }
      val expected = scala.collection.mutable.ArrayBuffer.from(seed ++ inline)
      for (_ <- 0 until count) expected += expected(expected.size - distance)
      decode(expected.toSeq, literals(seed) ++ control ++ inline ++ Seq(0xFC))
    }
  }

  test("copy may refer to a literal emitted in the same command") {
    decode(Seq.fill(4)(65), Seq(0x01, 0, 65, 0xFC))
  }

  test("exact-output EOF and padding after a stop retain upstream compatibility") {
    decode(Seq(1, 2, 3, 4), Seq(0xE0, 1, 2, 3, 4))
    decode(Seq(1), Seq(0xFD, 1, 0, 0, 0))
  }

  test("reject truncated control bytes and literals in every command family") {
    val valid = Seq(
      (4, Seq(0x01, 0, 65, 0xFC), 3),
      (5, Seq(0x80, 0x40, 0, 65, 0xFC), 4),
      (6, Seq(0xC1, 0, 0, 0, 65, 0xFC), 5),
      (4, Seq(0xE0, 1, 2, 3, 4, 0xFC), 5),
      (3, Seq(0xFF, 1, 2, 3), 4))
    for ((size, commands, truncateLimit) <- valid; cut <- 0 until truncateLimit) {
      intercept[IndexOutOfBoundsException] {
        QfsDecompression.decompress(frame(size, commands.take(cut)), new Array[Byte](size))
      }
    }
  }

  test("reject references before output, output overruns and early stop") {
    for ((size, commands) <- Seq(
      (3, Seq(0, 0, 0xFC)), (4, Seq(1, 1, 65, 0xFC)),
      (3, Seq(0xE0, 1, 2, 3, 4, 0xFC)), (3, Seq(1, 0, 65, 0xFC)),
      (4, Seq(0xFD, 1)), (1, Seq(0xFF, 1, 2, 3)))) {
      intercept[IndexOutOfBoundsException] {
        QfsDecompression.decompress(frame(size, commands), new Array[Byte](size))
      }
    }
  }

  test("validate SC4 framing and caller output length") {
    val valid = frame(1, Seq(0xFD, 65))
    for (cut <- 0 until 9) {
      intercept[IndexOutOfBoundsException] {
        QfsDecompression.decompress(valid.take(cut), new Array[Byte](1))
      }
    }
    for (position <- Seq(4, 5, 8)) {
      val invalid = valid.clone()
      invalid(position) = (invalid(position) ^ 1).toByte
      intercept[IndexOutOfBoundsException] {
        QfsDecompression.decompress(invalid, new Array[Byte](1))
      }
    }
    intercept[IndexOutOfBoundsException] {
      QfsDecompression.decompress(valid, new Array[Byte](0x1000000))
    }
  }

  test("DbpfPackager wraps malformed QFS and preserves uncompressed data") {
    intercept[DbpfDecodeFailedException] {
      DbpfPackager.decompress(frame(4, Seq(0xFC)))
    }
    val raw = Array[Byte](1, 2, 3)
    assert(DbpfPackager.decompress(raw) eq raw)
    val model = frame(1, Seq(0xFD, 65))
    "3DMD".getBytes(java.nio.charset.StandardCharsets.US_ASCII).copyToArray(model)
    assert(DbpfPackager.decompress(model) eq model)
  }

  test("compression-disabled API returns the original data without invoking a codec") {
    for (data <- Seq(Array.emptyByteArray, Array.fill[Byte](500)(65), frame(1, Seq(0xFD, 65)))) {
      assert(DbpfPackager.compress(data) eq data)
    }
  }
}
