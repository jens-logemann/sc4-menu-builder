// Copyright (c) 2014 memo. MIT; see licenses/third-party/scdbpf-MIT.txt.
// Modified for SC4 Menu Builder: compression disabled; decoder replaced.
package io.github.memo33
package scdbpf

import io.github.memo33.passera.unsigned.UInt
import java.nio.ByteBuffer
import DbpfUtil.MagicNumber

/** Provides SC4 framing, decompression and uncompressed passthrough.
  */
object DbpfPackager {

  private def isCompressed(leBuf: ByteBuffer): Boolean = {
    if (leBuf.capacity < 9) {
      false
    } else {
      val sig = leBuf.getShort(4)
      if (sig == MagicNumber.QFS) {
        val fType = leBuf.getInt(0)
        // there is an s3d file in sc1.dat with sig == QFS,
        // but which in fact is not compressed, so this is
        // a non-failproof workaround
        fType != MagicNumber.`3DMD`
      } else {
        false
      }
    }
  }

  private[scdbpf] def isCompressed(header: Array[Byte]): Boolean =
    isCompressed(DbpfUtil.wrapLEBB(header))

  private[scdbpf] def decompressedSize(header: Array[Byte]): Option[UInt] = {
    val buf = DbpfUtil.wrapLEBB(header)
    if (!isCompressed(buf)) {
      None
    } else {
      // decompressed size is stored big endian
      val decompSize =
        (buf.get(6) & 0xff) * 0x10000 +
        (buf.get(7) & 0xff) * 0x100 +
        (buf.get(8) & 0xff)
      Some(UInt(decompSize))
    }
  }

  /** This source fork deliberately leaves data unchanged instead of compressing.
    * Uncompressed DBPF resources remain supported by SC4. Already-compressed
    * data is passed through unchanged, as in the upstream fallback contract.
    */
  def compress(dData: Array[Byte]): Array[Byte] = dData

  /** Decompresses the data. If `cData` is not QFS compressed, `cData` is
    * returned. Otherwise, a new array containing the decompressed data will be
    * created and returned.
    *
    * @throws DbpfDecodeFailedException if QFS compressed data is malformed
    */
  def decompress(cData: Array[Byte]): Array[Byte] = {
    try {
      val decompSize = decompressedSize(cData)
      if (decompSize.isEmpty) {
        cData
      } else {
        val dData = new Array[Byte](decompSize.get.toInt)
        QfsDecompression.decompress(cData, dData)
        dData
      }
    } catch {
      case e: IndexOutOfBoundsException => throw new DbpfDecodeFailedException("malformed compressed data", e)
    }
  }
}
