package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.{Hex, ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, ScanDiagnostic}
import io.github.memo33.passera.unsigned.UInt
import io.github.memo33.scdbpf.compat.{Image, RGBA}
import io.github.memo33.scdbpf.{BufferedEntry, DbpfEntry, DbpfFile, DbpfPackager, DbpfProperty, Exemplar, Fsh, LText, RawType, StreamedEntry, Tgi}
import io.github.memo33.scdbpf.compat.strategy.throwExceptions

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.io.RandomAccessFile
import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.Path
import javax.imageio.ImageIO
import scala.collection.mutable
import scala.util.control.NonFatal

final case class DbpfEntryRef(tgi: TgiKey, kind: ResourceKind, label: String)
final case class DbpfIndex(entries: Vector[DbpfEntryRef]):
  def count(kind: ResourceKind): Int = entries.count(_.kind == kind)
  def hasKind(kind: ResourceKind): Boolean = entries.exists(_.kind == kind)

final case class ExemplarPropertySnapshot(
    entryTgi: TgiKey,
    isCohort: Boolean,
    parent: TgiKey,
    properties: Map[Int, DbpfPropertyValue],
    entryOrdinal: Int = 0
):
  def hasProperty(id: Int): Boolean = properties.contains(id)
  def property(id: Int): Option[DbpfPropertyValue] = properties.get(id)

enum DbpfPropertyValue:
  case Single(value: String)
  case Multi(values: Vector[String])

  def display: String =
    this match
      case Single(value)  => value
      case Multi(values)  => values.mkString("[", ", ", "]")

final case class LTextSnapshot(entryTgi: TgiKey, text: String)
final case class ImageResourceSnapshot(
    entryTgi: TgiKey,
    kind: ResourceKind,
    byteSize: Int,
    width: Option[Int],
    height: Option[Int],
    bytes: Array[Byte] = Array.emptyByteArray
)

object DbpfIndexReader:
  private val DbpfHeaderSize = 96
  private val DbpfMagic = 0x46504244
  private val SupportedIndexType = 7
  private val PackageCacheEntryLabel = ""

  def readIndex(path: Path): Either[ScanDiagnostic, DbpfIndex] =
    readIndexProfiled(path).map(_.index)

  def readIndexProfiled(path: Path): Either[ScanDiagnostic, DbpfIndexReadProfile] =
    try
      val readStarted = System.nanoTime()
      val dbpf = DbpfFile.read(path.toFile)
      val dbpfReadNanos = System.nanoTime() - readStarted
      val decodeStarted = System.nanoTime()
      val entries = dbpf.entries.toVector.map { entry =>
        val tgi = entry.tgi
        val key = TgiKey(tgi.tid, tgi.gid, tgi.iid)
        DbpfEntryRef(
          key,
          ResourceKind.fromTgi(key),
          tgi.label
        )
      }
      val directoryDecodeNanos = System.nanoTime() - decodeStarted
      Right(DbpfIndexReadProfile(DbpfIndex(entries), dbpfReadNanos, directoryDecodeNanos, entries.size))
    catch
      case NonFatal(error) =>
        Left(
          ScanDiagnostic(
            Some(path),
            DiagnosticSeverity.Warning,
            s"Could not read DBPF index: ${message(error)}",
            DiagnosticCode.DbpfReadFailed
          )
        )

  def readDirectoryIndex(path: Path): Either[ScanDiagnostic, DbpfIndex] =
    readDirectoryIndexProfiled(path).map(_.index)

  def readDirectoryIndexProfiled(path: Path): Either[ScanDiagnostic, DbpfIndexReadProfile] =
    withDirectDirectory(path, "Could not read direct DBPF directory index") { (_, directory) =>
      val decodeStarted = System.nanoTime()
      val entries =
        directory.entries.map { entry =>
          DbpfEntryRef(
            entry.key,
            ResourceKind.fromTgi(entry.key),
            PackageCacheEntryLabel
          )
        }
      val directoryDecodeNanos = System.nanoTime() - decodeStarted
      DbpfIndexReadProfile(DbpfIndex(entries), directory.dbpfReadNanos, directoryDecodeNanos, entries.size)
    }

  def readExemplarSnapshots(path: Path, interestingProperties: Set[Int]): Either[ScanDiagnostic, Vector[ExemplarPropertySnapshot]] =
    readExemplarSnapshotsProfiled(path, interestingProperties).map(_.snapshots)

  def readExemplarSnapshotsDetailed(path: Path, interestingProperties: Set[Int]): Either[ScanDiagnostic, DbpfResourceSnapshots[ExemplarPropertySnapshot]] =
    readExemplarSnapshotsProfiled(path, interestingProperties).map(profile => DbpfResourceSnapshots(profile.snapshots, profile.failures))

  def readExemplarSnapshotsProfiled(
      path: Path,
      interestingProperties: Set[Int]
  ): Either[ScanDiagnostic, ExemplarSnapshotReadProfile] =
    try
      val readStarted = System.nanoTime()
      val dbpf = DbpfFile.read(path.toFile)
      val dbpfReadNanos = System.nanoTime() - readStarted
      val decodeStarted = System.nanoTime()
      Right(profileExemplarEntries(path, dbpf.entries.toVector, interestingProperties, dbpfReadNanos, decodeStarted))
    catch
      case NonFatal(error) =>
        Left(
          ScanDiagnostic(
            Some(path),
            DiagnosticSeverity.Warning,
            s"Could not decode exemplar/cohort snapshots: ${message(error)}",
            DiagnosticCode.DbpfDecodeFailed
          )
        )

  private[dbpf] def profileExemplarEntries(
      path: Path,
      entries: Vector[DbpfEntry],
      interestingProperties: Set[Int],
      dbpfReadNanos: Long = 0L,
      decodeStarted: Long = System.nanoTime()
  ): ExemplarSnapshotReadProfile =
    val candidates = entries.zipWithIndex.flatMap { case (entry, ordinal) =>
      val key = toKey(entry.tgi)
      ResourceKind.fromTgi(key) match
        case ResourceKind.Exemplar | ResourceKind.Cohort => Some(ExemplarCandidate(entry, key, ordinal))
        case _ => None
    }
    val decoded = decodeExemplars(path, candidates, interestingProperties)
    ExemplarSnapshotReadProfile(
      snapshots = decoded.snapshots,
      dbpfReadNanos = dbpfReadNanos,
      exemplarDecodeNanos = System.nanoTime() - decodeStarted,
      exemplarContentDecodeNanos = decoded.contentDecodeNanos,
      exemplarPropertyExtractNanos = decoded.propertyExtractNanos,
      fastParserSnapshots = decoded.fastParserSnapshots,
      scdbpfFallbackSnapshots = decoded.scdbpfFallbackSnapshots,
      fastParserFallbackReasons = decoded.fastParserFallbackReasons,
      entryCount = entries.size,
      candidateCount = candidates.size,
      failures = decoded.failures
    )

  def readPackageMetadataProfiled(
      path: Path,
      interestingProperties: Set[Int]
  ): Either[ScanDiagnostic, DbpfPackageMetadataReadProfile] =
    readPackageMetadataProfiled(path, path.toFile.length(), interestingProperties)

  def readPackageMetadataProfiled(
      path: Path,
      fileSizeBytes: Long,
      interestingProperties: Set[Int]
  ): Either[ScanDiagnostic, DbpfPackageMetadataReadProfile] =
    try
      val dbpfReadStarted = System.nanoTime()
      val file = path.toFile
      if fileSizeBytes > Int.MaxValue then throw IllegalArgumentException(s"File is too large (larger than 2 GiB): $file")
      val raf = RandomAccessFile(file, "r")
      try
        val directory = readDirectDbpfDirectory(file, fileSizeBytes, raf, dbpfReadStarted)
        val directoryStarted = System.nanoTime()
        val exemplarCandidates = Vector.newBuilder[DirectExemplarCandidate]
        val indexEntries = directory.entries.map { entry =>
          val key = entry.key
          val kind = ResourceKind.fromTgi(key)
          kind match
            case ResourceKind.Exemplar | ResourceKind.Cohort =>
              exemplarCandidates += DirectExemplarCandidate(entry.offset, entry.size, key, entry.ordinal)
            case _ => ()
          DbpfEntryRef(
            key,
            kind,
            DbpfIndexReader.PackageCacheEntryLabel
          )
        }
        val candidates = exemplarCandidates.result()
        val directoryDecodeNanos = System.nanoTime() - directoryStarted

        val exemplarStarted = System.nanoTime()
        val decoded = decodeDirectExemplars(raf, candidates, interestingProperties)
        val exemplarDecodeNanos = System.nanoTime() - exemplarStarted

        Right(
          DbpfPackageMetadataReadProfile(
            index = DbpfIndex(indexEntries),
            snapshots = decoded.snapshots,
            dbpfReadNanos = directory.dbpfReadNanos,
            directoryDecodeNanos = directoryDecodeNanos,
            exemplarDecodeNanos = exemplarDecodeNanos,
            exemplarContentDecodeNanos = decoded.contentDecodeNanos,
            exemplarPropertyExtractNanos = decoded.propertyExtractNanos,
            fastParserSnapshots = decoded.fastParserSnapshots,
            scdbpfFallbackSnapshots = decoded.scdbpfFallbackSnapshots,
            fastParserFallbackReasons = decoded.fastParserFallbackReasons,
            entryCount = directory.entries.size,
            candidateCount = candidates.size,
            failures = decoded.failures
          )
        )
      finally raf.close()
    catch
      case NonFatal(error) =>
        Left(
          ScanDiagnostic(
            Some(path),
            DiagnosticSeverity.Warning,
            s"Could not read DBPF package metadata: ${message(error)}",
            DiagnosticCode.DbpfReadFailed
          )
        )

  private def readDirectDbpfDirectory(path: Path): DirectDbpfDirectory =
    val dbpfReadStarted = System.nanoTime()
    val file = path.toFile
    val fileSizeBytes = file.length()
    if fileSizeBytes > Int.MaxValue then throw IllegalArgumentException(s"File is too large (larger than 2 GiB): $file")
    val raf = RandomAccessFile(file, "r")
    try readDirectDbpfDirectory(file, fileSizeBytes, raf, dbpfReadStarted)
    finally raf.close()

  private def readDirectDbpfDirectory(
      file: java.io.File,
      fileSizeBytes: Long,
      raf: RandomAccessFile,
      started: Long
  ): DirectDbpfDirectory =
    try
      val headerBytes = Array.ofDim[Byte](DbpfHeaderSize)
      raf.readFully(headerBytes)
      val header = ByteBuffer.wrap(headerBytes).order(ByteOrder.LITTLE_ENDIAN)
      val magic = header.getInt()
      if magic != DbpfMagic then throw IllegalArgumentException(s"File is not a DBPF formatted file according to magic number: $file")
      val majorVersion = header.getInt()
      val minorVersion = header.getInt()
      header.position(header.position() + 12)
      header.getInt() // date created
      header.getInt() // date modified
      val indexType = header.getInt()
      val indexEntryCount = header.getInt()
      val indexOffset = header.getInt()
      val indexSize = header.getInt()
      if !((majorVersion == 1 || majorVersion == 0) && minorVersion == 0) then
        throw IllegalArgumentException(s"Unsupported DBPF version ${Integer.toUnsignedLong(majorVersion)}.${Integer.toUnsignedLong(minorVersion)}")
      if indexType != SupportedIndexType then
        throw IllegalArgumentException(s"Unsupported DBPF index type ${Integer.toUnsignedLong(indexType)}")

      val indexOffsetLong = Integer.toUnsignedLong(indexOffset)
      val indexSizeLong = Integer.toUnsignedLong(indexSize)
      if indexSizeLong > Int.MaxValue then throw IllegalArgumentException(s"Unsupported DBPF index size $indexSizeLong")
      if indexOffsetLong + indexSizeLong > fileSizeBytes then throw IllegalArgumentException("DBPF entry index reaches beyond end of file")

      val indexBytes = Array.ofDim[Byte](indexSizeLong.toInt)
      raf.seek(indexOffsetLong)
      raf.readFully(indexBytes)
      val index = ByteBuffer.wrap(indexBytes).order(ByteOrder.LITTLE_ENDIAN)
      val entryCount = Math.min(Integer.toUnsignedLong(indexEntryCount), indexSizeLong / 20L).toInt
      val entries = Vector.newBuilder[DirectDbpfEntry]
      entries.sizeHint(entryCount)
      var ordinal = 0
      while ordinal < entryCount && index.remaining() >= 20 do
        val tid = index.getInt()
        val gid = index.getInt()
        val iid = index.getInt()
        val offset = index.getInt()
        val size = index.getInt()
        val key = TgiKey(tid, gid, iid)
        entries += DirectDbpfEntry(key, offset, size, ordinal)
        ordinal += 1
      DirectDbpfDirectory(entries.result(), System.nanoTime() - started)
    catch
      case error: java.io.EOFException =>
        throw IllegalArgumentException(s"File ended before DBPF header or index could be read: $file", error)

  // Snapshot-only projections for inspection callers; authoritative caches use detailed outcomes.
  def readLTexts(path: Path): Either[ScanDiagnostic, Vector[LTextSnapshot]] =
    readLTextsDetailed(path).map(_.snapshots)

  def readLTexts(path: Path, targetTgis: Set[TgiKey]): Either[ScanDiagnostic, Vector[LTextSnapshot]] =
    readLTextsDetailed(path, targetTgis).map(_.snapshots)

  def readImageResources(path: Path): Either[ScanDiagnostic, Vector[ImageResourceSnapshot]] =
    readImageResourcesDetailed(path).map(_.snapshots)

  def readImageResources(path: Path, targetTgis: Set[TgiKey]): Either[ScanDiagnostic, Vector[ImageResourceSnapshot]] =
    readImageResourcesDetailed(path, targetTgis).map(_.snapshots)

  def readLTextsDetailed(path: Path): Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]] =
    withScdbpfFallback(readLTextsDirect(path, None))(readLTextsWithScdbpf(path, None))

  def readLTextsDetailed(path: Path, targetTgis: Set[TgiKey]): Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]] =
    if targetTgis.isEmpty then Right(DbpfResourceSnapshots(Vector.empty))
    else withScdbpfFallback(readLTextsDirect(path, Some(targetTgis)))(readLTextsWithScdbpf(path, Some(targetTgis)))

  def readImageResourcesDetailed(path: Path): Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]] =
    withScdbpfFallback(readImageResourcesDirect(path, None))(readImageResourcesWithScdbpf(path, None))

  def readImageResourcesDetailed(path: Path, targetTgis: Set[TgiKey]): Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]] =
    if targetTgis.isEmpty then Right(DbpfResourceSnapshots(Vector.empty))
    else withScdbpfFallback(readImageResourcesDirect(path, Some(targetTgis)))(readImageResourcesWithScdbpf(path, Some(targetTgis)))

  def readTextAndImageResources(
      path: Path,
      targetTextTgis: Set[TgiKey],
      targetImageTgis: Set[TgiKey]
  ): Either[ScanDiagnostic, TextAndImageResourceSnapshots] =
    if targetTextTgis.isEmpty && targetImageTgis.isEmpty then Right(TextAndImageResourceSnapshots(Vector.empty, Vector.empty))
    else
      withScdbpfFallback(readTextAndImageResourcesDirect(path, targetTextTgis, targetImageTgis))(
        readTextAndImageResourcesWithScdbpf(path, targetTextTgis, targetImageTgis)
      )

  private def readLTextsWithScdbpf(path: Path, targets: Option[Set[TgiKey]]): Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]] =
    readResourcesWithScdbpf(path, "Could not decode LText snapshots")(
      (key, kind) => targets.forall(_.contains(key)) && kind == ResourceKind.LText
    )(decodeLText)

  private def readImageResourcesWithScdbpf(path: Path, targets: Option[Set[TgiKey]]): Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]] =
    readResourcesWithScdbpf(path, "Could not decode image resource snapshots")(
      (key, kind) => targets.forall(_.contains(key)) && (kind == ResourceKind.PngImage || kind == ResourceKind.FshImage)
    )(decodeImageResource)

  private def readResourcesWithScdbpf[A](path: Path, failureMessage: String)(
      include: (TgiKey, ResourceKind) => Boolean
  )(decode: DbpfEntry => Either[Throwable, A]): Either[ScanDiagnostic, DbpfResourceSnapshots[A]] =
    try
      val dbpf = DbpfFile.read(path.toFile)
      val snapshots = Vector.newBuilder[A]
      val failures = Vector.newBuilder[DbpfResourceReadFailure]
      dbpf.entries.toVector.zipWithIndex.foreach { case (entry, ordinal) =>
        val key = toKey(entry.tgi)
        if include(key, ResourceKind.fromTgi(key)) then
          decodeBufferedResource(entry, key, ordinal, failures)(decode).foreach(snapshots += _)
      }
      Right(DbpfResourceSnapshots(snapshots.result(), failures.result()))
    catch
      case NonFatal(error) =>
        Left(ScanDiagnostic(Some(path), DiagnosticSeverity.Warning, s"$failureMessage: ${message(error)}", DiagnosticCode.DbpfDecodeFailed))

  private def readTextAndImageResourcesWithScdbpf(
      path: Path,
      targetTextTgis: Set[TgiKey],
      targetImageTgis: Set[TgiKey]
  ): Either[ScanDiagnostic, TextAndImageResourceSnapshots] =
    try
      val dbpf = DbpfFile.read(path.toFile)
      val ltexts = Vector.newBuilder[LTextSnapshot]
      val images = Vector.newBuilder[ImageResourceSnapshot]
      val failures = Vector.newBuilder[DbpfResourceReadFailure]
      dbpf.entries.toVector.zipWithIndex.foreach { case (entry, ordinal) =>
        val key = toKey(entry.tgi)
        val kind = ResourceKind.fromTgi(key)
        val textRequested = targetTextTgis.contains(key) && kind == ResourceKind.LText
        val imageRequested = targetImageTgis.contains(key) && (kind == ResourceKind.PngImage || kind == ResourceKind.FshImage)
        if textRequested || imageRequested then
          if textRequested then
            decodeBufferedResource(entry, key, ordinal, failures)(decodeLText).foreach(ltexts += _)
          else
            decodeBufferedResource(entry, key, ordinal, failures)(decodeImageResource).foreach(images += _)
      }
      Right(TextAndImageResourceSnapshots(ltexts.result(), images.result(), failures.result()))
    catch
      case NonFatal(error) =>
        Left(
          ScanDiagnostic(
            Some(path),
            DiagnosticSeverity.Warning,
            s"Could not decode targeted text/image resources: ${message(error)}",
            DiagnosticCode.DbpfDecodeFailed
          )
        )

  private def captureExemplarStage[A](key: TgiKey, ordinal: Int, stage: DbpfResourceReadStage)(read: => A): Either[DbpfResourceReadFailure, A] =
    try Right(read)
    catch case NonFatal(error) => Left(DbpfResourceReadFailure(key, ordinal, stage, message(error)))

  private def decodeExemplar(
      entry: DbpfEntry,
      entryTgi: TgiKey,
      entryOrdinal: Int,
      interestingProperties: Set[Int]
  ): Either[DbpfResourceReadFailure, DecodedExemplar] =
    val contentStarted = System.nanoTime()
    captureExemplarStage(entryTgi, entryOrdinal, DbpfResourceReadStage.BufferedRead) {
      entry.toBufferedEntry.content.asInstanceOf[RawType].unsafeArray
    }.flatMap { raw =>
      captureExemplarStage(entryTgi, entryOrdinal, DbpfResourceReadStage.ResourceDecode) {
        decodeRawExemplar(raw, entryTgi, entryOrdinal, interestingProperties, contentStarted)
      }
    }

  private def readLTextsDirect(path: Path, targets: Option[Set[TgiKey]]): Either[ScanDiagnostic, DbpfResourceSnapshots[LTextSnapshot]] =
    readDirectResources(path, "Could not decode direct LText snapshots")(
      (entry, kind) => targets.forall(_.contains(entry.key)) && kind == ResourceKind.LText
    ) { (entry, bytes) => decodeLText(entry.key, bytes) }

  private def readImageResourcesDirect(path: Path, targets: Option[Set[TgiKey]]): Either[ScanDiagnostic, DbpfResourceSnapshots[ImageResourceSnapshot]] =
    readDirectResources(path, "Could not decode direct image resource snapshots")(
      (entry, kind) => targets.forall(_.contains(entry.key)) && (kind == ResourceKind.PngImage || kind == ResourceKind.FshImage)
    ) { (entry, bytes) => decodeImageResource(entry.key, bytes) }

  private def readTextAndImageResourcesDirect(
      path: Path,
      targetTextTgis: Set[TgiKey],
      targetImageTgis: Set[TgiKey]
  ): Either[ScanDiagnostic, TextAndImageResourceSnapshots] =
    withDirectDirectory(path, "Could not decode direct targeted text/image resources") { (raf, directory) =>
      val candidates =
        directResourceReadOrder(
          directory.entries.filter { entry =>
            val kind = ResourceKind.fromTgi(entry.key)
            (targetTextTgis.contains(entry.key) && kind == ResourceKind.LText) ||
            (targetImageTgis.contains(entry.key) && (kind == ResourceKind.PngImage || kind == ResourceKind.FshImage))
          }
        )
      val ltexts = Vector.newBuilder[(Int, LTextSnapshot)]
      val images = Vector.newBuilder[(Int, ImageResourceSnapshot)]
      val failures = Vector.newBuilder[DbpfResourceReadFailure]
      candidates.foreach { entry =>
        val kind = ResourceKind.fromTgi(entry.key)
        if targetTextTgis.contains(entry.key) && kind == ResourceKind.LText then
          decodeDirectResource(raf, entry, failures)(bytes => decodeLText(entry.key, bytes))
            .foreach(snapshot => ltexts += entry.ordinal -> snapshot)
        else if targetImageTgis.contains(entry.key) && (kind == ResourceKind.PngImage || kind == ResourceKind.FshImage) then
          decodeDirectResource(raf, entry, failures)(bytes => decodeImageResource(entry.key, bytes))
            .foreach(snapshot => images += entry.ordinal -> snapshot)
      }
      TextAndImageResourceSnapshots(
        ltexts.result().sortBy(_._1).map(_._2),
        images.result().sortBy(_._1).map(_._2),
        failures.result().sortBy(_.entryOrdinal)
      )
    }

  private def decodeDirectResource[A](
      raf: RandomAccessFile,
      entry: DirectDbpfEntry,
      failures: mutable.Builder[DbpfResourceReadFailure, Vector[DbpfResourceReadFailure]]
  )(decode: Array[Byte] => Either[Throwable, A]): Option[A] =
    def failed(stage: DbpfResourceReadStage, error: Throwable): Unit =
      failures += DbpfResourceReadFailure(entry.key, entry.ordinal, stage, message(error))
    val payload =
      try Some(readEntryBytes(raf, entry.offset, entry.size))
      catch
        case NonFatal(error) =>
          failed(DbpfResourceReadStage.PayloadRead, error)
          None
    payload.flatMap { original =>
      val bytes =
        try DbpfPackager.decompress(original)
        catch
          case NonFatal(error) =>
            failed(DbpfResourceReadStage.Decompression, error)
            original // Preserve the established raw-byte fallback, with provenance.
      decode(bytes) match
        case Right(value) => Some(value)
        case Left(error) =>
          failed(DbpfResourceReadStage.ResourceDecode, error)
          None
    }

  private def readDirectResources[A](path: Path, failureMessage: String)(
      include: (DirectDbpfEntry, ResourceKind) => Boolean
  )(decode: (DirectDbpfEntry, Array[Byte]) => Either[Throwable, A]): Either[ScanDiagnostic, DbpfResourceSnapshots[A]] =
    withDirectDirectory(path, failureMessage) { (raf, directory) =>
      val candidates = directResourceReadOrder(directory.entries.filter(entry => include(entry, ResourceKind.fromTgi(entry.key))))
      val decoded = Vector.newBuilder[(Int, A)]
      val failures = Vector.newBuilder[DbpfResourceReadFailure]
      candidates.foreach { entry =>
        decodeDirectResource(raf, entry, failures)(bytes => decode(entry, bytes))
          .foreach(value => decoded += entry.ordinal -> value)
      }
      DbpfResourceSnapshots(decoded.result().sortBy(_._1).map(_._2), failures.result().sortBy(_.entryOrdinal))
    }

  private def decodeBufferedResource[A](
      entry: DbpfEntry,
      key: TgiKey,
      ordinal: Int,
      failures: mutable.Builder[DbpfResourceReadFailure, Vector[DbpfResourceReadFailure]]
  )(decode: DbpfEntry => Either[Throwable, A]): Option[A] =
    val buffered =
      try Some(entry.toBufferedEntry)
      catch
        case NonFatal(error) =>
          failures += DbpfResourceReadFailure(key, ordinal, DbpfResourceReadStage.BufferedRead, message(error))
          None
    buffered.flatMap { resource =>
      decode(resource) match
        case Right(value) => Some(value)
        case Left(error) =>
          failures += DbpfResourceReadFailure(key, ordinal, DbpfResourceReadStage.ResourceDecode, message(error))
          None
    }

  private def withDirectDirectory[A](
      path: Path,
      failureMessage: String
  )(
      read: (RandomAccessFile, DirectDbpfDirectory) => A
  ): Either[ScanDiagnostic, A] =
    try
      val file = path.toFile
      val fileSizeBytes = file.length()
      if fileSizeBytes > Int.MaxValue then throw IllegalArgumentException(s"File is too large (larger than 2 GiB): $file")
      val raf = RandomAccessFile(file, "r")
      try
        val directory = readDirectDbpfDirectory(file, fileSizeBytes, raf, System.nanoTime())
        Right(read(raf, directory))
      finally raf.close()
    catch
      case NonFatal(error) =>
        Left(
          ScanDiagnostic(
            Some(path),
            DiagnosticSeverity.Warning,
            s"$failureMessage: ${message(error)}",
            DiagnosticCode.DbpfDecodeFailed
          )
        )

  private def directResourceReadOrder(candidates: Vector[DirectDbpfEntry]): Vector[DirectDbpfEntry] =
    if candidates.sizeCompare(2) < 0 then candidates
    else candidates.sortBy(entry => (Integer.toUnsignedLong(entry.offset), entry.ordinal))

  private def withScdbpfFallback[A](
      direct: => Either[ScanDiagnostic, A]
  )(
      fallback: => Either[ScanDiagnostic, A]
  ): Either[ScanDiagnostic, A] =
    direct match
      case Right(value) => Right(value)
      case Left(_)      => fallback

  private final case class DirectDbpfDirectory(entries: Vector[DirectDbpfEntry], dbpfReadNanos: Long)

  private final case class DirectDbpfEntry(
      key: TgiKey,
      offset: Int,
      size: Int,
      ordinal: Int
  )

  private final case class ExemplarCandidate(entry: DbpfEntry, entryTgi: TgiKey, entryOrdinal: Int)

  private final case class DirectExemplarCandidate(offset: Int, size: Int, entryTgi: TgiKey, entryOrdinal: Int)

  private final case class DecodedExemplars(
      snapshots: Vector[ExemplarPropertySnapshot],
      contentDecodeNanos: Long,
      propertyExtractNanos: Long,
      fastParserSnapshots: Int,
      scdbpfFallbackSnapshots: Int,
      fastParserFallbackReasons: Map[String, Int],
      failures: Vector[DbpfResourceReadFailure]
  )

  private def decodeExemplars(
      path: Path,
      candidates: Vector[ExemplarCandidate],
      interestingProperties: Set[Int]
  ): DecodedExemplars =
    if candidates.isEmpty then emptyDecodedExemplars
    else
      decodeStreamedExemplars(path, candidates, interestingProperties)
        .getOrElse(decodeExemplarsIndividually(candidates, interestingProperties))

  private def decodeDirectExemplars(
      raf: RandomAccessFile,
      candidates: Vector[DirectExemplarCandidate],
      interestingProperties: Set[Int]
  ): DecodedExemplars =
    if candidates.isEmpty then emptyDecodedExemplars
    else
      val snapshots = Vector.newBuilder[ExemplarPropertySnapshot]
      val failures = Vector.newBuilder[DbpfResourceReadFailure]
      var contentDecodeNanos = 0L
      var propertyExtractNanos = 0L
      var fastParserSnapshots = 0
      var scdbpfFallbackSnapshots = 0
      val fastParserFallbackReasons = mutable.Map.empty[String, Int]
      directExemplarReadOrder(candidates).foreach { candidate =>
        decodeDirectExemplar(raf, candidate, interestingProperties).fold(failures += _, decoded => {
          contentDecodeNanos += decoded.contentDecodeNanos
          propertyExtractNanos += decoded.propertyExtractNanos
          if decoded.usedFastParser then fastParserSnapshots += 1
          else
            scdbpfFallbackSnapshots += 1
            addFallbackReason(fastParserFallbackReasons, decoded)
          snapshots += decoded.snapshot
        })
      }
      val orderedSnapshots = snapshots.result().sortBy(_.entryOrdinal)
      DecodedExemplars(
        orderedSnapshots,
        contentDecodeNanos,
        propertyExtractNanos,
        fastParserSnapshots,
        scdbpfFallbackSnapshots,
        fastParserFallbackReasons.toMap,
        failures.result().sortBy(_.entryOrdinal)
      )

  private def directExemplarReadOrder(candidates: Vector[DirectExemplarCandidate]): Vector[DirectExemplarCandidate] =
    if candidates.sizeCompare(2) < 0 then candidates
    else candidates.sortBy(candidate => (Integer.toUnsignedLong(candidate.offset), candidate.entryOrdinal))

  private def emptyDecodedExemplars: DecodedExemplars =
    DecodedExemplars(
      snapshots = Vector.empty,
      contentDecodeNanos = 0L,
      propertyExtractNanos = 0L,
      fastParserSnapshots = 0,
      scdbpfFallbackSnapshots = 0,
      fastParserFallbackReasons = Map.empty,
      failures = Vector.empty
    )

  private def decodeExemplarsIndividually(
      candidates: Vector[ExemplarCandidate],
      interestingProperties: Set[Int]
  ): DecodedExemplars =
    val snapshots = Vector.newBuilder[ExemplarPropertySnapshot]
    val failures = Vector.newBuilder[DbpfResourceReadFailure]
    var contentDecodeNanos = 0L
    var propertyExtractNanos = 0L
    var fastParserSnapshots = 0
    var scdbpfFallbackSnapshots = 0
    val fastParserFallbackReasons = mutable.Map.empty[String, Int]
    candidates.foreach { candidate =>
      decodeExemplar(candidate.entry, candidate.entryTgi, candidate.entryOrdinal, interestingProperties).fold(failures += _, decoded => {
        contentDecodeNanos += decoded.contentDecodeNanos
        propertyExtractNanos += decoded.propertyExtractNanos
        if decoded.usedFastParser then fastParserSnapshots += 1
        else
          scdbpfFallbackSnapshots += 1
          addFallbackReason(fastParserFallbackReasons, decoded)
        snapshots += decoded.snapshot
      })
    }
    DecodedExemplars(
      snapshots.result(),
      contentDecodeNanos,
      propertyExtractNanos,
      fastParserSnapshots,
      scdbpfFallbackSnapshots,
      fastParserFallbackReasons.toMap,
      failures.result()
    )

  private def decodeStreamedExemplars(
      path: Path,
      candidates: Vector[ExemplarCandidate],
      interestingProperties: Set[Int]
  ): Option[DecodedExemplars] =
    val entries = candidates.map(_.entry)
    if !entries.forall(_.isInstanceOf[StreamedEntry]) then None
    else
      val streamed = entries.map(_.asInstanceOf[StreamedEntry])
      val snapshots = Vector.newBuilder[ExemplarPropertySnapshot]
      val failures = Vector.newBuilder[DbpfResourceReadFailure]
      var contentDecodeNanos = 0L
      var propertyExtractNanos = 0L
      var fastParserSnapshots = 0
      var scdbpfFallbackSnapshots = 0
      val fastParserFallbackReasons = mutable.Map.empty[String, Int]
      try
        val raf = RandomAccessFile(path.toFile, "r")
        try
          val dateMatches =
            streamed.isEmpty ||
              {
                val currentDate = readDbpfDateModified(raf)
                streamed.forall(entry => streamedEntryDateModified(entry) == currentDate)
              }
          if !dateMatches then None
          else
            candidates.zip(streamed).foreach { case (candidate, entry) =>
              decodeStreamedExemplar(raf, entry, candidate.entryTgi, candidate.entryOrdinal, interestingProperties).fold(failures += _, decoded => {
                contentDecodeNanos += decoded.contentDecodeNanos
                propertyExtractNanos += decoded.propertyExtractNanos
                if decoded.usedFastParser then fastParserSnapshots += 1
                else
                  scdbpfFallbackSnapshots += 1
                  addFallbackReason(fastParserFallbackReasons, decoded)
                snapshots += decoded.snapshot
              })
            }
            Some(
              DecodedExemplars(
                snapshots.result(),
                contentDecodeNanos,
                propertyExtractNanos,
                fastParserSnapshots,
                scdbpfFallbackSnapshots,
                fastParserFallbackReasons.toMap,
                failures.result()
              )
            )
        finally raf.close()
      catch
        case NonFatal(_) =>
          None

  private def decodeStreamedExemplar(
      raf: RandomAccessFile,
      entry: StreamedEntry,
      entryTgi: TgiKey,
      entryOrdinal: Int,
      interestingProperties: Set[Int]
  ): Either[DbpfResourceReadFailure, DecodedExemplar] =
    decodeExemplarBytes(entryTgi, entryOrdinal, interestingProperties)(readStreamedEntryBytes(raf, entry))

  private def decodeDirectExemplar(
      raf: RandomAccessFile,
      candidate: DirectExemplarCandidate,
      interestingProperties: Set[Int]
  ): Either[DbpfResourceReadFailure, DecodedExemplar] =
    decodeExemplarBytes(candidate.entryTgi, candidate.entryOrdinal, interestingProperties) {
      readEntryBytes(raf, candidate.offset, candidate.size)
    }

  private def decodeExemplarBytes(key: TgiKey, ordinal: Int, properties: Set[Int])(
      read: => Array[Byte]
  ): Either[DbpfResourceReadFailure, DecodedExemplar] =
    val started = System.nanoTime()
    captureExemplarStage(key, ordinal, DbpfResourceReadStage.PayloadRead)(read).flatMap { compressed =>
      captureExemplarStage(key, ordinal, DbpfResourceReadStage.Decompression)(DbpfPackager.decompress(compressed)).flatMap { raw =>
        captureExemplarStage(key, ordinal, DbpfResourceReadStage.ResourceDecode) {
          decodeRawExemplar(raw, key, ordinal, properties, started)
        }
      }
    }

  private def decodeRawExemplar(
      raw: Array[Byte],
      entryTgi: TgiKey,
      entryOrdinal: Int,
      interestingProperties: Set[Int],
      contentStarted: Long
  ): DecodedExemplar =
    val isCohort = ResourceKind.fromTgi(entryTgi) == ResourceKind.Cohort
    val fastParsed =
      try FastExemplarSnapshotParser.parse(raw, entryTgi, isCohort, entryOrdinal, interestingProperties)
      catch case NonFatal(_) => FastExemplarSnapshotParser.ParseResult.Fallback(FastExemplarSnapshotParser.FallbackReason.MalformedPropertyBytes)
    fastParsed match
      case FastExemplarSnapshotParser.ParseResult.Success(parsed) =>
        DecodedExemplar(
          parsed.snapshot,
          System.nanoTime() - contentStarted,
          parsed.propertyExtractNanos,
          usedFastParser = true,
          fastParserFallbackReason = None
        )
      case FastExemplarSnapshotParser.ParseResult.Fallback(reason) =>
        val buffered = BufferedEntry(Tgi(entryTgi.tid, entryTgi.gid, entryTgi.iid), RawType(raw), compressed = false)
        decodeExemplarWithScdbpf(buffered, entryTgi, entryOrdinal, interestingProperties, contentStarted, Some(reason.detailKey))

  private def readStreamedEntryBytes(raf: RandomAccessFile, entry: StreamedEntry): Array[Byte] =
    readEntryBytes(raf, streamedEntryOffset(entry), entry.size.toInt)

  private def readEntryBytes(raf: RandomAccessFile, offset: Int, size: Int): Array[Byte] =
    if size < 0 then throw IllegalArgumentException(s"Unsupported streamed DBPF entry size $size")
    val bytes = Array.ofDim[Byte](size)
    raf.seek(Integer.toUnsignedLong(offset))
    raf.readFully(bytes)
    bytes

  private def streamedEntryOffset(entry: StreamedEntry): Int =
    StreamedEntryOffsetField.getInt(entry)

  private def streamedEntryDateModified(entry: StreamedEntry): Int =
    StreamedEntryDateModifiedField.getInt(entry)

  private def readDbpfDateModified(raf: RandomAccessFile): Int =
    val position = raf.getFilePointer
    try
      raf.seek(28L)
      val b0 = raf.readUnsignedByte()
      val b1 = raf.readUnsignedByte()
      val b2 = raf.readUnsignedByte()
      val b3 = raf.readUnsignedByte()
      b0 | (b1 << 8) | (b2 << 16) | (b3 << 24)
    finally raf.seek(position)

  private lazy val StreamedEntryOffsetField =
    // scdbpf keeps stream offsets package-private; this fast path is fallback-safe if that boundary changes.
    val field = classOf[StreamedEntry].getDeclaredField("io$github$memo33$scdbpf$StreamedEntry$$offset")
    field.setAccessible(true)
    field

  private lazy val StreamedEntryDateModifiedField =
    val field = classOf[StreamedEntry].getDeclaredField("io$github$memo33$scdbpf$StreamedEntry$$dateModified")
    field.setAccessible(true)
    field

  private final case class DecodedExemplar(
      snapshot: ExemplarPropertySnapshot,
      contentDecodeNanos: Long,
      propertyExtractNanos: Long,
      usedFastParser: Boolean,
      fastParserFallbackReason: Option[String]
  )

  private def decodeExemplarWithScdbpf(
      buffered: io.github.memo33.scdbpf.BufferedEntry[?],
      entryTgi: TgiKey,
      entryOrdinal: Int,
      interestingProperties: Set[Int],
      contentStarted: Long,
      fastParserFallbackReason: Option[String]
  ): DecodedExemplar =
    val converted = buffered.convertContentTo(Exemplar)
    val exemplar = converted.content
    val contentDecodeNanos = System.nanoTime() - contentStarted
    val propertyStarted = System.nanoTime()
    val props =
      if interestingProperties.isEmpty then
        exemplar.properties.iterator.map { case (propId, value) =>
          propId.toInt -> propertyValue(value)
        }.toMap
      else
        val builder = Map.newBuilder[Int, DbpfPropertyValue]
        exemplar.properties.iterator.foreach { case (propId, value) =>
          val id = propId.toInt
          if interestingProperties.contains(id) then builder += id -> propertyValue(value)
        }
        builder.result()
    val propertyExtractNanos = System.nanoTime() - propertyStarted

    DecodedExemplar(
      ExemplarPropertySnapshot(
        entryTgi = entryTgi,
        isCohort = exemplar.isCohort,
        parent = toKey(exemplar.parent),
        properties = props,
        entryOrdinal = entryOrdinal
      ),
      contentDecodeNanos,
      propertyExtractNanos,
      usedFastParser = false,
      fastParserFallbackReason = fastParserFallbackReason
    )

  private def addFallbackReason(counts: mutable.Map[String, Int], decoded: DecodedExemplar): Unit =
    decoded.fastParserFallbackReason.foreach { reason =>
      counts.update(reason, counts.getOrElse(reason, 0) + 1)
    }

  private def decodeLText(key: TgiKey, bytes: Array[Byte]): Either[Throwable, LTextSnapshot] =
    try
      val buffered = BufferedEntry(Tgi(key.tid, key.gid, key.iid), RawType(bytes), compressed = false).convertContentTo(LText)
      Right(LTextSnapshot(key, buffered.content.text))
    catch case NonFatal(error) => Left(error)

  private def decodeLText(entry: DbpfEntry): Either[Throwable, LTextSnapshot] =
    try
      val buffered = entry.toBufferedEntry.convertContentTo(LText)
      Right(LTextSnapshot(toKey(entry.tgi), buffered.content.text))
    catch case NonFatal(error) => Left(error)

  private def decodeImageResource(entry: DbpfEntry): Either[Throwable, ImageResourceSnapshot] =
    try
      val buffered = entry.toBufferedEntry
      val raw = buffered.content.asInstanceOf[RawType]
      val bytes = raw.unsafeArray
      val key = toKey(entry.tgi)
      decodeImageResource(key, bytes)
    catch case NonFatal(error) => Left(error)

  private def decodeImageResource(key: TgiKey, bytes: Array[Byte]): Either[Throwable, ImageResourceSnapshot] =
    try
      val kind = ResourceKind.fromTgi(key)
      val decoded =
        if kind == ResourceKind.FshImage then
          val buffered = BufferedEntry(Tgi(key.tid, key.gid, key.iid), RawType(bytes), compressed = false)
          decodeFshImage(buffered.convertContentTo(Fsh).content)
        else None
      val dimensions =
        decoded.map(image => image.getWidth -> image.getHeight)
          .orElse(if kind == ResourceKind.PngImage then PngDimensions.read(bytes) else None)
      val displayBytes =
        decoded.flatMap(bufferedImageBytes).getOrElse(bytes)

      Right(
        ImageResourceSnapshot(
          entryTgi = key,
          kind = kind,
          byteSize = bytes.length,
          width = dimensions.map(_._1),
          height = dimensions.map(_._2),
          bytes = displayBytes
        )
      )
    catch case NonFatal(error) => Left(error)

  private def decodeFshImage(fsh: Fsh): Option[BufferedImage] =
    try Some(toBufferedImage(fsh.image))
    catch case NonFatal(_) => None

  private def toBufferedImage(image: Image[RGBA]): BufferedImage =
    val buffered = BufferedImage(image.width, image.height, BufferedImage.TYPE_INT_ARGB)
    var y = 0
    while y < image.height do
      var x = 0
      while x < image.width do
        val rgba = image.apply(x, y)
        val argb =
          ((rgba.alpha & 0xff) << 24) |
            ((rgba.red & 0xff) << 16) |
            ((rgba.green & 0xff) << 8) |
            (rgba.blue & 0xff)
        buffered.setRGB(x, y, argb)
        x += 1
      y += 1
    buffered

  private def bufferedImageBytes(image: BufferedImage): Option[Array[Byte]] =
    try
      val output = ByteArrayOutputStream()
      try
        if ImageIO.write(image, "png", output) then Some(output.toByteArray)
        else None
      finally output.close()
    catch case NonFatal(_) => None

  private def propertyValue(value: DbpfProperty.PropertyList[?]): DbpfPropertyValue =
    value match
      case single: DbpfProperty.Single[?] =>
        DbpfPropertyValue.Single(formatPropertyAtom(single.value))
      case multi: DbpfProperty.Multi[?] =>
        DbpfPropertyValue.Multi(multi.values.toVector.map(formatPropertyAtom))

  private def formatPropertyAtom(value: Any): String =
    value match
      case uint: UInt => Hex.u32(uint.toInt)
      case other      => String.valueOf(other)

  private def toKey(tgi: io.github.memo33.scdbpf.Tgi): TgiKey =
    TgiKey(tgi.tid, tgi.gid, tgi.iid)

  private def message(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
