package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.{ExemplarPropertySnapshot, ImageResourceSnapshot, LTextSnapshot}
import ch.jevans.sc4menu.menu.DisplayResourceSelection
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.PluginFile

import java.io.{DataInputStream, DataOutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.security.MessageDigest
import scala.util.control.NonFatal

final class EntryDisplayResourceStore(
    files: Vector[PluginFile],
    val cacheRoot: Path = EntryDisplayResourceStore.DefaultRoot
):
  def obsoletePaths: Vector[Path] =
    EntryDisplayResourceStore.obsoletePathsFor(cacheRoot)

  private val filesByPath: Map[Path, PluginFile] =
    files.map(file => normalized(file.path) -> file).toMap
  private val keysByPath: Map[Path, String] =
    filesByPath.keysIterator.map(path => path -> EntryDisplayResourceStore.cacheKey(path)).toMap
  private lazy val session =
    ShardedCacheStore.open(
      cacheRoot,
      EntryDisplayResourceStore.Magic,
      EntryDisplayResourceStore.Version,
      keysByPath.values,
      EntryDisplayResourceStore.Codec,
      progressLabel = "Loading entry display resource cache",
      loadMode = ShardedCacheLoadMode.Lazy,
      shardPrefixLength = EntryDisplayResourceStore.ShardPrefixLength
    )

  def cachedLTexts(path: Path, targetTgis: Set[TgiKey]): Option[Vector[LTextSnapshot]] =
    knownLTexts(path, targetTgis)
      .filter(_.missingTgis.isEmpty)
      .map(_.snapshots)

  def knownLTexts(path: Path, targetTgis: Set[TgiKey]): Option[EntryDisplayResourceStore.KnownLTexts] =
    if targetTgis.isEmpty then Some(EntryDisplayResourceStore.KnownLTexts(Vector.empty, Set.empty))
    else
      freshRecord(path).map { record =>
        record.allLtexts match
          case Some(allLtexts) =>
            val byTgi = DisplayResourceSelection.firstTextByTgi(allLtexts)
            EntryDisplayResourceStore.KnownLTexts(
              snapshots = targetTgis.toVector.flatMap(tgi => byTgi.get(tgi).map(LTextSnapshot(tgi, _))),
              missingTgis = Set.empty
            )
          case None =>
            val knownTgis = targetTgis.filter(record.ltexts.contains)
            EntryDisplayResourceStore.KnownLTexts(
              snapshots = targetTgis.toVector.flatMap(tgi => record.ltexts.get(tgi).flatten.map(LTextSnapshot(tgi, _))),
              missingTgis = targetTgis.diff(knownTgis)
            )
      }

  def putLTexts(path: Path, targetTgis: Set[TgiKey], snapshots: Vector[LTextSnapshot]): Unit =
    if targetTgis.nonEmpty then
      updateRecord(path) { record =>
        val byTgi = DisplayResourceSelection.firstTextByTgi(snapshots)
        record.copy(ltexts = record.ltexts ++ targetTgis.map(tgi => tgi -> byTgi.get(tgi)))
      }

  def cachedAllLTexts(path: Path): Option[Vector[LTextSnapshot]] =
    freshRecord(path).flatMap(_.allLtexts)

  def putAllLTexts(path: Path, snapshots: Vector[LTextSnapshot]): Unit =
    updateRecord(path)(_.copy(allLtexts = Some(snapshots)))

  def cachedImages(path: Path, targetTgis: Set[TgiKey]): Option[Vector[ImageResourceSnapshot]] =
    knownImages(path, targetTgis)
      .filter(_.missingTgis.isEmpty)
      .map(_.snapshots)

  def knownImages(path: Path, targetTgis: Set[TgiKey]): Option[EntryDisplayResourceStore.KnownImages] =
    if targetTgis.isEmpty then Some(EntryDisplayResourceStore.KnownImages(Vector.empty, Set.empty))
    else
      freshRecord(path).map { record =>
        val knownTgis = targetTgis.filter(record.images.contains)
        EntryDisplayResourceStore.KnownImages(
          snapshots = targetTgis.toVector.flatMap(tgi => record.images.get(tgi).flatten),
          missingTgis = targetTgis.diff(knownTgis)
        )
      }

  def putImages(path: Path, targetTgis: Set[TgiKey], snapshots: Vector[ImageResourceSnapshot]): Unit =
    if targetTgis.nonEmpty then
      updateRecord(path) { record =>
        val byTgi = snapshots.map(snapshot => snapshot.entryTgi -> snapshot).toMap
        record.copy(images = record.images ++ targetTgis.map(tgi => tgi -> byTgi.get(tgi)))
      }

  def cachedExemplars(path: Path): Option[Vector[ExemplarPropertySnapshot]] =
    freshRecord(path).flatMap(_.exemplars)

  def putExemplars(path: Path, snapshots: Vector[ExemplarPropertySnapshot]): Unit =
    updateRecord(path)(_.copy(exemplars = Some(snapshots)))

  def flush(): Boolean =
    try session.flush()
    catch case NonFatal(_) => false

  def clear(): Unit =
    ShardedCacheStore.deleteTree(cacheRoot)

  private def freshRecord(path: Path): Option[EntryDisplayResourceStore.Record] =
    val normalizedPath = normalized(path)
    for
      file <- filesByPath.get(normalizedPath)
      key <- keysByPath.get(normalizedPath)
      record <- session.get(key)
      if record.isFreshFor(file)
    yield record

  private def updateRecord(path: Path)(update: EntryDisplayResourceStore.Record => EntryDisplayResourceStore.Record): Unit =
    val normalizedPath = normalized(path)
    for
      file <- filesByPath.get(normalizedPath)
      key <- keysByPath.get(normalizedPath)
    do
      val base =
        session
          .get(key)
          .filter(_.isFreshFor(file))
          .getOrElse(EntryDisplayResourceStore.Record.forFile(file))
      session.put(key, update(base))

  private def normalized(path: Path): Path =
    path.toAbsolutePath.normalize()

object EntryDisplayResourceStore:
  val Magic = "SC4MB_ENTRY_DISPLAY_RESOURCES"
  val Version = 6
  val ShardPrefixLength = 3
  val DefaultRoot: Path = AppPaths.cacheDirectory.resolve("entry-display-resources-v3")
  private val ObsoleteRoots: Vector[Path] =
    Vector(
      AppPaths.cacheDirectory.resolve("entry-display-resources-v2"),
      AppPaths.cacheDirectory.resolve("entry-display-resources-v1"),
      AppPaths.cacheDirectory.resolve("entry-display-resource-locations-v1")
    )

  private def obsoletePathsFor(cacheRoot: Path): Vector[Path] =
    if cacheRoot.getFileName != null && cacheRoot.getFileName.toString == DefaultRoot.getFileName.toString then
      ObsoleteRoots.map(path => cacheRoot.resolveSibling(path.getFileName))
    else Vector.empty

  final case class KnownLTexts(snapshots: Vector[LTextSnapshot], missingTgis: Set[TgiKey])
  final case class KnownImages(snapshots: Vector[ImageResourceSnapshot], missingTgis: Set[TgiKey])

  private[cache] final case class Record(
      absolutePath: String,
      relativePath: String,
      sizeBytes: Long,
      modifiedMillis: Long,
      ltexts: Map[TgiKey, Option[String]],
      images: Map[TgiKey, Option[ImageResourceSnapshot]],
      allLtexts: Option[Vector[LTextSnapshot]],
      exemplars: Option[Vector[ExemplarPropertySnapshot]]
  ):
    def isFreshFor(file: PluginFile): Boolean =
      absolutePath == file.path.toAbsolutePath.normalize().toString &&
        relativePath == file.relativePath.toString &&
        sizeBytes == file.sizeBytes &&
        modifiedMillis == file.modifiedMillis

  private[cache] object Record:
    def forFile(file: PluginFile): Record =
      Record(
        absolutePath = file.path.toAbsolutePath.normalize().toString,
        relativePath = file.relativePath.toString,
        sizeBytes = file.sizeBytes,
        modifiedMillis = file.modifiedMillis,
        ltexts = Map.empty,
        images = Map.empty,
        allLtexts = None,
        exemplars = None
      )

  private[cache] object Codec extends ShardedCacheCodec[Record]:
    override def read(input: DataInputStream): Record =
      Record(
        absolutePath = readString(input),
        relativePath = readString(input),
        sizeBytes = input.readLong(),
        modifiedMillis = input.readLong(),
        ltexts = readOptionalTextMap(input),
        images = readOptionalImageMap(input),
        allLtexts = readOptionalLTextSnapshots(input),
        exemplars = readOptionalSnapshots(input)
      )

    override def write(output: DataOutputStream, record: Record): Unit =
      writeString(output, record.absolutePath)
      writeString(output, record.relativePath)
      output.writeLong(record.sizeBytes)
      output.writeLong(record.modifiedMillis)
      writeOptionalTextMap(output, record.ltexts)
      writeOptionalImageMap(output, record.images)
      writeOptionalLTextSnapshots(output, record.allLtexts)
      writeOptionalSnapshots(output, record.exemplars)

  def cacheKey(path: Path): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheSemanticVersions.updateDigest(md, "entry-display-resources", CacheSemanticVersions.EntryDisplayResourceDependencies)
    md.update(path.toAbsolutePath.normalize().toString.getBytes(StandardCharsets.UTF_8))
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private def readOptionalTextMap(input: DataInputStream): Map[TgiKey, Option[String]] =
    val count = readNonNegativeInt(input, "text count")
    (0 until count).map { _ =>
      val tgi = readTgi(input)
      val value = Option.when(input.readBoolean())(readString(input))
      tgi -> value
    }.toMap

  private def writeOptionalTextMap(output: DataOutputStream, values: Map[TgiKey, Option[String]]): Unit =
    val ordered = values.toVector.sortBy(_._1.display)
    output.writeInt(ordered.size)
    ordered.foreach { case (tgi, value) =>
      writeTgi(output, tgi)
      output.writeBoolean(value.nonEmpty)
      value.foreach(writeString(output, _))
    }

  private def readOptionalImageMap(input: DataInputStream): Map[TgiKey, Option[ImageResourceSnapshot]] =
    val count = readNonNegativeInt(input, "image count")
    (0 until count).map { _ =>
      val tgi = readTgi(input)
      val value = Option.when(input.readBoolean())(readImage(input))
      tgi -> value
    }.toMap

  private def writeOptionalImageMap(output: DataOutputStream, values: Map[TgiKey, Option[ImageResourceSnapshot]]): Unit =
    val ordered = values.toVector.sortBy(_._1.display)
    output.writeInt(ordered.size)
    ordered.foreach { case (tgi, value) =>
      writeTgi(output, tgi)
      output.writeBoolean(value.nonEmpty)
      value.foreach(writeImage(output, _))
    }

  private def readOptionalLTextSnapshots(input: DataInputStream): Option[Vector[LTextSnapshot]] =
    Option.when(input.readBoolean()) {
      val count = readNonNegativeInt(input, "full LTEXT snapshot count")
      (0 until count).map { _ =>
        LTextSnapshot(readTgi(input), readString(input))
      }.toVector
    }

  private def writeOptionalLTextSnapshots(output: DataOutputStream, snapshots: Option[Vector[LTextSnapshot]]): Unit =
    output.writeBoolean(snapshots.isDefined)
    snapshots.foreach { values =>
      output.writeInt(values.size)
      values.foreach { snapshot =>
        writeTgi(output, snapshot.entryTgi)
        writeString(output, snapshot.text)
      }
    }

  private def readImage(input: DataInputStream): ImageResourceSnapshot =
    ImageResourceSnapshot(
      entryTgi = readTgi(input),
      kind = ResourceKind.valueOf(input.readUTF()),
      byteSize = input.readInt(),
      width = readOptionalInt(input),
      height = readOptionalInt(input),
      bytes = readBytes(input)
    )

  private def writeImage(output: DataOutputStream, image: ImageResourceSnapshot): Unit =
    writeTgi(output, image.entryTgi)
    output.writeUTF(image.kind.toString)
    output.writeInt(image.byteSize)
    writeOptionalInt(output, image.width)
    writeOptionalInt(output, image.height)
    writeBytes(output, image.bytes)

  private def readOptionalSnapshots(input: DataInputStream): Option[Vector[ExemplarPropertySnapshot]] =
    Option.when(input.readBoolean()) {
      val count = readNonNegativeInt(input, "snapshot count")
      (0 until count).map(_ => CacheBinaryCodecs.readSnapshot(input)).toVector
    }

  private def writeOptionalSnapshots(output: DataOutputStream, snapshots: Option[Vector[ExemplarPropertySnapshot]]): Unit =
    output.writeBoolean(snapshots.isDefined)
    snapshots.foreach { values =>
      output.writeInt(values.size)
      values.foreach(CacheBinaryCodecs.writeSnapshot(output, _))
    }

  private def readTgi(input: DataInputStream): TgiKey =
    TgiKey(input.readInt(), input.readInt(), input.readInt())

  private def writeTgi(output: DataOutputStream, tgi: TgiKey): Unit =
    output.writeInt(tgi.tid)
    output.writeInt(tgi.gid)
    output.writeInt(tgi.iid)

  private def readOptionalInt(input: DataInputStream): Option[Int] =
    Option.when(input.readBoolean())(input.readInt())

  private def writeOptionalInt(output: DataOutputStream, value: Option[Int]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(output.writeInt)

  private def readString(input: DataInputStream): String =
    String(readBytes(input), StandardCharsets.UTF_8)

  private def writeString(output: DataOutputStream, value: String): Unit =
    writeBytes(output, value.getBytes(StandardCharsets.UTF_8))

  private def readBytes(input: DataInputStream): Array[Byte] =
    val size = readNonNegativeInt(input, "byte-array size")
    val bytes = Array.ofDim[Byte](size)
    input.readFully(bytes)
    bytes

  private def writeBytes(output: DataOutputStream, bytes: Array[Byte]): Unit =
    output.writeInt(bytes.length)
    output.write(bytes)

  private def readNonNegativeInt(input: DataInputStream, label: String): Int =
    val value = input.readInt()
    if value < 0 then throw java.io.IOException(s"Negative $label in entry display resource cache: $value")
    value
