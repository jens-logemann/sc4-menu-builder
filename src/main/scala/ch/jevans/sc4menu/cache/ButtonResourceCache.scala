package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.DbpfReadCompleteness
import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, ImageResourceSnapshot}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolver,
  ButtonIconResourcePayload,
  ButtonResourceResolver,
  ButtonTextResourcePayload,
  SubmenuPackageFacts
}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, PluginFile, ScanDiagnostic}

import java.io.{DataInputStream, DataOutputStream, IOException}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.util.control.NonFatal

enum ButtonResourceCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt

final case class ButtonResourceCachePayload(
    text: ButtonTextResourcePayload,
    icons: ButtonIconResourcePayload
)

final case class ButtonResourceCacheLoad(
    status: ButtonResourceCacheStatus,
    payload: Option[ButtonResourceCachePayload],
    message: Option[String]
):
  def isHit: Boolean = status == ButtonResourceCacheStatus.Hit

final class ButtonResourceCache(val cachePath: Path = ButtonResourceCache.DefaultPath):
  def load(facts: Vector[SubmenuPackageFacts], packages: Vector[DbpfPackageIndex]): ButtonResourceCacheLoad =
    if !Files.exists(cachePath) then ButtonResourceCacheLoad(ButtonResourceCacheStatus.Missing, None, None)
    else
      val expectedFingerprint = ButtonResourceCache.fingerprint(facts, packages)
      try
        var input: DataInputStream = null
        try
          input = new DataInputStream(Files.newInputStream(cachePath))
          val magic = input.readUTF()
          val version = input.readInt()
          if magic != ButtonResourceCache.Magic then corrupt(s"Unexpected button resource cache magic: $magic")
          else if version != ButtonResourceCache.Version then corrupt(s"Unsupported button resource cache version: $version")
          else
            val storedFingerprint = input.readUTF()
            if storedFingerprint != expectedFingerprint then
              ButtonResourceCacheLoad(
                ButtonResourceCacheStatus.Mismatch,
                None,
                Some("Button resource cache belongs to different requested resources or package metadata")
              )
            else
              ButtonResourceCacheLoad(ButtonResourceCacheStatus.Hit, Some(ButtonResourceCache.readPayload(input)), None)
        finally if input != null then input.close()
      catch
        case NonFatal(error) =>
          corrupt(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def save(
      facts: Vector[SubmenuPackageFacts],
      packages: Vector[DbpfPackageIndex],
      payload: ButtonResourceCachePayload
  ): Either[String, Boolean] =
    if !DbpfReadCompleteness.isComplete(payload.text.diagnostics.iterator ++ payload.icons.diagnostics.iterator ++ facts.iterator.flatMap(_.diagnostics)) then return Right(false)
    val writeToken = CacheWriteFence.capture(cachePath)
    val temp = cachePath.resolveSibling(s"${cachePath.getFileName}.tmp")
    try
      Option(cachePath.getParent).foreach(Files.createDirectories(_))
      var output: DataOutputStream = null
      try
        output = new DataOutputStream(Files.newOutputStream(temp))
        output.writeUTF(ButtonResourceCache.Magic)
        output.writeInt(ButtonResourceCache.Version)
        output.writeUTF(ButtonResourceCache.fingerprint(facts, packages))
        ButtonResourceCache.writePayload(output, payload)
      finally if output != null then output.close()
      if CacheWriteFence.replaceIfCurrent(writeToken, temp, cachePath) then Right(true)
      else
        ShardedCacheStore.deleteIfExists(temp)
        Left("Cache write was invalidated by cache maintenance")
    catch
      case NonFatal(error) =>
        ShardedCacheStore.deleteIfExists(temp)
        Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def clear(): Unit =
    CacheWriteFence.invalidate(cachePath)
    ShardedCacheStore.deleteIfExists(cachePath)

  private def corrupt(message: String): ButtonResourceCacheLoad =
    ShardedCacheStore.deleteIfExists(cachePath)
    ButtonResourceCacheLoad(ButtonResourceCacheStatus.Corrupt, None, Some(message))

object ButtonResourceCache:
  val Magic = "SC4MB_BUTTON_RESOURCES"
  val Version = 1
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("button-resources-v1.bin")

  def fingerprint(facts: Vector[SubmenuPackageFacts], packages: Vector[DbpfPackageIndex]): String =
    val textKeys = ButtonResourceResolver.requestedTextKeys(facts)
    val iconInstanceIds = ButtonIconResolver.requestedIconInstanceIds(facts)
    digest(
      requestedTextKeys = textKeys.toVector.sortBy(tgiSortKey),
      requestedIconInstanceIds = iconInstanceIds.toVector.sortBy(value => java.lang.Integer.toUnsignedLong(value)),
      relevantPackages = relevantPackages(packages, textKeys, iconInstanceIds)
    )

  private def relevantPackages(
      packages: Vector[DbpfPackageIndex],
      textKeys: Set[TgiKey],
      iconInstanceIds: Set[Int]
  ): Vector[ResourcePackageFingerprint] =
    val exactPngTgis = iconInstanceIds.map(iid => TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid))
    packages.flatMap { packageIndex =>
      val resourceEntries =
        packageIndex.index.entries.filter { entry =>
          entry.kind match
            case ResourceKind.LText =>
              textKeys.contains(entry.tgi)
            case ResourceKind.PngImage | ResourceKind.FshImage =>
              exactPngTgis.contains(entry.tgi) || iconInstanceIds.contains(entry.tgi.iid)
            case _ =>
              false
        }
      Option.when(resourceEntries.nonEmpty)(
        ResourcePackageFingerprint(
          file = packageIndex.file,
          resourceTgis = resourceEntries.map(_.tgi)
        )
      )
    }

  private def digest(
      requestedTextKeys: Vector[TgiKey],
      requestedIconInstanceIds: Vector[Int],
      relevantPackages: Vector[ResourcePackageFingerprint]
  ): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheSemanticVersions.updateDigest(md, "button-resources", CacheSemanticVersions.ButtonResourceDependencies)
    requestedTextKeys.foreach(updateTgi(md, _))
    update(md, "|icons|")
    requestedIconInstanceIds.foreach(value => update(md, java.lang.Integer.toUnsignedLong(value).toString))
    update(md, "|packages|")
    relevantPackages.foreach { record =>
      val file = record.file
      update(md, file.path.toAbsolutePath.normalize().toString)
      update(md, file.relativePath.toString)
      update(md, file.kind.toString)
      update(md, file.state.toString)
      update(md, file.sizeBytes.toString)
      update(md, file.modifiedMillis.toString)
      record.resourceTgis.foreach(updateTgi(md, _))
    }
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private[cache] def readPayload(input: DataInputStream): ButtonResourceCachePayload =
    ButtonResourceCachePayload(
      text = ButtonTextResourcePayload(
        textsByTgi = readTextMap(input),
        diagnostics = readDiagnostics(input)
      ),
      icons = ButtonIconResourcePayload(
        images = readImages(input),
        diagnostics = readDiagnostics(input)
      )
    )

  private[cache] def writePayload(output: DataOutputStream, payload: ButtonResourceCachePayload): Unit =
    writeTextMap(output, payload.text.textsByTgi)
    writeDiagnostics(output, payload.text.diagnostics)
    writeImages(output, payload.icons.images)
    writeDiagnostics(output, payload.icons.diagnostics)

  private def readTextMap(input: DataInputStream): Map[TgiKey, String] =
    val count = input.readInt()
    (0 until count).map { _ =>
      readTgi(input) -> readString(input)
    }.toMap

  private def writeTextMap(output: DataOutputStream, texts: Map[TgiKey, String]): Unit =
    val ordered = texts.toVector.sortBy(_._1.display)
    output.writeInt(ordered.size)
    ordered.foreach { case (tgi, text) =>
      writeTgi(output, tgi)
      writeString(output, text)
    }

  private def readImages(input: DataInputStream): Vector[ImageResourceSnapshot] =
    val count = input.readInt()
    Vector.fill(count) {
      ImageResourceSnapshot(
        entryTgi = readTgi(input),
        kind = ResourceKind.valueOf(input.readUTF()),
        byteSize = input.readInt(),
        width = readOptionalInt(input),
        height = readOptionalInt(input),
        bytes = readBytes(input)
      )
    }

  private def writeImages(output: DataOutputStream, images: Vector[ImageResourceSnapshot]): Unit =
    output.writeInt(images.size)
    images.foreach { image =>
      writeTgi(output, image.entryTgi)
      output.writeUTF(image.kind.toString)
      output.writeInt(image.byteSize)
      writeOptionalInt(output, image.width)
      writeOptionalInt(output, image.height)
      writeBytes(output, image.bytes)
    }

  private def readDiagnostics(input: DataInputStream): Vector[ScanDiagnostic] =
    val count = input.readInt()
    Vector.fill(count) {
      ScanDiagnostic(
        path = readOptionalString(input).map(Path.of(_)),
        severity = DiagnosticSeverity.valueOf(input.readUTF()),
        message = readString(input),
        code = DiagnosticCode.valueOf(input.readUTF())
      )
    }

  private def writeDiagnostics(output: DataOutputStream, diagnostics: Vector[ScanDiagnostic]): Unit =
    output.writeInt(diagnostics.size)
    diagnostics.foreach { diagnostic =>
      writeOptionalString(output, diagnostic.path.map(_.toString))
      output.writeUTF(diagnostic.severity.toString)
      writeString(output, diagnostic.message)
      output.writeUTF(diagnostic.code.toString)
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

  private def readOptionalString(input: DataInputStream): Option[String] =
    Option.when(input.readBoolean())(readString(input))

  private def writeOptionalString(output: DataOutputStream, value: Option[String]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(writeString(output, _))

  private def readString(input: DataInputStream): String =
    new String(readBytes(input), StandardCharsets.UTF_8)

  private def writeString(output: DataOutputStream, value: String): Unit =
    writeBytes(output, value.getBytes(StandardCharsets.UTF_8))

  private def readBytes(input: DataInputStream): Array[Byte] =
    val size = input.readInt()
    if size < 0 then throw IOException(s"Negative byte-array size in button resource cache: $size")
    val bytes = Array.ofDim[Byte](size)
    input.readFully(bytes)
    bytes

  private def writeBytes(output: DataOutputStream, bytes: Array[Byte]): Unit =
    output.writeInt(bytes.length)
    output.write(bytes)

  private def update(md: MessageDigest, value: String): Unit =
    md.update(value.getBytes(StandardCharsets.UTF_8))
    md.update(0.toByte)

  private def updateTgi(md: MessageDigest, tgi: TgiKey): Unit =
    update(md, java.lang.Integer.toUnsignedLong(tgi.tid).toString)
    update(md, java.lang.Integer.toUnsignedLong(tgi.gid).toString)
    update(md, java.lang.Integer.toUnsignedLong(tgi.iid).toString)

  private def tgiSortKey(tgi: TgiKey): (Long, Long, Long) =
    (
      java.lang.Integer.toUnsignedLong(tgi.tid),
      java.lang.Integer.toUnsignedLong(tgi.gid),
      java.lang.Integer.toUnsignedLong(tgi.iid)
    )

  private final case class ResourcePackageFingerprint(
      file: PluginFile,
      resourceTgis: Vector[TgiKey]
  )
