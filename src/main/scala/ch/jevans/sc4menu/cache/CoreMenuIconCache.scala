package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, DbpfPackageIndexResult, ImageResourceSnapshot, PngDimensions}
import ch.jevans.sc4menu.menu.{CoreMenuIconCatalog, CoreMenuIconResolution, CoreMenuIconResolver}
import ch.jevans.sc4menu.model.ResourceKind
import ch.jevans.sc4menu.scan.{DiagnosticSeverity, PluginScanResult, ScanDiagnostic}

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream, IOException}
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.util.Using
import scala.util.control.NonFatal

enum CoreMenuIconCacheStatus:
  case Hit, Missing, Mismatch, Corrupt

final case class CoreMenuIconCacheResult(icons: CoreMenuIconResolution, status: CoreMenuIconCacheStatus)

/** Installed-game artwork stays in the local cache, never in application resources. */
final class CoreMenuIconCache(
    val cachePath: Path = CoreMenuIconCache.DefaultPath,
    resolveIcons: Vector[DbpfPackageIndex] => CoreMenuIconResolution = CoreMenuIconResolver.resolve
):
  import CoreMenuIconCache.*

  def refresh(gameRoot: Option[Path], scan: PluginScanResult, index: DbpfPackageIndexResult): CoreMenuIconCacheResult =
    // Capture before extraction so Maintenance cannot be undone by an older in-flight load.
    val token = CacheWriteFence.capture(cachePath)
    val fingerprint = fingerprintFor(gameRoot, scan)
    val (status, cached) = load(fingerprint)
    if status == CoreMenuIconCacheStatus.Hit && scan.diagnostics.isEmpty && index.diagnostics.isEmpty then
      CoreMenuIconCacheResult(cached.get, status)
    else
      val icons = resolveIcons(index.packages)
      val canSave = scan.files.nonEmpty && scan.diagnostics.isEmpty && index.diagnostics.isEmpty &&
        icons.diagnostics.isEmpty && (icons.parentIcons.nonEmpty || icons.groupIcons.nonEmpty)
      val resolved =
        if !canSave then icons
        else
          save(fingerprint, icons, token) match
            case Right(_) => icons
            case Left(message) =>
              icons.copy(diagnostics = icons.diagnostics :+
                ScanDiagnostic(Some(cachePath), DiagnosticSeverity.Warning, s"Could not save core menu icon cache: $message"))
      CoreMenuIconCacheResult(resolved, if status == CoreMenuIconCacheStatus.Hit then CoreMenuIconCacheStatus.Mismatch else status)

  def clear(): Unit =
    CacheWriteFence.invalidate(cachePath)
    ShardedCacheStore.deleteIfExists(cachePath)

  private def load(fingerprint: String): (CoreMenuIconCacheStatus, Option[CoreMenuIconResolution]) =
    if !Files.isRegularFile(cachePath) then CoreMenuIconCacheStatus.Missing -> None
    else
      try
        if Files.size(cachePath) > MaxCacheBytes then throw IOException("Core menu icon cache exceeds size limit")
        Using.resource(DataInputStream(BufferedInputStream(Files.newInputStream(cachePath)))) { input =>
          if input.readUTF() != Magic || input.readInt() != Version then throw IOException("Unsupported core menu icon cache")
          if input.readUTF() != fingerprint then CoreMenuIconCacheStatus.Mismatch -> None
          else
            val parents = readImages(input, CoreMenuIconCatalog.ParentIconDescriptors.map(_._1).toSet)
            val groups = readImages(input, CoreMenuIconCatalog.GroupIconDescriptors.map(_._1).toSet)
            if parents.isEmpty && groups.isEmpty then throw IOException("Empty core menu icon cache")
            if input.read() != -1 then throw IOException("Trailing core menu icon cache data")
            CoreMenuIconCacheStatus.Hit -> Some(CoreMenuIconResolution(parents, groups, Vector.empty))
        }
      catch case NonFatal(_) => CoreMenuIconCacheStatus.Corrupt -> None

  private def save(fingerprint: String, icons: CoreMenuIconResolution, token: CacheWriteFence.Token): Either[String, Unit] =
    var temp: Path = null
    try
      val destination = cachePath.toAbsolutePath.normalize()
      Files.createDirectories(destination.getParent)
      temp = Files.createTempFile(destination.getParent, s".${destination.getFileName}.", ".tmp")
      Using.resource(DataOutputStream(BufferedOutputStream(Files.newOutputStream(temp)))) { output =>
        output.writeUTF(Magic)
        output.writeInt(Version)
        output.writeUTF(fingerprint)
        writeImages(output, icons.parentIcons)
        writeImages(output, icons.groupIcons)
      }
      if CacheWriteFence.replaceIfCurrent(token, temp, destination) then Right(())
      else Left("Cache write was invalidated by cache maintenance")
    catch case NonFatal(error) => Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
    finally if temp != null then ShardedCacheStore.deleteIfExists(temp)

object CoreMenuIconCache:
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("core-menu-icons-v1.bin")
  private val Magic = "SC4MB_CORE_MENU_ICONS"
  private val Version = 1
  private val MaxImageBytes = 8 * 1024 * 1024
  private val MaxCacheBytes = 32 * 1024 * 1024

  private def digest(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes).map(byte => f"${byte & 0xff}%02x").mkString

  private def fingerprintFor(gameRoot: Option[Path], scan: PluginScanResult): String =
    val md = MessageDigest.getInstance("SHA-256")
    def update(value: String): Unit = CacheBinaryCodecs.updateDigest(md, value)
    update(Magic)
    update(Version.toString)
    CacheSemanticVersions.updateDigest(md, "core-menu-icons", CacheSemanticVersions.EntryDisplayResourceDependencies)
    update(gameRoot.map(_.toAbsolutePath.normalize().toString).getOrElse(""))
    scan.files.foreach { file =>
      update(file.path.toAbsolutePath.normalize().toString)
      update(file.relativePath.toString)
      update(file.kind.toString)
      update(file.state.toString)
      update(file.sizeBytes.toString)
      update(file.modifiedMillis.toString)
    }
    (CoreMenuIconCatalog.ParentIconDescriptors ++ CoreMenuIconCatalog.GroupIconDescriptors).foreach { case (key, descriptor) =>
      update(key)
      update(descriptor.entryTgi.display)
    }
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private def readImages(input: DataInputStream, allowedKeys: Set[String]): Map[String, ImageResourceSnapshot] =
    val count = input.readInt()
    if count < 0 || count > allowedKeys.size then throw IOException("Invalid core menu icon count")
    val entries = Vector.fill(count) {
      val key = input.readUTF()
      if !allowedKeys.contains(key) then throw IOException("Unknown core menu icon key")
      val tgi = CacheBinaryCodecs.readTgi(input)
      val kind = ResourceKind.valueOf(input.readUTF())
      if kind != ResourceKind.PngImage && kind != ResourceKind.FshImage then throw IOException("Invalid core menu icon kind")
      val checksum = input.readUTF()
      val length = input.readInt()
      if length <= 0 || length > MaxImageBytes then throw IOException("Invalid core menu icon byte length")
      val bytes = new Array[Byte](length)
      input.readFully(bytes)
      if digest(bytes) != checksum then throw IOException("Core menu icon checksum mismatch")
      val (width, height) = PngDimensions.read(bytes).getOrElse(throw IOException("Invalid core menu icon PNG"))
      if width > 4096 || height > 4096 then throw IOException("Core menu icon dimensions exceed limit")
      key -> ImageResourceSnapshot(tgi, kind, length, Some(width), Some(height), bytes)
    }
    if entries.map(_._1).distinct.size != count then throw IOException("Duplicate core menu icon keys")
    entries.toMap

  private def writeImages(output: DataOutputStream, images: Map[String, ImageResourceSnapshot]): Unit =
    output.writeInt(images.size)
    images.toVector.sortBy(_._1).foreach { case (key, image) =>
      output.writeUTF(key)
      CacheBinaryCodecs.writeTgi(output, image.entryTgi)
      output.writeUTF(image.kind.toString)
      output.writeUTF(digest(image.bytes))
      CacheBinaryCodecs.writeBytes(output, image.bytes)
    }
