package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.menu.{MenuEditOperation, MenuTreeEntryCounts, MenuTreeEntrySummary}
import ch.jevans.sc4menu.scan.PluginFile

import java.io.{BufferedOutputStream, DataInputStream, DataOutputStream, IOException}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.util.control.NonFatal

enum TreeEntrySummaryCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt

final case class TreeEntrySummaryCacheLoad(
    status: TreeEntrySummaryCacheStatus,
    summary: Option[MenuTreeEntrySummary],
    message: Option[String]
):
  def isHit: Boolean = status == TreeEntrySummaryCacheStatus.Hit

final case class TreeEntrySummaryCacheResolution(
    summary: MenuTreeEntrySummary,
    load: TreeEntrySummaryCacheLoad,
    built: Boolean,
    saveSkipped: Boolean,
    saveMessage: Option[String],
    sourceComplete: Boolean = true
)

final class TreeEntrySummaryCache(val cachePath: Path = TreeEntrySummaryCache.DefaultPath):
  def obsoletePaths: Vector[Path] =
    TreeEntrySummaryCache.legacyPathsFor(cachePath)

  def load(fingerprint: String): TreeEntrySummaryCacheLoad =
    load(fingerprint, () => ())

  private[cache] def load(fingerprint: String, beforeCorruptResult: () => Unit): TreeEntrySummaryCacheLoad =
    val loaded = read(fingerprint)
    if loaded.status == TreeEntrySummaryCacheStatus.Corrupt then
      beforeCorruptResult()
    loaded

  private def read(fingerprint: String): TreeEntrySummaryCacheLoad =
    if !Files.exists(cachePath) then TreeEntrySummaryCacheLoad(TreeEntrySummaryCacheStatus.Missing, None, None)
    else
      try
        var input: DataInputStream = null
        try
          input = CacheBinaryCodecs.openFile(cachePath, TreeEntrySummaryCache.BufferSize)
          val magic = input.readUTF()
          val version = input.readInt()
          if magic != TreeEntrySummaryCache.Magic then corrupt(s"Unexpected tree-entry-summary cache magic: $magic")
          else if version != TreeEntrySummaryCache.Version then corrupt(s"Unsupported tree-entry-summary cache version: $version")
          else
            val storedFingerprint = input.readUTF()
            if storedFingerprint != fingerprint then
              TreeEntrySummaryCacheLoad(
                TreeEntrySummaryCacheStatus.Mismatch,
                None,
                Some("Tree-entry-summary cache belongs to different snapshot or draft state")
              )
            else
              TreeEntrySummaryCacheLoad(
                TreeEntrySummaryCacheStatus.Hit,
                Some(TreeEntrySummaryCache.readSummary(input)),
                None
              )
        finally if input != null then input.close()
      catch
        case NonFatal(error) =>
          corrupt(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def save(fingerprint: String, summary: MenuTreeEntrySummary): Either[String, Unit] =
    save(fingerprint, summary, _ => ())

  private[cache] def save(fingerprint: String, summary: MenuTreeEntrySummary, afterStaging: Path => Unit): Either[String, Unit] =
    val destination = cachePath.toAbsolutePath.normalize()
    val writeToken = CacheWriteFence.capture(destination)
    var temp: Path = null
    try
      Files.createDirectories(destination.getParent)
      temp = Files.createTempFile(destination.getParent, s".${destination.getFileName}.", ".tmp")
      var output: DataOutputStream = null
      try
        output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(temp)))
        output.writeUTF(TreeEntrySummaryCache.Magic)
        output.writeInt(TreeEntrySummaryCache.Version)
        output.writeUTF(fingerprint)
        TreeEntrySummaryCache.writeSummary(output, summary)
      finally if output != null then output.close()
      afterStaging(temp)
      if CacheWriteFence.replaceIfCurrent(writeToken, temp, destination) then Right(())
      else Left("Cache write was invalidated by cache maintenance")
    catch
      case NonFatal(error) =>
        Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
    finally if temp != null then ShardedCacheStore.deleteIfExists(temp)

  def loadOrBuildAndSave(
      fingerprint: String,
      shouldSave: () => Boolean = () => true
  )(build: => MenuTreeEntrySummary): TreeEntrySummaryCacheResolution =
    resolveLoadedOrBuildAndSave(fingerprint, load(fingerprint), shouldSave)(build)

  def resolveLoadedOrBuildAndSave(
      fingerprint: String,
      loaded: TreeEntrySummaryCacheLoad,
      shouldSave: () => Boolean = () => true
  )(build: => MenuTreeEntrySummary): TreeEntrySummaryCacheResolution =
    loaded match
      case TreeEntrySummaryCacheLoad(TreeEntrySummaryCacheStatus.Hit, Some(summary), _) =>
        TreeEntrySummaryCacheResolution(summary, loaded, built = false, saveSkipped = false, saveMessage = None)
      case _ =>
        val summary = build
        if shouldSave() then
          TreeEntrySummaryCacheResolution(
            summary = summary,
            load = loaded,
            built = true,
            saveSkipped = false,
            saveMessage = save(fingerprint, summary).left.toOption
          )
        else
          TreeEntrySummaryCacheResolution(
            summary = summary,
            load = loaded,
            built = true,
            saveSkipped = true,
            saveMessage = None
          )

  def clear(): Unit =
    CacheWriteFence.invalidate(cachePath)
    ShardedCacheStore.deleteIfExists(cachePath)
    obsoletePaths.foreach(ShardedCacheStore.deleteIfExists)

  // A failed read does not own the destination: another save may have replaced it.
  // Retain rejected bytes until normal save replacement or explicit maintenance.
  private def corrupt(message: String): TreeEntrySummaryCacheLoad =
    TreeEntrySummaryCacheLoad(TreeEntrySummaryCacheStatus.Corrupt, None, Some(message))

object TreeEntrySummaryCache:
  val Magic = "SC4MB_TREE_ENTRY_SUMMARY"
  val Version = 10
  private val BufferSize = 8192 // Preserve the previous BufferedInputStream default.
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("tree-entry-summary-v10.bin")
  private val LegacyPaths: Vector[Path] =
    Vector(
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v9.bin"),
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v8.bin"),
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v7.bin"),
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v6.bin"),
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v5.bin"),
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v4.bin"),
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v3.bin"),
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v2.bin"),
      AppPaths.cacheDirectory.resolve("tree-entry-summary-v1.bin")
    )

  private def legacyPathsFor(cachePath: Path): Vector[Path] =
    if cachePath.getFileName != null && cachePath.getFileName.toString == DefaultPath.getFileName.toString then
      LegacyPaths.map(path => cachePath.resolveSibling(path.getFileName))
    else Vector.empty

  def fingerprint(
      includeDisabled: Boolean,
      pluginFiles: Vector[PluginFile],
      coreFiles: Vector[PluginFile],
      localeFiles: Vector[PluginFile],
      operations: Vector[MenuEditOperation]
  ): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheSemanticVersions.updateDigest(md, "tree-entry-summary", CacheSemanticVersions.TreeEntrySummaryDependencies)
    update(md, "includeDisabled")
    update(md, includeDisabled.toString)
    updateFileGroup(md, "plugins", pluginFiles)
    updateFileGroup(md, "core", coreFiles)
    updateFileGroup(md, "locale", localeFiles)
    update(md, "operations")
    operations.foreach { operation =>
      update(md, operation.productPrefix)
      update(md, operation.toString)
    }
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private def updateFileGroup(md: MessageDigest, label: String, files: Vector[PluginFile]): Unit =
    update(md, label)
    update(md, files.size.toString)
    files.foreach { file =>
      update(md, file.path.toAbsolutePath.normalize().toString)
      update(md, file.relativePath.toString)
      update(md, file.kind.toString)
      update(md, file.state.toString)
      update(md, file.sizeBytes.toString)
      update(md, file.modifiedMillis.toString)
    }

  private def readSummary(input: DataInputStream): MenuTreeEntrySummary =
    val count = readNonNegativeInt(input, "tree-entry parent count")
    val counts = Map.newBuilder[String, MenuTreeEntryCounts]
    var index = 0
    while index < count do
      counts += readString(input) -> MenuTreeEntryCounts(
        totalEntries = readNonNegativeInt(input, "tree-entry total count"),
        installedEntries = readNonNegativeInt(input, "tree-entry installed count")
      )
      index += 1
    MenuTreeEntrySummary(counts.result())

  private def writeSummary(output: DataOutputStream, summary: MenuTreeEntrySummary): Unit =
    output.writeInt(summary.countsByParentId.size)
    summary.countsByParentId.toVector.sortBy(_._1).foreach { case (parentId, counts) =>
      writeString(output, parentId)
      output.writeInt(counts.totalEntries)
      output.writeInt(counts.installedEntries)
    }

  private def readString(input: DataInputStream): String =
    val size = readNonNegativeInt(input, "string byte count")
    new String(CacheBinaryCodecs.readSizedBytes(input, size), StandardCharsets.UTF_8)

  private def writeString(output: DataOutputStream, value: String): Unit =
    val bytes = value.getBytes(StandardCharsets.UTF_8)
    output.writeInt(bytes.length)
    output.write(bytes)

  private def update(md: MessageDigest, value: String): Unit =
    md.update(value.getBytes(StandardCharsets.UTF_8))
    md.update(0.toByte)

  private def readNonNegativeInt(input: DataInputStream, label: String): Int =
    val value = input.readInt()
    if value < 0 then throw IOException(s"Negative $label in tree-entry-summary cache: $value")
    value
