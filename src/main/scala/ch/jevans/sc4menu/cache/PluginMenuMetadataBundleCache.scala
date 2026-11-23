package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.DbpfReadCompleteness
import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, DbpfPackageIndexResult, ExemplarPropertySnapshot, TgiIndex, TgiOccurrence}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, PluginFile, PluginLoadOrder, ScanDiagnostic}

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream, IOException}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.util.control.NonFatal

enum PluginMenuMetadataBundleCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt

final case class PluginMenuMetadataBundle(
    pluginIndex: DbpfPackageIndexResult,
    pluginTgiIndex: TgiIndex,
    packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
    exemplarDiagnostics: Vector[ScanDiagnostic]
)

final case class PluginMenuMetadataBundleCacheLoad(
    status: PluginMenuMetadataBundleCacheStatus,
    bundle: Option[PluginMenuMetadataBundle],
    message: Option[String]
):
  def isHit: Boolean = status == PluginMenuMetadataBundleCacheStatus.Hit

final class PluginMenuMetadataBundleCache(val cachePath: Path = PluginMenuMetadataBundleCache.DefaultPath):
  def obsoletePaths: Vector[Path] =
    PluginMenuMetadataBundleCache.legacyPathsFor(cachePath)

  def load(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      cancelIfRequested: () => Unit = () => ()
  ): PluginMenuMetadataBundleCacheLoad =
    if !Files.exists(cachePath) then PluginMenuMetadataBundleCacheLoad(PluginMenuMetadataBundleCacheStatus.Missing, None, None)
    else
      val expectedFingerprint = PluginMenuMetadataBundleCache.fingerprint(pluginFiles, includeDisabled)
      try
        var input: DataInputStream = null
        try
          cancelIfRequested()
          input = new DataInputStream(new BufferedInputStream(Files.newInputStream(cachePath), PluginMenuMetadataBundleCache.BufferSize))
          val magic = input.readUTF()
          val version = input.readInt()
          if magic != PluginMenuMetadataBundleCache.Magic then corrupt(s"Unexpected plugin metadata bundle magic: $magic")
          else if version != PluginMenuMetadataBundleCache.Version then corrupt(s"Unsupported plugin metadata bundle version: $version")
          else
            val storedFingerprint = input.readUTF()
            if storedFingerprint != expectedFingerprint then
              PluginMenuMetadataBundleCacheLoad(
                PluginMenuMetadataBundleCacheStatus.Mismatch,
                None,
                Some("Plugin metadata bundle belongs to different plugin file metadata")
              )
            else
              PluginMenuMetadataBundleCacheLoad(
                PluginMenuMetadataBundleCacheStatus.Hit,
                Some(PluginMenuMetadataBundleCache.readBundle(input, pluginFiles, cancelIfRequested)),
                None
              )
        finally if input != null then input.close()
      catch
        case NonFatal(error) =>
          corrupt(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def save(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      pluginIndex: DbpfPackageIndexResult,
      pluginTgiIndex: TgiIndex,
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      exemplarDiagnostics: Vector[ScanDiagnostic]
  ): Either[String, Boolean] =
    if !DbpfReadCompleteness.isComplete(pluginIndex.diagnostics.iterator ++ exemplarDiagnostics.iterator) then return Right(false)
    val writeToken = CacheWriteFence.capture(cachePath)
    val temp = cachePath.resolveSibling(s"${cachePath.getFileName}.tmp")
    try
      Option(cachePath.getParent).foreach(Files.createDirectories(_))
      var output: DataOutputStream = null
      try
        output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(temp), PluginMenuMetadataBundleCache.BufferSize))
        output.writeUTF(PluginMenuMetadataBundleCache.Magic)
        output.writeInt(PluginMenuMetadataBundleCache.Version)
        output.writeUTF(PluginMenuMetadataBundleCache.fingerprint(pluginFiles, includeDisabled))
        PluginMenuMetadataBundleCache.writeBundle(output, pluginIndex, pluginTgiIndex, packageSnapshots, exemplarDiagnostics)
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
    PluginMenuMetadataBundleCache.legacyPathsFor(cachePath).foreach(ShardedCacheStore.deleteIfExists)

  private def corrupt(message: String): PluginMenuMetadataBundleCacheLoad =
    ShardedCacheStore.deleteIfExists(cachePath)
    PluginMenuMetadataBundleCacheLoad(PluginMenuMetadataBundleCacheStatus.Corrupt, None, Some(message))

object PluginMenuMetadataBundleCache:
  val Magic = "SC4MB_PLUGIN_METADATA_BUNDLE"
  val Version = 4
  private val BufferSize = 1024 * 1024
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("plugin-menu-metadata-bundle-v4.bin")
  private val LegacyPaths: Vector[Path] =
    Vector(
      AppPaths.cacheDirectory.resolve("plugin-menu-metadata-bundle-v3.bin"),
      AppPaths.cacheDirectory.resolve("plugin-menu-metadata-bundle-v2.bin"),
      AppPaths.cacheDirectory.resolve("plugin-menu-metadata-bundle-v1.bin")
    )

  private def legacyPathsFor(cachePath: Path): Vector[Path] =
    if cachePath.getFileName != null && cachePath.getFileName.toString == DefaultPath.getFileName.toString then
      LegacyPaths.map(path => cachePath.resolveSibling(path.getFileName))
    else Vector.empty

  def fingerprint(pluginFiles: Vector[PluginFile], includeDisabled: Boolean): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheSemanticVersions.updateDigest(md, "plugin-metadata-bundle", CacheSemanticVersions.PluginMetadataBundleDependencies)
    update(md, includeDisabled.toString)
    PluginLoadOrder.sortByPath(pluginFiles)(_.relativePath).foreach { file =>
      update(md, file.path.toAbsolutePath.normalize().toString)
      update(md, file.relativePath.toString)
      update(md, file.kind.toString)
      update(md, file.state.toString)
      update(md, file.sizeBytes.toString)
      update(md, file.modifiedMillis.toString)
    }
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private def readBundle(
      input: DataInputStream,
      pluginFiles: Vector[PluginFile],
      cancelIfRequested: () => Unit
  ): PluginMenuMetadataBundle =
    val filesByRelativePath = pluginFiles.map(file => file.relativePath.toString -> file).toMap
    val packages = readPackages(input, filesByRelativePath, cancelIfRequested)
    val directoryDiagnostics = readDiagnostics(input, cancelIfRequested)
    val pluginTgiIndex = readTgiIndex(input, packages, cancelIfRequested)
    val packagesByRelativePath = packages.map(packageIndex => packageIndex.file.relativePath.toString -> packageIndex).toMap
    val packageSnapshots = readSnapshotPackages(input, packagesByRelativePath, cancelIfRequested)
    val exemplarDiagnostics = readDiagnostics(input, cancelIfRequested)
    PluginMenuMetadataBundle(
      pluginIndex = DbpfPackageIndexResult(packages, directoryDiagnostics),
      pluginTgiIndex = pluginTgiIndex,
      packageSnapshots = packageSnapshots,
      exemplarDiagnostics = exemplarDiagnostics
    )

  private def writeBundle(
      output: DataOutputStream,
      pluginIndex: DbpfPackageIndexResult,
      pluginTgiIndex: TgiIndex,
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      exemplarDiagnostics: Vector[ScanDiagnostic]
  ): Unit =
    output.writeInt(pluginIndex.packages.size)
    pluginIndex.packages.foreach { packageIndex =>
      PluginDirectoryCacheStore.write(output, PluginDirectoryCacheRecord.fromPackage(packageIndex))
    }
    writeDiagnostics(output, pluginIndex.diagnostics)
    writeTgiIndex(output, pluginTgiIndex)
    output.writeInt(packageSnapshots.size)
    packageSnapshots.foreach { case (packageIndex, snapshots) =>
      PluginExemplarMetadataCacheStore.write(output, PluginExemplarMetadataCacheRecord.fromSnapshots(packageIndex, snapshots))
    }
    writeDiagnostics(output, exemplarDiagnostics)

  private def readPackages(
      input: DataInputStream,
      filesByRelativePath: Map[String, PluginFile],
      cancelIfRequested: () => Unit
  ): Vector[DbpfPackageIndex] =
    val count = readNonNegativeInt(input, "package count")
    Vector.fill(count) {
      cancelIfRequested()
      val record = PluginDirectoryCacheStore.read(input)
      val file =
        filesByRelativePath
          .get(record.relativePath)
          .getOrElse(throw IOException(s"Plugin metadata bundle referenced unknown package: ${record.relativePath}"))
      if !record.isFreshFor(file) then
        throw IOException(s"Plugin metadata bundle record is stale for ${record.relativePath}")
      record.toPackage(file)
    }

  private def readSnapshotPackages(
      input: DataInputStream,
      packagesByRelativePath: Map[String, DbpfPackageIndex],
      cancelIfRequested: () => Unit
  ): Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])] =
    val count = readNonNegativeInt(input, "snapshot package count")
    Vector.fill(count) {
      cancelIfRequested()
      val record = PluginExemplarMetadataCacheStore.read(input)
      val packageIndex =
        packagesByRelativePath
          .get(record.relativePath)
          .getOrElse(throw IOException(s"Plugin metadata bundle referenced exemplar package without directory record: ${record.relativePath}"))
      if !record.isFreshFor(packageIndex.file) then
        throw IOException(s"Plugin metadata bundle exemplar record is stale for ${record.relativePath}")
      packageIndex -> record.snapshots
    }

  private def readTgiIndex(input: DataInputStream, packages: Vector[DbpfPackageIndex], cancelIfRequested: () => Unit): TgiIndex =
    val groupCount = readNonNegativeInt(input, "TGI group count")
    val occurrencesByTgi = Map.newBuilder[TgiKey, Vector[TgiOccurrence]]
    var groupOrdinal = 0
    while groupOrdinal < groupCount do
      if groupOrdinal % 1024 == 0 then cancelIfRequested()
      val tgi = readTgiKey(input)
      val occurrenceCount = readNonNegativeInt(input, s"TGI occurrence count for ${tgi.display}")
      val occurrences = Vector.newBuilder[TgiOccurrence]
      var occurrenceOrdinal = 0
      while occurrenceOrdinal < occurrenceCount do
        val packageOrdinal = input.readInt()
        val entryOrdinal = input.readInt()
        if packageOrdinal < 0 || packageOrdinal >= packages.size then
          throw IOException(
            s"Plugin metadata bundle TGI occurrence references package ordinal $packageOrdinal outside 0..${packages.size - 1}"
          )
        val packageIndex = packages(packageOrdinal)
        if entryOrdinal < 0 || entryOrdinal >= packageIndex.index.entries.size then
          throw IOException(
            s"Plugin metadata bundle TGI occurrence references entry ordinal $entryOrdinal outside package ${packageIndex.file.relativePath}"
          )
        val entry = packageIndex.index.entries(entryOrdinal)
        if entry.tgi != tgi then
          throw IOException(
            s"Plugin metadata bundle TGI occurrence expected ${tgi.display} but package ${packageIndex.file.relativePath} entry $entryOrdinal was ${entry.tgi.display}"
          )
        occurrences += TgiOccurrence(
          tgi = tgi,
          kind = entry.kind,
          file = packageIndex.file,
          packageOrdinal = packageOrdinal,
          entryOrdinal = entryOrdinal
        )
        occurrenceOrdinal += 1
      occurrencesByTgi += tgi -> occurrences.result().sortBy(_.loadOrderKey)
      groupOrdinal += 1
    TgiIndex(occurrencesByTgi.result())

  private def writeTgiIndex(output: DataOutputStream, index: TgiIndex): Unit =
    output.writeInt(index.occurrencesByTgi.size)
    index.occurrencesByTgi.foreach { case (tgi, occurrences) =>
      writeTgiKey(output, tgi)
      val sorted = occurrences.sortBy(_.loadOrderKey)
      output.writeInt(sorted.size)
      sorted.foreach { occurrence =>
        output.writeInt(occurrence.packageOrdinal)
        output.writeInt(occurrence.entryOrdinal)
      }
    }

  private def readTgiKey(input: DataInputStream): TgiKey =
    TgiKey(input.readInt(), input.readInt(), input.readInt())

  private def writeTgiKey(output: DataOutputStream, tgi: TgiKey): Unit =
    output.writeInt(tgi.tid)
    output.writeInt(tgi.gid)
    output.writeInt(tgi.iid)

  private def readDiagnostics(input: DataInputStream, cancelIfRequested: () => Unit): Vector[ScanDiagnostic] =
    val count = readNonNegativeInt(input, "diagnostic count")
    Vector.fill(count) {
      cancelIfRequested()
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
    val size = readNonNegativeInt(input, "byte-array size")
    val bytes = Array.ofDim[Byte](size)
    input.readFully(bytes)
    bytes

  private def writeBytes(output: DataOutputStream, bytes: Array[Byte]): Unit =
    output.writeInt(bytes.length)
    output.write(bytes)

  private def update(md: MessageDigest, value: String): Unit =
    md.update(value.getBytes(StandardCharsets.UTF_8))
    md.update(0.toByte)

  private def readNonNegativeInt(input: DataInputStream, label: String): Int =
    val value = input.readInt()
    if value < 0 then throw IOException(s"Negative $label in plugin metadata bundle cache: $value")
    value
