package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.dbpf.DbpfReadCompleteness
import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, DbpfPackageIndexResult}
import ch.jevans.sc4menu.menu.{SubmenuPackageDiscovery, SubmenuPackageFacts}
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, PluginFile, ScanDiagnostic}

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream, IOException}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest
import scala.util.control.NonFatal

enum StartupMenuGraphCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt

final case class StartupMenuGraph(
    pluginPackageCount: Int,
    submenuFacts: Vector[SubmenuPackageFacts],
    buttonResources: ButtonResourceCachePayload,
    metadataDiagnostics: Vector[ScanDiagnostic]
):
  lazy val menuPackageIndex: DbpfPackageIndexResult =
    DbpfPackageIndexResult(submenuFacts.map(_.packageIndex), metadataDiagnostics)

final case class StartupMenuGraphCacheLoad(
    status: StartupMenuGraphCacheStatus,
    graph: Option[StartupMenuGraph],
    message: Option[String]
):
  def isHit: Boolean = status == StartupMenuGraphCacheStatus.Hit

final class StartupMenuGraphCache(val cachePath: Path = StartupMenuGraphCache.DefaultPath):
  def load(pluginFiles: Vector[PluginFile], includeDisabled: Boolean): StartupMenuGraphCacheLoad =
    if !Files.exists(cachePath) then StartupMenuGraphCacheLoad(StartupMenuGraphCacheStatus.Missing, None, None)
    else
      val expectedFingerprint = StartupMenuGraphCache.fingerprint(pluginFiles, includeDisabled)
      try
        var input: DataInputStream = null
        try
          input = new DataInputStream(new BufferedInputStream(Files.newInputStream(cachePath), StartupMenuGraphCache.BufferSize))
          val magic = input.readUTF()
          val version = input.readInt()
          if magic != StartupMenuGraphCache.Magic then corrupt(s"Unexpected startup menu graph magic: $magic")
          else if version != StartupMenuGraphCache.Version then corrupt(s"Unsupported startup menu graph version: $version")
          else
            val storedFingerprint = input.readUTF()
            if storedFingerprint != expectedFingerprint then
              StartupMenuGraphCacheLoad(
                StartupMenuGraphCacheStatus.Mismatch,
                None,
                Some("Startup menu graph belongs to different plugin file metadata")
              )
            else
              StartupMenuGraphCacheLoad(
                StartupMenuGraphCacheStatus.Hit,
                Some(StartupMenuGraphCache.readGraph(input, pluginFiles)),
                None
              )
        finally if input != null then input.close()
      catch
        case NonFatal(error) =>
          corrupt(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def save(
      pluginFiles: Vector[PluginFile],
      includeDisabled: Boolean,
      pluginPackageCount: Int,
      submenuFacts: Vector[SubmenuPackageFacts],
      buttonResources: ButtonResourceCachePayload,
      metadataDiagnostics: Vector[ScanDiagnostic]
  ): Either[String, Boolean] =
    if !DbpfReadCompleteness.isComplete(metadataDiagnostics.iterator ++ submenuFacts.iterator.flatMap(_.diagnostics) ++ buttonResources.text.diagnostics.iterator ++ buttonResources.icons.diagnostics.iterator) then return Right(false)
    val writeToken = CacheWriteFence.capture(cachePath)
    val temp = cachePath.resolveSibling(s"${cachePath.getFileName}.tmp")
    try
      Option(cachePath.getParent).foreach(Files.createDirectories(_))
      var output: DataOutputStream = null
      try
        output = new DataOutputStream(new BufferedOutputStream(Files.newOutputStream(temp), StartupMenuGraphCache.BufferSize))
        output.writeUTF(StartupMenuGraphCache.Magic)
        output.writeInt(StartupMenuGraphCache.Version)
        output.writeUTF(StartupMenuGraphCache.fingerprint(pluginFiles, includeDisabled))
        StartupMenuGraphCache.writeGraph(
          output,
          StartupMenuGraph(
            pluginPackageCount = pluginPackageCount,
            submenuFacts = submenuFacts,
            buttonResources = buttonResources,
            metadataDiagnostics = metadataDiagnostics
          )
        )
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

  private def corrupt(message: String): StartupMenuGraphCacheLoad =
    ShardedCacheStore.deleteIfExists(cachePath)
    StartupMenuGraphCacheLoad(StartupMenuGraphCacheStatus.Corrupt, None, Some(message))

object StartupMenuGraphCache:
  val Magic = "SC4MB_STARTUP_MENU_GRAPH"
  val Version = 1
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("startup-menu-graph-v1.bin")
  private[cache] val BufferSize = 1024 * 1024

  def fingerprint(pluginFiles: Vector[PluginFile], includeDisabled: Boolean): String =
    val md = MessageDigest.getInstance("SHA-256")
    CacheBinaryCodecs.updateDigest(md, Magic)
    CacheBinaryCodecs.updateDigest(md, Version.toString)
    CacheSemanticVersions.updateDigest(md, "startup-menu-graph", CacheSemanticVersions.StartupMenuGraphDependencies)
    CacheBinaryCodecs.updateDigest(md, PluginMenuMetadataBundleCache.fingerprint(pluginFiles, includeDisabled))
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private[cache] def readGraph(input: DataInputStream, pluginFiles: Vector[PluginFile]): StartupMenuGraph =
    val filesByRelativePath = pluginFiles.map(file => file.relativePath.toString -> file).toMap
    val pluginPackageCount = readNonNegativeInt(input, "plugin package count")
    val submenuFacts = readSubmenuFacts(input, filesByRelativePath)
    val buttonResources = ButtonResourceCache.readPayload(input)
    val metadataDiagnostics = readDiagnostics(input)
    StartupMenuGraph(
      pluginPackageCount = pluginPackageCount,
      submenuFacts = submenuFacts,
      buttonResources = buttonResources,
      metadataDiagnostics = metadataDiagnostics
    )

  private[cache] def writeGraph(output: DataOutputStream, graph: StartupMenuGraph): Unit =
    output.writeInt(graph.pluginPackageCount)
    writeSubmenuFacts(output, graph.submenuFacts)
    ButtonResourceCache.writePayload(output, graph.buttonResources)
    writeDiagnostics(output, graph.metadataDiagnostics)

  private def readSubmenuFacts(
      input: DataInputStream,
      filesByRelativePath: Map[String, PluginFile]
  ): Vector[SubmenuPackageFacts] =
    val count = readNonNegativeInt(input, "submenu fact count")
    Vector.fill(count) {
      val packageRecord = PluginDirectoryCacheStore.read(input)
      val snapshotRecord = PluginExemplarMetadataCacheStore.read(input)
      if snapshotRecord.relativePath != packageRecord.relativePath then
        throw IOException(
          s"Startup menu graph package/snapshot path mismatch: ${packageRecord.relativePath} vs ${snapshotRecord.relativePath}"
        )
      val file =
        filesByRelativePath
          .get(packageRecord.relativePath)
          .getOrElse(throw IOException(s"Startup menu graph referenced unknown package: ${packageRecord.relativePath}"))
      if !packageRecord.isFreshFor(file) then
        throw IOException(s"Startup menu graph package record is stale for ${packageRecord.relativePath}")
      if !snapshotRecord.isFreshFor(file) then
        throw IOException(s"Startup menu graph snapshot record is stale for ${snapshotRecord.relativePath}")
      val diagnostics = readDiagnostics(input)
      val packageIndex: DbpfPackageIndex = packageRecord.toPackage(file)
      SubmenuPackageDiscovery.fromSnapshots(packageIndex, snapshotRecord.snapshots, diagnostics)
    }

  private def writeSubmenuFacts(output: DataOutputStream, facts: Vector[SubmenuPackageFacts]): Unit =
    output.writeInt(facts.size)
    facts.foreach { fact =>
      PluginDirectoryCacheStore.write(output, PluginDirectoryCacheRecord.fromPackage(fact.packageIndex))
      PluginExemplarMetadataCacheStore.write(output, PluginExemplarMetadataCacheRecord.fromSnapshots(fact.packageIndex, fact.exemplarSnapshots))
      writeDiagnostics(output, fact.diagnostics)
    }

  private def readDiagnostics(input: DataInputStream): Vector[ScanDiagnostic] =
    val count = readNonNegativeInt(input, "diagnostic count")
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

  private def readNonNegativeInt(input: DataInputStream, label: String): Int =
    val value = input.readInt()
    if value < 0 then throw IOException(s"Negative $label in startup menu graph cache: $value")
    value
