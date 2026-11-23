package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.menu.{CanonicalTree, CanonicalTreeButton, CanonicalTreeDirectory, SubmenuButtonDefinition}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, ScanDiagnostic}

import java.io.{DataInputStream, DataOutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

enum CanonicalTreeCacheStatus:
  case Hit
  case Missing
  case Mismatch
  case Corrupt
  case Unavailable

final case class CanonicalTreeCacheLoad(
    status: CanonicalTreeCacheStatus,
    result: Option[CanonicalTree],
    message: Option[String]
):
  def isHit: Boolean = status == CanonicalTreeCacheStatus.Hit

final class CanonicalTreeCache(val cachePath: Path = CanonicalTreeCache.DefaultPath):
  def load(root: Path): CanonicalTreeCacheLoad =
    if !Files.exists(cachePath) then
        CanonicalTreeCacheLoad(CanonicalTreeCacheStatus.Missing, None, None)
    else loadFrom(cachePath, root)

  private def loadFrom(path: Path, root: Path): CanonicalTreeCacheLoad =
      CanonicalTreeCache.fingerprint(root) match
        case Left(message) =>
          CanonicalTreeCacheLoad(CanonicalTreeCacheStatus.Unavailable, None, Some(message))
        case Right(currentFingerprint) =>
          try
            var input: DataInputStream = null
            try
              input = new DataInputStream(Files.newInputStream(path))
              val magic = input.readUTF()
              val version = input.readInt()
              if magic != CanonicalTreeCache.Magic then corrupt(path, s"Unexpected canonical tree cache magic: $magic")
              else if version != CanonicalTreeCache.Version then corrupt(path, s"Unsupported canonical tree cache version: $version")
              else
                val storedRoot = input.readUTF()
                val storedFingerprint = input.readUTF()
                val tree = CanonicalTreeCache.readTree(input, root)
                if storedRoot != CanonicalTreeCache.rootKey(root) || storedFingerprint != currentFingerprint then
                  CanonicalTreeCacheLoad(
                    CanonicalTreeCacheStatus.Mismatch,
                    None,
                    Some("Canonical tree cache belongs to different source contents")
                  )
                else CanonicalTreeCacheLoad(CanonicalTreeCacheStatus.Hit, Some(tree), None)
            finally if input != null then input.close()
          catch
            case NonFatal(error) =>
              corrupt(path, Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  def save(root: Path, tree: CanonicalTree): Either[String, Unit] =
    CanonicalTreeCache.fingerprint(root).flatMap { fingerprint =>
      val temp = cachePath.resolveSibling(s"${cachePath.getFileName}.tmp")
      try
        Option(cachePath.getParent).foreach(Files.createDirectories(_))
        var output: DataOutputStream = null
        try
          output = new DataOutputStream(Files.newOutputStream(temp))
          output.writeUTF(CanonicalTreeCache.Magic)
          output.writeInt(CanonicalTreeCache.Version)
          output.writeUTF(CanonicalTreeCache.rootKey(root))
          output.writeUTF(fingerprint)
          CanonicalTreeCache.writeTree(output, tree)
        finally if output != null then output.close()
        try Files.move(temp, cachePath, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
        catch case _: java.nio.file.AtomicMoveNotSupportedException =>
          Files.move(temp, cachePath, StandardCopyOption.REPLACE_EXISTING)
        Right(())
      catch
        case NonFatal(error) =>
          ShardedCacheStore.deleteIfExists(temp)
          Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))
    }

  private def corrupt(path: Path, message: String): CanonicalTreeCacheLoad =
    ShardedCacheStore.deleteIfExists(path)
    CanonicalTreeCacheLoad(CanonicalTreeCacheStatus.Corrupt, None, Some(message))

object CanonicalTreeCache:
  val Magic = "SC4MB_CANONICAL_TREE"
  val Version = 1
  val DefaultPath: Path = AppPaths.cacheDirectory.resolve("canonical-tree-v1.bin")

  def apply(): CanonicalTreeCache =
    new CanonicalTreeCache(DefaultPath)

  def apply(cachePath: Path): CanonicalTreeCache =
    new CanonicalTreeCache(cachePath)

  def fingerprint(root: Path): Either[String, String] =
    try
      if !Files.exists(root) then Left("Canonical tree source root does not exist")
      else if !Files.isDirectory(root) then Left("Canonical tree source root is not a directory")
      else
        val entries =
          Using.resource(Files.walk(root)) { stream =>
            stream.iterator().asScala.toVector
              .filter(_ != root)
              .filter(isFingerprintRelevant)
              .map { path =>
                val relative = root.relativize(path).toString
                val isDirectory = Files.isDirectory(path)
                val size = if isDirectory then 0L else Files.size(path)
                val modified = Files.getLastModifiedTime(path).toMillis
                FingerprintEntry(relative, isDirectory, size, modified)
              }
              .sortBy(_.relativePath.toLowerCase(java.util.Locale.ROOT))
          }
        Right(digest(rootKey(root), entries))
    catch
      case NonFatal(error) =>
        Left(Option(error.getMessage).getOrElse(error.getClass.getSimpleName))

  private def isFingerprintRelevant(path: Path): Boolean =
    if Files.isDirectory(path) then
      path.getFileName.toString.endsWith("_SbMn")
    else
      path.getFileName.toString.toLowerCase(java.util.Locale.ROOT).endsWith(".dat")

  def rootKey(root: Path): String =
    root.toAbsolutePath.normalize().toString

  private def digest(root: String, entries: Vector[FingerprintEntry]): String =
    val md = MessageDigest.getInstance("SHA-256")
    update(md, root)
    entries.foreach { entry =>
      update(md, entry.relativePath)
      update(md, entry.isDirectory.toString)
      update(md, entry.sizeBytes.toString)
      update(md, entry.modifiedMillis.toString)
    }
    md.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private def update(md: MessageDigest, value: String): Unit =
    md.update(value.getBytes(StandardCharsets.UTF_8))
    md.update(0.toByte)

  private def readTree(input: DataInputStream, root: Path): CanonicalTree =
    val storedRoot = Path.of(input.readUTF())
    val directoryCount = input.readInt()
    val directories = Vector.fill(directoryCount)(readDirectory(input))
    val buttonCount = input.readInt()
    val buttons = Vector.fill(buttonCount)(readButton(input))
    val diagnosticCount = input.readInt()
    val diagnostics = Vector.fill(diagnosticCount)(readDiagnostic(input))
    CanonicalTree(
      root = if storedRoot == root then storedRoot else root,
      directories = directories,
      buttons = buttons,
      diagnostics = diagnostics
    )

  private def writeTree(output: DataOutputStream, tree: CanonicalTree): Unit =
    output.writeUTF(tree.root.toString)
    output.writeInt(tree.directories.size)
    tree.directories.foreach(writeDirectory(output, _))
    output.writeInt(tree.buttons.size)
    tree.buttons.foreach(writeButton(output, _))
    output.writeInt(tree.diagnostics.size)
    tree.diagnostics.foreach(writeDiagnostic(output, _))

  private def readDirectory(input: DataInputStream): CanonicalTreeDirectory =
    CanonicalTreeDirectory(
      relativePath = Path.of(input.readUTF()),
      rawName = input.readUTF(),
      label = input.readUTF(),
      depth = input.readInt()
    )

  private def writeDirectory(output: DataOutputStream, directory: CanonicalTreeDirectory): Unit =
    output.writeUTF(directory.relativePath.toString)
    output.writeUTF(directory.rawName)
    output.writeUTF(directory.label)
    output.writeInt(directory.depth)

  private def readButton(input: DataInputStream): CanonicalTreeButton =
    CanonicalTreeButton(
      relativePath = Path.of(input.readUTF()),
      directory = Path.of(input.readUTF()),
      definition = readOptionalButtonDefinition(input)
    )

  private def writeButton(output: DataOutputStream, button: CanonicalTreeButton): Unit =
    output.writeUTF(button.relativePath.toString)
    output.writeUTF(button.directory.toString)
    writeOptionalButtonDefinition(output, button.definition)

  private def readOptionalButtonDefinition(input: DataInputStream): Option[SubmenuButtonDefinition] =
    Option.when(input.readBoolean()) {
      SubmenuButtonDefinition(
        entryTgi = readTgi(input),
        buttonId = readOptionalString(input),
        parentId = readOptionalString(input),
        buttonClass = readOptionalString(input),
        order = readOptionalString(input),
        icon = readOptionalString(input),
        nameKey = readOptionalTgi(input),
        descriptionKey = readOptionalTgi(input)
      )
    }

  private def writeOptionalButtonDefinition(output: DataOutputStream, definition: Option[SubmenuButtonDefinition]): Unit =
    output.writeBoolean(definition.nonEmpty)
    definition.foreach { value =>
      writeTgi(output, value.entryTgi)
      writeOptionalString(output, value.buttonId)
      writeOptionalString(output, value.parentId)
      writeOptionalString(output, value.buttonClass)
      writeOptionalString(output, value.order)
      writeOptionalString(output, value.icon)
      writeOptionalTgi(output, value.nameKey)
      writeOptionalTgi(output, value.descriptionKey)
    }

  private def readOptionalString(input: DataInputStream): Option[String] =
    Option.when(input.readBoolean())(input.readUTF())

  private def writeOptionalString(output: DataOutputStream, value: Option[String]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(output.writeUTF)

  private def readOptionalTgi(input: DataInputStream): Option[TgiKey] =
    Option.when(input.readBoolean())(readTgi(input))

  private def writeOptionalTgi(output: DataOutputStream, value: Option[TgiKey]): Unit =
    output.writeBoolean(value.nonEmpty)
    value.foreach(writeTgi(output, _))

  private def readTgi(input: DataInputStream): TgiKey =
    TgiKey(input.readInt(), input.readInt(), input.readInt())

  private def writeTgi(output: DataOutputStream, value: TgiKey): Unit =
    output.writeInt(value.tid)
    output.writeInt(value.gid)
    output.writeInt(value.iid)

  private def readDiagnostic(input: DataInputStream): ScanDiagnostic =
    ScanDiagnostic(
      path = readOptionalString(input).map(Path.of(_)),
      severity = DiagnosticSeverity.valueOf(input.readUTF()),
      message = input.readUTF(),
      code = DiagnosticCode.valueOf(input.readUTF())
    )

  private def writeDiagnostic(output: DataOutputStream, diagnostic: ScanDiagnostic): Unit =
    writeOptionalString(output, diagnostic.path.map(_.toString))
    output.writeUTF(diagnostic.severity.toString)
    output.writeUTF(diagnostic.message)
    output.writeUTF(diagnostic.code.toString)

  private final case class FingerprintEntry(
      relativePath: String,
      isDirectory: Boolean,
      sizeBytes: Long,
      modifiedMillis: Long
  )
