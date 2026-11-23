package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.cache.{PluginManifestCache, PluginManifestSaveWriter}
import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndex, DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonIconResolver,
  ButtonResourcePayloadReader,
  ButtonResourceResolution,
  ButtonResourceResolver,
  MenuAssignmentIndex,
  MenuTopology,
  SubmenuPackageDiscovery,
  SubmenuPackageFacts
}
import ch.jevans.sc4menu.scan.{PluginDirectoryMetadata, PluginFile, PluginScanSource, ScanDiagnostic}
import ch.jevans.sc4menu.scan.PluginLoadOrder

import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

final case class PostExportGeneratedOutputRefreshResult(
    snapshot: MenuBuilderSnapshot,
    outputFile: PluginFile,
    menuFactIncluded: Boolean,
    manifestSaveMessage: Option[String]
)

object PostExportGeneratedOutputRefresh:
  def tryApply(
      current: MenuBuilderSnapshot,
      output: Path,
      manifestCache: PluginManifestCache = PluginManifestCache()
  ): Either[String, PostExportGeneratedOutputRefreshResult] =
    val request = manifestCache.prepareSave(current.config.pluginsFolder, current.config.includeDisabledFiles)
    request.run(writer => tryApply(current, output, writer))

  private[sc4menu] def tryApply(current: MenuBuilderSnapshot, output: Path, writer: PluginManifestSaveWriter): Either[String, PostExportGeneratedOutputRefreshResult] =
    if !writer.matchesProfile(current.config.pluginsFolder, current.config.includeDisabledFiles) then
      return Left("Generated output manifest admission belongs to different Plugins settings")
    for
      outputFile <- pluginFileForOutput(current, output)
      packageIndex <- readPackageIndex(outputFile)
    yield
      val fact = SubmenuPackageDiscovery.discover(packageIndex)
      val includeFact = isMenuDefinitionPackage(fact)
      val nextFiles = replacePluginFile(current.pluginsScan.files, outputFile)
      val nextFacts = replaceMenuFact(current.submenuFacts, outputFile.relativePath, Option.when(includeFact)(fact))
      val nextPackages = nextFacts.map(_.packageIndex)
      val nextSubmenuIndex = DbpfPackageIndexResult(
        packages = nextPackages,
        diagnostics = replaceOutputDiagnostics(current.submenuIndex.diagnostics, outputFile.path, fact.diagnostics)
      )
      val nextButtonTexts = replaceButtonTexts(current.buttonTexts, outputFile.relativePath, Option.when(includeFact)(fact), packageIndex)
      val nextButtonIcons = replaceButtonIcons(current.buttonIcons, outputFile.relativePath, Option.when(includeFact)(fact), packageIndex)
      val nextDirectories = updatedDirectoryMetadata(current, outputFile)
      val nextScan = current.pluginsScan.copy(files = nextFiles, source = PluginScanSource.FileSystem, directories = nextDirectories)
      val nextAssignmentIndex = MenuAssignmentIndex.fromFacts(nextFacts)
      val nextTopology = MenuTopology.fromFacts(nextFacts, current.canonicalTree.map(_.parentRefs).getOrElse(Vector.empty))
      val nextMetadataSource =
        PluginMenuMetadataSource.lazyFromStartupGraph(
          pluginFiles = nextFiles,
          includeDisabled = current.config.includeDisabledFiles,
          pluginPackageCountValue = nextPluginPackageCount(current, outputFile),
          initialDiagnostics = replaceOutputDiagnostics(current.menuMetadataSource.diagnostics, outputFile.path, Vector.empty)
        )
      val nextSnapshot =
        current.copy(
          pluginsScan = nextScan,
          menuMetadataSource = nextMetadataSource,
          submenuIndex = nextSubmenuIndex,
          submenuTgiIndex = TgiIndex.fromPackages(nextPackages),
          submenuFacts = nextFacts,
          buttonTexts = nextButtonTexts,
          buttonIcons = nextButtonIcons,
          assignmentIndex = nextAssignmentIndex,
          topology = nextTopology
        )
      val manifestSaveMessage =
        writer
          .saveInventory(nextFiles, nextDirectories).toEither
          .left
          .toOption
      PostExportGeneratedOutputRefreshResult(nextSnapshot, outputFile, includeFact, manifestSaveMessage)

  private def pluginFileForOutput(current: MenuBuilderSnapshot, output: Path): Either[String, PluginFile] =
    val pluginsRoot = current.config.pluginsFolder.toAbsolutePath.normalize()
    val outputPath = output.toAbsolutePath.normalize()
    if !Files.exists(outputPath) then Left(s"Written output file no longer exists: $outputPath")
    else if !outputPath.startsWith(pluginsRoot) then
      Left(s"Written output is outside the configured Plugins folder: $outputPath")
    else
      PluginFile.classify(outputPath) match
        case None =>
          Left(s"Written output is not a supported DBPF plugin file: $outputPath")
        case Some((kind, state)) =>
          val relativePath = pluginsRoot.relativize(outputPath)
          Right(
            PluginFile(
              path = outputPath,
              relativePath = relativePath,
              kind = kind,
              state = state,
              sizeBytes = Files.size(outputPath),
              modifiedMillis = Files.getLastModifiedTime(outputPath).toMillis
            )
          )

  private def readPackageIndex(outputFile: PluginFile): Either[String, DbpfPackageIndex] =
    DbpfIndexReader
      .readIndex(outputFile.path)
      .left
      .map(diagnostic => diagnostic.message)
      .map(index => DbpfPackageIndex(outputFile, index))

  private def replacePluginFile(files: Vector[PluginFile], outputFile: PluginFile): Vector[PluginFile] =
    sortPluginFiles(files.filterNot(file => sameRelativePath(file.relativePath, outputFile.relativePath)) :+ outputFile)

  private def updatedDirectoryMetadata(current: MenuBuilderSnapshot, outputFile: PluginFile): Vector[PluginDirectoryMetadata] =
    if current.pluginsScan.directories.isEmpty then Vector.empty
    else
      try
        val pluginsRoot = current.config.pluginsFolder.toAbsolutePath.normalize()
        val outputParent =
          Option(outputFile.path.getParent).map(_.toAbsolutePath.normalize()).getOrElse(pluginsRoot)
        if !outputParent.startsWith(pluginsRoot) then Vector.empty
        else
          val refreshedDirectories =
            directoryChain(pluginsRoot, outputParent).map { path =>
              val attributes = Files.readAttributes(path, classOf[BasicFileAttributes])
              if !attributes.isDirectory then throw IllegalStateException(s"Not a directory: $path")
              PluginDirectoryMetadata(
                path = path,
                relativePath = pluginsRoot.relativize(path),
                modifiedMillis = attributes.lastModifiedTime().toMillis
              )
            }
          val refreshedKeys = refreshedDirectories.map(directory => PluginLoadOrder.identityKey(directory.relativePath)).toSet
          sortDirectories(
            current.pluginsScan.directories.filterNot(directory => refreshedKeys(PluginLoadOrder.identityKey(directory.relativePath))) ++
              refreshedDirectories
          )
      catch
        case NonFatal(_) => Vector.empty

  private def directoryChain(root: Path, leaf: Path): Vector[Path] =
    val directories = Vector.newBuilder[Path]
    var current: Path = leaf
    while current != null && current.startsWith(root) do
      directories += current
      current =
        if current == root then null
        else current.getParent
    directories.result()

  private def replaceMenuFact(
      facts: Vector[SubmenuPackageFacts],
      relativePath: Path,
      nextFact: Option[SubmenuPackageFacts]
  ): Vector[SubmenuPackageFacts] =
    sortFacts(facts.filterNot(fact => sameRelativePath(fact.packageIndex.file.relativePath, relativePath)) ++ nextFact)

  private def replaceOutputDiagnostics(
      diagnostics: Vector[ScanDiagnostic],
      outputPath: Path,
      nextDiagnostics: Vector[ScanDiagnostic]
  ): Vector[ScanDiagnostic] =
    val normalizedOutput = outputPath.toAbsolutePath.normalize()
    diagnostics.filterNot(_.path.exists(_.toAbsolutePath.normalize() == normalizedOutput)) ++ nextDiagnostics

  private def replaceButtonTexts(
      current: ButtonResourceResolution,
      relativePath: Path,
      nextFact: Option[SubmenuPackageFacts],
      packageIndex: DbpfPackageIndex
  ): ButtonResourceResolution =
    nextFact match
      case None =>
        current.copy(resolvedButtons = current.resolvedButtons.filterNot(dat => sameRelativePath(dat.composition.relativePath, relativePath)))
      case Some(fact) =>
        val (textPayload, _) = ButtonResourcePayloadReader.readPayloads(Vector(fact), Vector(packageIndex))
        val next = ButtonResourceResolver.resolveFromPayload(Vector(fact), textPayload)
        current.copy(
          resolvedButtons = replaceByRelativePath(current.resolvedButtons, next.resolvedButtons, _.composition.relativePath, relativePath),
          diagnostics = replaceOutputDiagnostics(current.diagnostics, packageIndex.file.path, next.diagnostics)
        )

  private def replaceButtonIcons(
      current: ButtonIconResolution,
      relativePath: Path,
      nextFact: Option[SubmenuPackageFacts],
      packageIndex: DbpfPackageIndex
  ): ButtonIconResolution =
    nextFact match
      case None =>
        current.copy(resolvedButtons = current.resolvedButtons.filterNot(dat => sameRelativePath(dat.composition.relativePath, relativePath)))
      case Some(fact) =>
        val (_, iconPayload) = ButtonResourcePayloadReader.readPayloads(Vector(fact), Vector(packageIndex))
        val next = ButtonIconResolver.resolveFromPayload(Vector(fact), iconPayload)
        current.copy(
          resolvedButtons = replaceByRelativePath(current.resolvedButtons, next.resolvedButtons, _.composition.relativePath, relativePath),
          diagnostics = replaceOutputDiagnostics(current.diagnostics, packageIndex.file.path, next.diagnostics)
        )

  private def replaceByRelativePath[A](
      current: Vector[A],
      next: Vector[A],
      relativePath: A => Path,
      replacedPath: Path
  ): Vector[A] =
    current.filterNot(value => sameRelativePath(relativePath(value), replacedPath)) ++ next

  private def nextPluginPackageCount(current: MenuBuilderSnapshot, outputFile: PluginFile): Int =
    val alreadyPresent = current.pluginsScan.files.exists(file => sameRelativePath(file.relativePath, outputFile.relativePath))
    current.pluginPackageCount + Option.when(!alreadyPresent)(1).getOrElse(0)

  private def isMenuDefinitionPackage(fact: SubmenuPackageFacts): Boolean =
    fact.submenuButtonCount > 0 || fact.patchCohortCount > 0

  private def sortPluginFiles(files: Vector[PluginFile]): Vector[PluginFile] =
    PluginLoadOrder.sortByPath(files)(_.relativePath)

  private def sortDirectories(directories: Vector[PluginDirectoryMetadata]): Vector[PluginDirectoryMetadata] =
    PluginLoadOrder.sortByPath(directories)(_.relativePath)

  private def sortFacts(facts: Vector[SubmenuPackageFacts]): Vector[SubmenuPackageFacts] =
    facts.sortBy(fact => PluginLoadOrder.sortKey(fact.packageIndex.file.relativePath))

  private def sameRelativePath(left: Path, right: Path): Boolean =
    PluginLoadOrder.samePath(left, right)
