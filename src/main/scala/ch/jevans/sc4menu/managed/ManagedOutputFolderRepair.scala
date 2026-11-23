package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.scan.PluginLoadOrder

import java.nio.file.Path

final case class ManagedOutputFolderRepairRecommendation(
    currentOutputFolder: Path,
    recommendedOutputFolder: Path,
    currentOutputFiles: Vector[Path],
    recommendedOutputFiles: Vector[Path],
    externalOverrideFiles: Vector[Path]
)

object ManagedOutputFolderRepair:
  def recommend(
      health: ManagedProjectHealth,
      pluginsFolder: Path,
      currentOutputFolder: Path,
      recommendedOutputFolder: Path
  ): Option[ManagedOutputFolderRepairRecommendation] =
    val currentRoot = currentOutputFolder.toAbsolutePath.normalize()
    val recommendedRoot = recommendedOutputFolder.toAbsolutePath.normalize()
    if currentRoot == recommendedRoot then None
    else
      val overrideSources = externalOverrideSources(health).distinct
      if overrideSources.isEmpty then None
      else
        val outputFileNames = outputFileNamesFor(health)
        if outputFileNames.isEmpty then None
        else
          val recommendedFiles = outputFileNames.map(name => recommendedRoot.resolve(name).normalize())
          if loadsAfterAll(recommendedFiles, overrideSources, pluginsFolder) then
            Some(
              ManagedOutputFolderRepairRecommendation(
                currentOutputFolder = currentRoot,
                recommendedOutputFolder = recommendedRoot,
                currentOutputFiles = outputFileNames.map(name => currentRoot.resolve(name).normalize()),
                recommendedOutputFiles = recommendedFiles,
                externalOverrideFiles = overrideSources
              )
            )
          else None

  private def externalOverrideSources(health: ManagedProjectHealth): Vector[Path] =
    health.issues.collect {
      case ManagedProjectHealthIssue.ExternalOverride(_, _, effectiveFiles)         => effectiveFiles
      case ManagedProjectHealthIssue.ExternalOrderOverride(_, _, effectiveFiles)    => effectiveFiles
      case ManagedProjectHealthIssue.ExternalResourceOverride(_, _, effectiveFiles) => effectiveFiles
    }.flatten

  private def outputFileNamesFor(health: ManagedProjectHealth): Vector[String] =
    val expectedNames = health.expectedOutputFiles.flatMap(path => Option(path.getFileName).map(_.toString))
    val managedNames =
      health.issues.collect {
        case ManagedProjectHealthIssue.ExternalOverride(_, managedFiles, _)         => managedFiles
        case ManagedProjectHealthIssue.ExternalOrderOverride(_, managedFiles, _)    => managedFiles
        case ManagedProjectHealthIssue.ExternalResourceOverride(_, managedFiles, _) => managedFiles
      }.flatten.flatMap(path => Option(path.getFileName).map(_.toString))
    (expectedNames ++ managedNames).filter(_.trim.nonEmpty).distinct

  private def loadsAfterAll(
      outputFiles: Vector[Path],
      externalFiles: Vector[Path],
      pluginsFolder: Path
  ): Boolean =
    val outputKeys = outputFiles.flatMap(relativeToPlugins(_, pluginsFolder)).map(PluginLoadOrder.sortKey)
    val externalKeys = externalFiles.flatMap(relativeToPlugins(_, pluginsFolder)).map(PluginLoadOrder.sortKey)
    outputKeys.nonEmpty && externalKeys.nonEmpty && outputKeys.forall(outputKey => externalKeys.forall(outputKey > _))

  private def relativeToPlugins(path: Path, pluginsFolder: Path): Option[Path] =
    if path.isAbsolute then
      val root = pluginsFolder.toAbsolutePath.normalize()
      val absolute = path.toAbsolutePath.normalize()
      if absolute.startsWith(root) then Some(root.relativize(absolute).normalize())
      else None
    else Some(path.normalize())
