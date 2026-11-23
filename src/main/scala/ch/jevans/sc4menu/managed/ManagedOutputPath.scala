package ch.jevans.sc4menu.managed

import java.nio.file.Path

object ManagedOutputPath:
  def resolve(outputFolder: Path, outputFileName: String): Option[Path] =
    val trimmed = outputFileName.trim
    if trimmed.isEmpty then None
    else Option(Path.of(trimmed).getFileName).map(fileName => outputFolder.resolve(fileName).toAbsolutePath.normalize())

  def resolveAll(project: ManagedMenuProject, outputFolder: Path): Vector[Path] =
    project.exportSets
      .filter(set => set.enabled && (set.changeIds.nonEmpty || set.id == ManagedMenuProject.DefaultExportSetId))
      .flatMap(set => resolve(outputFolder, set.outputFileName))
      .distinct

  def matcher(outputFiles: Vector[Path], pluginsFolder: Path): ManagedOutputPathMatcher =
    ManagedOutputPathMatcher(outputFiles, pluginsFolder)

final case class ManagedOutputPathMatcher(outputFiles: Vector[Path], pluginsFolder: Path):
  private val normalizedPluginsFolder = pluginsFolder.toAbsolutePath.normalize()
  private val references: Set[String] =
    outputFiles.flatMap { output =>
      val absolute = output.toAbsolutePath.normalize()
      val relative =
        try Option(normalizedPluginsFolder.relativize(absolute).normalize().toString)
        catch case _: IllegalArgumentException => None
      Set(Some(absolute.toString), relative).flatten
    }.toSet

  def matches(path: Path): Boolean =
    val normalized = path.normalize()
    references.contains(normalized.toString) ||
      (path.isAbsolute && references.contains(path.toAbsolutePath.normalize().toString))
