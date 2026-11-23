package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, SubmenuPackageFacts}

import java.nio.file.Path

object ManagedOutputBaseline:
  def unmanagedFacts(
      submenuFacts: Vector[SubmenuPackageFacts],
      project: Option[ManagedMenuProject],
      outputFolder: Path,
      pluginsFolder: Path
  ): Option[Vector[SubmenuPackageFacts]] =
    val outputFiles = project.toVector.flatMap(ManagedOutputPath.resolveAll(_, outputFolder))
    Option.when(outputFiles.nonEmpty) {
      val matcher = ManagedOutputPath.matcher(outputFiles, pluginsFolder)
      submenuFacts.filterNot(fact =>
        matcher.matches(fact.packageIndex.file.path) ||
          matcher.matches(fact.packageIndex.file.relativePath)
      )
    }

  def unmanagedAssignmentIndex(
      submenuFacts: Vector[SubmenuPackageFacts],
      project: Option[ManagedMenuProject],
      outputFolder: Path,
      pluginsFolder: Path
  ): Option[MenuAssignmentIndex] =
    unmanagedFacts(submenuFacts, project, outputFolder, pluginsFolder).map(MenuAssignmentIndex.fromFacts)
