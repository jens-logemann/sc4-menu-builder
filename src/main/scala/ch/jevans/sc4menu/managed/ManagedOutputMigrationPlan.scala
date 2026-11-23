package ch.jevans.sc4menu.managed

import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.util.control.NonFatal

/** Validated immutable inventory; no source mutation is performed by preparation or revalidation. */
final class ManagedOutputMigrationPlan private (
    val currentRoot: Path, val targetRoot: Path, val projectFile: Path,
    val targetProjectFile: Path, val outputPairs: Vector[(Path, Path)],
    val recommendation: ManagedOutputFolderRepairRecommendation
):
  def validateFiles(): Either[String, Unit] =
    try
      val sourceRoot = ManagedOutputMigrationPlan.canonicalPotential(currentRoot)
      val destinationRoot = ManagedOutputMigrationPlan.canonicalPotential(targetRoot)
      require(!ManagedOutputMigrationPlan.overlap(sourceRoot, destinationRoot), "Migration roots alias or overlap")
      if ManagedMigrationFileIdentity.exists(currentRoot) && ManagedMigrationFileIdentity.exists(targetRoot) then
        require(!Files.isSameFile(currentRoot, targetRoot), "Migration roots refer to the same directory")
      val inputs = projectFile +: outputPairs.map(_._1)
      val keys = mutable.HashSet.empty[AnyRef]
      inputs.foreach { path =>
        if ManagedMigrationFileIdentity.exists(path) then
          val attributes = ManagedMigrationFileIdentity.attributes(path)
          require(attributes.isRegularFile, s"Migration input is not a regular file: $path")
          Option(attributes.fileKey()).foreach(key => require(keys.add(key), s"Migration inputs alias: $path"))
      }
      (targetProjectFile +: outputPairs.map(_._2)).foreach { path =>
        require(!ManagedMigrationFileIdentity.exists(path), s"Migration target already exists: $path")
      }
      Right(())
    catch case NonFatal(error) => Left(s"Invalid migration plan: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")

object ManagedOutputMigrationPlan:
  def prepare(projectFile: Path, recommendation: ManagedOutputFolderRepairRecommendation): Either[String, ManagedOutputMigrationPlan] =
    try
      def normalized(path: Path) = path.toAbsolutePath.normalize()
      val source = normalized(recommendation.currentOutputFolder)
      val target = normalized(recommendation.recommendedOutputFolder)
      require(!overlap(source, target), "Migration roots must be distinct and disjoint")
      val project = normalized(projectFile)
      val destination = normalized(ManagedProjectStore.defaultPath(target))
      require(project == normalized(ManagedProjectStore.defaultPath(source)), "Project does not belong to the recommended source root")
      require(recommendation.currentOutputFiles.size == recommendation.recommendedOutputFiles.size, "Migration path vectors have different lengths")
      val pairs = recommendation.currentOutputFiles.zip(recommendation.recommendedOutputFiles).map { (from, to) => normalized(from) -> normalized(to) }
      pairs.foreach { (from, to) =>
        require(from.getParent == source && to.getParent == target, "Migration outputs must be direct children of their declared roots")
        require(from.getFileName == to.getFileName, "Migration output basenames do not match")
      }
      val sources = project +: pairs.map(_._1)
      val targets = destination +: pairs.map(_._2)
      // Case-only duplicate basenames are unsafe for portable Windows/macOS output plans.
      def unique(paths: Vector[Path]) = paths.map(_.getFileName.toString.toLowerCase(java.util.Locale.ROOT)).distinct.size == paths.size
      require(unique(sources) && unique(targets), "Migration paths are duplicated or collide with the project file")
      require(sources.toSet.intersect(targets.toSet).isEmpty, "Migration source and destination paths overlap")
      val frozen = recommendation.copy(currentOutputFolder = source, recommendedOutputFolder = target,
        currentOutputFiles = pairs.map(_._1), recommendedOutputFiles = pairs.map(_._2))
      Right(new ManagedOutputMigrationPlan(source, target, project, destination, pairs, frozen))
    catch case NonFatal(error) => Left(s"Invalid migration plan: ${Option(error.getMessage).getOrElse(error.getClass.getSimpleName)}")

  private[managed] def overlap(a: Path, b: Path): Boolean = a.startsWith(b) || b.startsWith(a)
  private def canonicalPotential(path: Path): Path =
    var ancestor = path
    var tail = List.empty[Path]
    while !ManagedMigrationFileIdentity.exists(ancestor) do
      tail = ancestor.getFileName :: tail
      ancestor = ancestor.getParent
      require(ancestor != null, s"No existing ancestor for migration root: $path")
    require(Files.isDirectory(ancestor), s"Migration root ancestor is not a directory: $ancestor")
    tail.foldLeft(ancestor.toRealPath())((base, child) => base.resolve(child)).normalize()
