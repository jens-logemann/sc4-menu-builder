package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.util.OutputWriteAdmission
import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import scala.util.control.NonFatal

/** Narrow filesystem seam; production operations retain no-overwrite moves. */
private[managed] trait ManagedMigrationIO:
  def save(project: ManagedMenuProject, path: Path,
      permit: OutputWriteAdmission.shared.StagedWritePermit): Either[String, Unit] =
    ManagedProjectStore.saveStaged(project, path, permit)
  def move(source: Path, target: Path): Unit = { Files.move(source, target); () }
  def delete(path: Path): Unit = { Files.delete(path); () }
  def directoryKey(path: Path): Option[AnyRef] = Option(ManagedMigrationFileIdentity.attributes(path).fileKey())

/** In-memory recovery journal, not a crash/restart transaction protocol. */
private[managed] final class ManagedMigrationTransaction(io: ManagedMigrationIO):
  import ManagedMigrationFileIdentity.{attributes, exists, read}
  private final class Transfer(val source: Path, val target: Path, val original: ManagedMigrationFileIdentity):
    var destination: Option[ManagedMigrationFileIdentity] = None
  private val transfers = ArrayBuffer.empty[Transfer]
  private val directories = ArrayBuffer.empty[(Path, Option[AnyRef])]
  private var stage: Option[(Path, ManagedMigrationFileIdentity)] = None
  private var stagePath: Option[Path] = None

  def execute(project: ManagedMenuProject, sourceProject: Path, targetProject: Path,
      outputs: Vector[(Path, Path)], missing: Vector[Path],
      admission: OutputWriteAdmission.shared.MigrationLease): ManagedOutputFolderMigrationOutcome =
    var backup: Option[Transfer] = None
    try
      require(sourceProject != targetProject, "Migration source and target project paths must differ")
      val original = Option.when(exists(sourceProject))(read(sourceProject))
      // Validate readable regular inputs before changing any source paths.
      val inputs = outputs.map { (source, target) => (source, target, read(source)) }
      Files.createDirectories(targetProject.getParent)
      val staged = temporaryDirectory(targetProject.getParent).resolve(targetProject.getFileName)
      stagePath = Some(staged)
      io.save(project, staged, admission.permitStagedWrite(staged)).fold(message => throw IllegalStateException(message), identity)
      val stagedIdentity = read(staged)
      stage = Some(staged -> stagedIdentity)
      inputs.foreach { (source, target, fingerprint) => transfer(source, target, fingerprint) }
      original.foreach { fingerprint =>
        val reserved = temporaryDirectory(sourceProject.getParent).resolve(sourceProject.getFileName)
        backup = Some(transfer(sourceProject, reserved, fingerprint))
      }
      transfer(staged, targetProject, stagedIdentity)
      // All public destinations are installed; cleanup cannot turn this into a config rollback.
      val result = ManagedOutputFolderMigrationResult(targetProject, original.nonEmpty,
        outputs, missing)
      val retained = backup.toVector.flatMap(value => deleteOwned(value.target, value.destination, Some(value.source))) ++
        cleanDirectories()
      ManagedOutputFolderMigrationOutcome.Succeeded(result.copy(retainedRecovery = retained))
    catch
      case NonFatal(error) =>
        val recovered = rollback() ++ cleanStage() ++ cleanDirectories()
        val message = s"Could not move managed output to ${targetProject.getParent}: ${errorMessage(error)}"
        if recovered.isEmpty then ManagedOutputFolderMigrationOutcome.Failed(message)
        else ManagedOutputFolderMigrationOutcome.RecoveryRequired(message, recovered)

  private def temporaryDirectory(parent: Path): Path =
    val path = Files.createTempDirectory(parent, ".sc4-menu-migration-")
    val index = directories.size
    directories += path -> None // Retain the path even if ownership capture fails.
    directories(index) = path -> io.directoryKey(path)
    path

  private def transfer(source: Path, target: Path, original: ManagedMigrationFileIdentity): Transfer =
    require(original.owns(read(source)), s"Migration source ownership changed: $source")
    require(!exists(target), s"Migration target already exists: $target")
    Files.createDirectories(target.getParent)
    val sameStore = Files.getFileStore(source) == Files.getFileStore(target.getParent)
    val entry = new Transfer(source, target, original)
    transfers += entry // Record before IO: a throwing provider may have moved the file.
    io.move(source, target)
    val destination = read(target)
    require(destination.size == original.size && destination.digest == original.digest &&
      (!sameStore || destination.key == original.key), s"Moved artifact changed or ownership is uncertain: $target")
    entry.destination = Some(destination)
    require(!exists(source), s"Moved artifact still exists at source: $source")
    entry

  private def rollback(): Vector[ManagedMigrationRecoveryArtifact] =
    transfers.reverseIterator.flatMap { entry =>
      try
        if !exists(entry.target) then
          if exists(entry.source) && entry.original.owns(read(entry.source)) then Vector.empty
          else Vector(issue(entry.target, Some(entry.source), "Original artifact could not be located"))
        else
          val current = read(entry.target)
          val owned = entry.destination.getOrElse(entry.original)
          if !owned.owns(current) then Vector(issue(entry.target, Some(entry.source), "Artifact ownership changed or is uncertain"))
          else if exists(entry.source) then Vector(issue(entry.target, Some(entry.source), "Recovery destination is occupied"))
          else
            Files.createDirectories(entry.source.getParent)
            io.move(entry.target, entry.source)
            Vector.empty
      catch case NonFatal(error) => Vector(issue(entry.target, Some(entry.source), errorMessage(error)))
    }.toVector

  private def cleanStage(): Vector[ManagedMigrationRecoveryArtifact] = stagePath.toVector.flatMap { path =>
    deleteOwned(path, stage.filter(_._1 == path).map(_._2), None)
  }

  private def deleteOwned(path: Path, fingerprint: Option[ManagedMigrationFileIdentity],
      destination: Option[Path]): Vector[ManagedMigrationRecoveryArtifact] =
    try
      if !exists(path) then Vector.empty
      else if !fingerprint.exists(_.owns(read(path))) then
        Vector(issue(path, destination, "Artifact ownership changed or is uncertain"))
      else
        io.delete(path)
        Vector.empty
    catch case NonFatal(error) => Vector(issue(path, destination, errorMessage(error)))

  private def cleanDirectories(): Vector[ManagedMigrationRecoveryArtifact] = directories.reverseIterator.flatMap { (path, key) =>
    try
      if !exists(path) then Vector.empty
      else
        val current = attributes(path)
        if !current.isDirectory || key.isEmpty || key != Option(current.fileKey()) then
          Vector(issue(path, None, "Staging directory ownership changed or is uncertain"))
        else
          io.delete(path) // Nonrecursive: retained or foreign contents are never discarded.
          Vector.empty
    catch case NonFatal(error) => Vector(issue(path, None, errorMessage(error)))
  }.toVector

  private def issue(path: Path, destination: Option[Path], problem: String) =
    ManagedMigrationRecoveryArtifact(path, destination, problem)
  private def errorMessage(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
